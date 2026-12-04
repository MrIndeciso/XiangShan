#!/usr/bin/env python3
"""Measure cold translations with matched table/code placement; reuse existing CPUs.

Runs every selected sample, preserves raw traces, and never modifies the design,
reference evaluation, or published synthesis handoff. Instruction prefetch stays
enabled; this controls benchmark layout/startup rather than replacing RAM timing.
"""
import argparse
import concurrent.futures
import csv
import json
import shutil
import math
import subprocess
import sys
import tarfile
from pathlib import Path

from revimap_baremetal import PROFILES
from revimap_eval import REPO, baseline_compatibility, cases, digest, environment, save, snapshot
from revimap_image_check import Machine
from revimap_latency_analyze import analyze, events
from revimap_latency_images import generate
from revimap_latency_report import validate


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--reference', type=Path, default=REPO / 'build-revimap/evaluation-64k')
    parser.add_argument('--output', type=Path, default=REPO / 'build-revimap/controlled-cold')
    parser.add_argument('--variants', nargs='+', choices=PROFILES, default=list(PROFILES))
    parser.add_argument('--samples', type=int, default=8)
    parser.add_argument('--workers', type=int, default=2)
    parser.add_argument('--jobs', type=int, default=4, help='Four-thread CPU processes per active variant')
    args = parser.parse_args()
    if not 1 <= args.samples <= 64 or min(args.workers, args.jobs) < 1:
        parser.error('samples must be 1..64; workers/jobs must be positive')
    ref, out = args.reference.resolve(), args.output.resolve()
    assert ref != out, 'Use a separate output directory; preserve the reference experiment'
    assert json.loads((ref / 'results/completion.json').read_text())['status'] == 'PASS'
    out.mkdir(parents=True, exist_ok=True)
    source = snapshot(out / 'source')
    assert source == json.loads((ref / 'source/snapshot.json').read_text())['fingerprint'], 'Hardware changed; existing CPUs cannot be reused'
    builds = {}
    for variant in args.variants:
        build = json.loads((ref / variant / 'build.json').read_text())
        assert build['status'] == 'PASS' and not build['key']['synthesis']
        assert build['key']['profile'] == PROFILES[variant]
        assert digest(ref / variant / 'emu') == build['emulator_sha256']
        assert build['key']['source'] == source or baseline_compatibility(ref, variant, build['key']['source'])
        builds[variant] = build
        (out / variant).mkdir(exist_ok=True)
        executable = out / variant / 'emu'
        if executable.is_symlink(): assert executable.resolve() == (ref / variant / 'emu').resolve()
        else:
            assert not executable.exists()
            executable.symlink_to(ref / variant / 'emu')
        shutil.copy2(ref / variant / 'build.json', out / variant / 'build.json')
    save(out / 'completion.json', {'status': 'RUNNING'})
    save(out / 'protocol.json', {
        'protocol': 'partitioned-tables-settled-startup-v1', 'source_fingerprint': source,
        'reference': str(ref), 'reference_results_sha256': digest(ref / 'results/results.json'),
        'variants': args.variants, 'data_samples': args.samples, 'instruction_samples': 1,
        'memory_model': 'default AXI4RAM; unchanged CPU executables',
        'controls': ['Separate native/middle/ECPT physical allocation pools',
                     'Supervisor program starts at physical 0x80001000 in every profile',
                     '512 + 7*sample resident loop iterations followed by serializing sscratch write',
                     'All target PTE cache lines must still be fetched from backing RAM'],
        'limitations': ['Instruction prefetch remains enabled; memory traffic need not be absent',
                        'All samples are retained, including any residual differences'],
    })
    manifests, image_checks, matched = [], [], {}
    for variant in args.variants:
        for region, size, kind, condition, va in cases(variant):
            if condition != 'cold': continue
            for sample in range(args.samples if kind == 'data' else 1):
                m = generate(variant, kind, condition, out / 'images', table_variant=variant,
                             mode=PROFILES[variant]['mode'], target=va, region=region,
                             page_bytes=size, sample=sample, isolate_cold=True)
                manifests.append(m)
                image_checks.append(Machine(out / 'images' / (m['experiment'] + '.bin')).run())
                if variant == 'radix48' or region == 'legacy':
                    key = (size, kind, sample)
                    signature = {k: m[k] for k in ('target_va', 'target_pa', 'target_pte_path', 'boot_pte_path', 'supervisor_code_sha256', 'labels')}
                    if key in matched: assert matched[key] == signature, f'Unmatched legacy fixture: {variant}, {key}'
                    else: matched[key] = signature
    save(out / 'image-checks.json', image_checks)
    print(f'Validated {len(manifests)} images and matched legacy layouts; starting existing simulators.', flush=True)
    env = environment()

    def run(variant):
        with (out / variant / 'runs.log').open('w') as log:
            subprocess.run([sys.executable, REPO / 'scripts/revimap_latency_run.py', '--root', out,
                            '--variant', variant, '--jobs', str(args.jobs), '--case', '*-cold*'],
                           env=env, stdout=log, stderr=subprocess.STDOUT, check=True)
        print('PASS CPU runs', variant, flush=True)

    with concurrent.futures.ThreadPoolExecutor(max_workers=args.workers) as pool:
        list(pool.map(run, args.variants))
    rows, failures = [], []
    for m in manifests:
        name, variant = m['experiment'], m['variant']
        directory = out / 'runs' / variant / 'seed-1'
        log = directory / (name + '.log')
        try:
            record = json.loads(log.with_suffix('.run.json').read_text())
            assert record['result'] == 'PASS' and record['returncode'] == 0
            assert record['emulator_sha256'] == builds[variant]['emulator_sha256']
            for key, path in (('log_sha256', log), ('stderr_sha256', log.with_suffix('.stderr.log')),
                              ('image_sha256', out / 'images' / (name + '.bin')),
                              ('manifest_sha256', out / 'images' / (name + '.json'))):
                assert record[key] == digest(path)
            analysis = analyze(log, m)
            row = validate(analysis, m)
            walk = analysis['walks'][0]
            target_lines = {x['cacheline'] for x in m['target_pte_path']}
            unrelated = [e for e in events(Path(analysis['trace_log']).read_text())
                         if e['event'] == 'DRAM_REQ' and walk['request']['log_line'] < e['log_line'] < walk['response']['log_line']
                         and e['addr'] & ~63 not in target_lines]
            row.update(sample=m['sample'], region=m['region'], page_bytes=m['page_bytes'],
                       unrelated_ram_requests=unrelated, emulator_sha256=record['emulator_sha256'],
                       source_fingerprint=builds[variant]['key']['source'])
            rows.append(row)
            save(out / 'analysis' / (name + '.json'), analysis)
        except Exception as error:
            failures.append({'experiment': name, 'error': str(error)})
    save(out / 'results.json', {'protocol': 'partitioned-tables-settled-startup-v1', 'runs': rows, 'failures': failures})
    assert not failures, failures
    grouped = {}
    for row in rows:
        grouped.setdefault((row['variant'], row['region'], row['page_bytes'], row['kind']), []).append(row)
    summary = []
    for (variant, region, size, kind), group in grouped.items():
        values = [r['selected_refill_cycles'] for r in sorted(group, key=lambda r: r['sample'])]
        mean = sum(values) / len(values)
        stdev = math.sqrt(sum((value - mean) ** 2 for value in values) / (len(values) - 1)) if len(values) > 1 else 0
        summary.append({'variant': variant, 'region': region, 'page_bytes': size, 'kind': kind,
                        'mean': mean, 'min': min(values), 'max': max(values),
                        'n': len(values), 'stdev': stdev,
                        'samples': '|'.join(map(str, values)),
                        'unrelated_ram_requests_min': min(len(r['unrelated_ram_requests']) for r in group),
                        'unrelated_ram_requests_max': max(len(r['unrelated_ram_requests']) for r in group)})
    with (out / 'comparison.csv').open('w') as stream:
        writer = csv.DictWriter(stream, fieldnames=list(summary[0])); writer.writeheader(); writer.writerows(summary)
    (out / 'summary.txt').write_text('\n'.join([
        'Controlled cold translations; unchanged CPU designs and default AXI RAM.',
        'Matched native/legacy PTE placement and supervisor code; startup settling loop.',
        'Instruction prefetch remains enabled. No observations were filtered or adjusted.',
        'kind | variant | region | page bytes | mean [min,max] | all sample cycles',
        *[f"{r['kind']} | {r['variant']} | {r['region']} | {r['page_bytes']} | {r['mean']} [{r['min']},{r['max']}] | {r['samples']}" for r in summary],
    ]) + '\n')
    # Freeze scripts, manifests, images, traces, and hashes without modifying the
    # already-published synthesis bundle or its original measurements.
    files = [out / n for n in ('protocol.json', 'image-checks.json', 'results.json', 'comparison.csv', 'summary.txt')]
    for folder in ('images', 'runs', 'analysis'):
        files += [p for p in (out / folder).rglob('*') if p.is_file() and 'attempts' not in p.parts]
    files += [out / v / 'build.json' for v in args.variants]
    source_record = json.loads((out / 'source/snapshot.json').read_text())
    files += [out / 'source' / n for n in source_record['files']]
    files += [out / 'source' / n for n in ('snapshot.json', 'source.patch')]
    checksums = {str(p.relative_to(out)): digest(p) for p in sorted(set(files))}
    save(out / 'evidence-manifest.json', checksums)
    with tarfile.open(out / 'controlled-cold-evidence.tar.gz', 'w:gz', compresslevel=1) as archive:
        for name in checksums: archive.add(out / name, arcname=name)
        archive.add(out / 'evidence-manifest.json', arcname='evidence-manifest.json')
    archive_hash = digest(out / 'controlled-cold-evidence.tar.gz')
    (out / 'controlled-cold-evidence.tar.gz.sha256').write_text(archive_hash + '  controlled-cold-evidence.tar.gz\n')
    save(out / 'completion.json', {'status': 'PASS', 'validated_cases': len(rows), 'source_fingerprint': source,
                                   'evidence_sha256': archive_hash, 'design_changed': False})
    print('PASS controlled cold evaluation:', out / 'comparison.csv', flush=True)


if __name__ == '__main__':
    main()
