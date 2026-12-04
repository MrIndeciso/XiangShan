#!/usr/bin/env python3
"""Measure cold PWCs with hot page-table memory using saved CPU simulators.

No hardware rebuild. A full SFENCE.VMA follows target warmup. Validation requires
every target PTE level/probe again and no backing-RAM reads after warmup.
"""
import argparse
import concurrent.futures
import csv
import json
import shutil
import subprocess
import sys
import tarfile
from pathlib import Path

from revimap_baremetal import PROFILES
from revimap_eval import PAPER_VARIANTS, REPO, cases, digest, environment, save
from revimap_image_check import Machine
from revimap_latency_analyze import analyze
from revimap_latency_images import generate, COLD_PWC
from revimap_latency_report import validate



def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--reference', type=Path, default=REPO / 'build-revimap/evaluation-64k')
    parser.add_argument('--fixed', type=Path, default=REPO / 'build-revimap/fence-scope-fix')
    parser.add_argument('--rerun', type=Path, default=REPO / 'build-revimap/fence-scope-rerun')
    parser.add_argument('--output', type=Path, default=REPO / 'build-revimap/hot-memory-cold-pwc')
    parser.add_argument('--variants', nargs='+', choices=PAPER_VARIANTS, default=PAPER_VARIANTS)
    parser.add_argument('--workers', type=int, default=2)
    parser.add_argument('--jobs', type=int, default=4)
    args = parser.parse_args()
    if min(args.workers, args.jobs) < 1:
        parser.error('workers and jobs must be positive')
    out = args.output.resolve()
    refs = {v: (args.fixed if v == 'revimap64-ecpt-64k' else args.rerun
                if v in ('revimap55-64k', 'revimap64-ecpt-2m') else args.reference).resolve()
            for v in args.variants}
    assert out not in refs.values(), 'Preserve the reference experiments'
    out.mkdir(parents=True, exist_ok=True)
    save(out / 'completion.json', {'status': 'RUNNING'})
    builds, manifests, image_checks = {}, [], []
    for variant, ref in refs.items():
        completion = json.loads((ref / 'results/completion.json').read_text())
        assert completion['status'] == 'PASS'
        evidence = json.loads((ref / 'results/evidence-manifest.json').read_text())
        result_path = ref / 'results/results.json'
        assert digest(result_path) == evidence['results/results.json']
        reference = json.loads(result_path.read_text())
        assert not reference['failures']
        build_path = ref / variant / 'build.json'
        assert digest(build_path) == evidence[f'{variant}/build.json']
        build = json.loads(build_path.read_text())
        assert build['status'] == 'PASS' and not build['key']['synthesis']
        assert build['key']['profile'] == PROFILES[variant]
        assert digest(ref / variant / 'emu') == build['emulator_sha256']
        prior = [r for r in reference['runs'] if r['variant'] == variant]
        assert prior and all(r['emulator_sha256'] == build['emulator_sha256'] and
                             r['source_fingerprint'] == build['key']['source'] for r in prior)
        builds[variant] = build
        dest = out / variant
        dest.mkdir(exist_ok=True)
        executable = dest / 'emu'
        if executable.is_symlink():
            assert executable.resolve() == (ref / variant / 'emu').resolve()
        else:
            assert not executable.exists()
            executable.symlink_to(ref / variant / 'emu')
        shutil.copy2(build_path, dest / 'build.json')
        # Keep the source provenance of the actual executable, not the current
        # checkout. The reference cohort already documents native build reuse.
        for name in ('snapshot.json', 'source.patch'):
            shutil.copy2(ref / 'source' / name, dest / name)
        save(dest / 'reference.json', {'root': str(ref), 'completion': completion,
                                      'evidence_manifest': evidence})
        for region, size, kind, condition, va in cases(variant):
            if condition != 'warm-memory-fenced':
                continue
            m = generate(variant, kind, COLD_PWC, out / 'images', table_variant=variant,
                         mode=PROFILES[variant]['mode'], target=va, region=region, page_bytes=size)
            manifests.append(m)
            image_checks.append(Machine(out / 'images' / (m['experiment'] + '.bin')).run())
    save(out / 'image-checks.json', image_checks)
    save(out / 'protocol.json', {
        'protocol': 'full-fence-hot-memory-v1', 'condition': COLD_PWC,
        'memory_model': 'default AXI4RAM', 'samples_per_case': 1,
        'controls': ['Warm target, then full SFENCE.VMA x0,x0, then settling instructions',
                     'Boot and target PTE cache lines are disjoint',
                     'Require full target PTE/probe path and no target RAM traffic after warmup'],
        'limitations': ['Instruction prefetch and normal queueing remain enabled',
                        'Hot means served by the memory cache hierarchy; no specific level is assumed',
                        'Saved simulator source and hashes retained; no new hardware build'],
    })
    print(f'Validated {len(manifests)} images; reusing saved simulators.', flush=True)
    env = environment()

    def run(variant):
        with (out / variant / 'runs.log').open('w') as log:
            subprocess.run([sys.executable, REPO / 'scripts/revimap_latency_run.py',
                            '--root', out, '--variant', variant, '--jobs', str(args.jobs),
                            '--case', '*-' + COLD_PWC], env=env, stdout=log,
                           stderr=subprocess.STDOUT, check=True)
        print('PASS CPU runs', variant, flush=True)

    with concurrent.futures.ThreadPoolExecutor(max_workers=args.workers) as pool:
        list(pool.map(run, args.variants))
    rows, failures = [], []
    for m in manifests:
        variant, name = m['variant'], m['experiment']
        log = out / 'runs' / variant / 'seed-1' / (name + '.log')
        try:
            record = json.loads(log.with_suffix('.run.json').read_text())
            assert record['result'] == 'PASS' and record['returncode'] == 0
            assert record['emulator_sha256'] == builds[variant]['emulator_sha256']
            for key, path in [('image', out / 'images' / (name + '.bin')),
                              ('manifest', out / 'images' / (name + '.json')),
                              ('log', log), ('stderr', log.with_suffix('.stderr.log'))]:
                assert record[key + '_sha256'] == digest(path)
            analysis = analyze(log, m)
            row = validate(analysis, m)
            row.update(region=m['region'], page_bytes=m['page_bytes'], sample=0,
                       expected_pte_memory_reads=len(m['target_pte_path']),
                       source_fingerprint=builds[variant]['key']['source'],
                       emulator_sha256=record['emulator_sha256'])
            save(out / 'analysis' / (name + '.json'), analysis)
            rows.append(row)
        except Exception as error:
            failures.append({'case': name, 'error': str(error)})
    save(out / 'results.json', {'memory_model': 'default AXI4RAM', 'runs': rows, 'failures': failures})
    if failures:
        save(out / 'completion.json', {'status': 'FAIL', 'failures': failures})
        raise RuntimeError(f'{len(failures)} invalid measurements; see {out}/results.json')
    columns = ['variant', 'region', 'page_bytes', 'kind', 'selected_refill_cycles',
               'selected_pte_memory_reads', 'selected_pte_ram_reads']
    with (out / 'results.csv').open('w') as stream:
        writer = csv.DictWriter(stream, fieldnames=columns, extrasaction='ignore')
        writer.writeheader(); writer.writerows(rows)
    # Capture the scripts actually used along with all raw measurement evidence.
    for name in ('revimap_hot_memory.py', 'revimap_latency_images.py', 'revimap_latency_analyze.py',
                 'revimap_latency_report.py', 'revimap_latency_run.py', 'revimap_baremetal.py',
                 'revimap_image_check.py', 'revimap_eval.py'):
        (out / 'scripts').mkdir(exist_ok=True)
        shutil.copy2(REPO / 'scripts' / name, out / 'scripts' / name)
    files = sorted(p for p in out.rglob('*') if p.is_file() and not p.is_symlink()
                   and 'attempts' not in p.parts and p.name not in
                   ('completion.json', 'evidence-manifest.json', 'evidence.tar.gz'))
    manifest = {str(p.relative_to(out)): digest(p) for p in files}
    save(out / 'evidence-manifest.json', manifest)
    with tarfile.open(out / 'evidence.tar.gz', 'w:gz') as archive:
        for name in manifest:
            archive.add(out / name, arcname=name)
    save(out / 'completion.json', {'status': 'PASS', 'validated_cases': len(rows),
                                 'evidence_sha256': digest(out / 'evidence.tar.gz')})
    print(f'PASS: {len(rows)} full walks, zero target RAM reads after warmup. {out}/results.csv', flush=True)


if __name__ == '__main__':
    main()
