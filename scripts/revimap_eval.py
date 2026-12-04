#!/usr/bin/env python3
"""One entry point for Kunminghu translation tests, isolated builds and measurements."""
import argparse
import concurrent.futures
import csv
import hashlib
import json
import os
import shutil
import math
import subprocess
import sys
import tarfile
import time
from pathlib import Path

from revimap_baremetal import PROFILES, generate as correctness_image
from revimap_latency_images import CONDITIONS, TARGETS, generate

REPO = Path(__file__).resolve().parents[1]
PAPER_VARIANTS = ("radix48", "radix57", "radix64", "revimap55-64k",
            "revimap64-ecpt-64k", "revimap64-ecpt-2m")
DEPENDENCIES = ('rocket-chip', 'difftest', 'utility', 'huancun', 'fudian', 'yunsuan', 'coupledL2', 'openLLC', 'ChiselAIA', 'macros', 'ready-to-run')


def digest(path):
    h = hashlib.sha256()
    with Path(path).open('rb') as stream:
        for block in iter(lambda: stream.read(1 << 20), b''):
            h.update(block)
    return h.hexdigest()


def save(path, value):
    path.parent.mkdir(parents=True, exist_ok=True)
    tmp = path.with_suffix(path.suffix + '.tmp')
    tmp.write_text(json.dumps(value, indent=2) + '\n')
    tmp.replace(path)


def environment():
    env = dict(os.environ)
    env['NOOP_HOME'] = str(REPO)
    return env


def command(argv, log, cwd=REPO, env=None):
    log.parent.mkdir(parents=True, exist_ok=True)
    with log.open('w') as stream:
        stream.write(json.dumps(list(map(str, argv))) + '\n'); stream.flush()
        result = subprocess.run(list(map(str, argv)), cwd=cwd, env=env, stdout=stream, stderr=subprocess.STDOUT)
    if result.returncode:
        raise RuntimeError(f'Command exited {result.returncode}: {log}')


def source_files():
    tracked = subprocess.check_output(['git', 'ls-files', '--cached', '--others', '--exclude-standard', '-z'], cwd=REPO).decode().split('\0')
    paths = {Path(x) for x in tracked if x and (REPO / x).is_file()}
    for dependency in DEPENDENCIES:
        for base, dirs, files in os.walk(REPO / dependency):
            dirs[:] = [d for d in dirs if d not in ('.git', 'out', 'build', '__pycache__')]
            paths.update((Path(base) / name).relative_to(REPO) for name in files if name != '.git')
    return sorted(paths)


def snapshot(destination, rebuild=False):
    destination.mkdir(parents=True, exist_ok=True)
    files = source_files()
    hashes = {str(path): digest(REPO / path) for path in files}
    hardware = {name: value for name, value in hashes.items()
                if name.startswith(('src/main/', 'src/test/scala/top/'))
                or name.split('/')[0] in DEPENDENCIES
                or name in ('build.sc', '.mill-version', 'Makefile')
                or name.startswith('scripts/') and not name.startswith(('scripts/revimap_', 'scripts/tests/'))}
    fingerprint = hashlib.sha256(json.dumps(hardware, sort_keys=True).encode()).hexdigest()
    marker = destination / 'snapshot.json'
    exists = marker.exists()
    if exists:
        previous = json.loads(marker.read_text())
        if previous['fingerprint'] != fingerprint:
            if not rebuild:
                raise RuntimeError(f'Source differs from saved snapshot; use --rebuild or a new --output: {destination}')
            history = destination.parent / 'source-history' / (previous['fingerprint'] + '-' + str(time.time_ns()))
            history.parent.mkdir(parents=True, exist_ok=True)
            destination.rename(history)
            destination.mkdir()
            exists = False
    for path in files:
        target = destination / path
        target.parent.mkdir(parents=True, exist_ok=True)
        if not target.is_file() or digest(target) != hashes[str(path)]:
            shutil.copy2(REPO / path, target)
    # Version metadata is read by Mill. A private git directory avoids access
    # to a moving checkout and does not require modifying the user's repository.
    subprocess.run(['git', 'init', '-q', str(destination)], check=True)
    common = subprocess.check_output(['git', 'rev-parse', '--path-format=absolute', '--git-common-dir'], cwd=REPO).decode().strip()
    (destination / '.git/objects/info/alternates').write_text(str(Path(common) / 'objects') + '\n')
    revision = subprocess.check_output(['git', 'rev-parse', 'HEAD'], cwd=REPO).decode().strip()
    subprocess.run(['git', 'update-ref', 'HEAD', revision], cwd=destination, check=True)
    subprocess.run(['git', 'read-tree', revision], cwd=destination, check=True)
    save(marker, {'fingerprint': fingerprint, 'hardware_files': hardware, 'files': hashes,
                  'revision': subprocess.check_output(['git', 'rev-parse', 'HEAD'], cwd=REPO).decode().strip()})
    patch = subprocess.check_output(['git', 'diff', '--binary', 'HEAD'], cwd=REPO)
    untracked = subprocess.check_output(['git', 'ls-files', '--others', '--exclude-standard', '-z'], cwd=REPO).decode().split('\0')
    for name in untracked:
        if name and (REPO / name).is_file():
            diff = subprocess.run(['git', 'diff', '--no-index', '--binary', '--', '/dev/null', name], cwd=REPO, stdout=subprocess.PIPE)
            if diff.returncode != 1: raise RuntimeError(f'Cannot capture new source: {name}')
            patch += diff.stdout
    (destination / 'source.patch').write_bytes(patch)
    return fingerprint



# This compatibility rule is deliberately narrow: the final race correction
# adds a register only when EnableRevimap is true. For the three native radix
# profiles the Scala else branch is exactly their already-built expression.
SP_CAPTURE_BEFORE = "    val hitData = ParallelPriorityMux(hitVec zip sp)\n"
SP_CAPTURE_AFTER = """    // Snapshot the matched payload on the lookup edge. A simultaneous refill
    // may replace its way before stageDelay consumes the registered hit vector.
    val hitData = if (EnableRevimap) {
      RegEnable(ParallelPriorityMux(hitVecT zip sp), stageReq.fire)
    } else {
      ParallelPriorityMux(hitVec zip sp)
    }
"""


def baseline_compatibility(output, variant, built_source):
    if variant not in ('radix48', 'radix57', 'radix64'):
        return None
    current = json.loads((output / 'source/snapshot.json').read_text())
    cache_file = 'src/main/scala/xiangshan/cache/mmu/PageTableCache.scala'
    for old_dir in (output / 'source-history').glob(built_source + '-*'):
        old = json.loads((old_dir / 'snapshot.json').read_text())
        if old['fingerprint'] != built_source:
            continue
        a, b = old['hardware_files'], current['hardware_files']
        changed = {name for name in a.keys() | b.keys() if a.get(name) != b.get(name)}
        if changed != {cache_file}:
            continue
        old_file, new_file = old_dir / cache_file, output / 'source' / cache_file
        if digest(old_file) != a[cache_file] or digest(new_file) != b[cache_file]:
            continue
        before, after = old_file.read_text(), new_file.read_text()
        if before.count(SP_CAPTURE_BEFORE) != 1 or before.replace(SP_CAPTURE_BEFORE, SP_CAPTURE_AFTER, 1) != after:
            continue
        return {'variant': variant, 'built_source': built_source,
                'current_source': current['fingerprint'],
                'reason': 'Only a Scala EnableRevimap-guarded SP payload capture changed; this native profile executes the unchanged else branch.',
                'hardware_diff': [cache_file], 'before_sha256': a[cache_file], 'after_sha256': b[cache_file],
                'evidence_files': [str((old_dir / name).relative_to(output))
                                   for name in ('snapshot.json', 'source.patch', cache_file)]}
    return None


def build(variant, args, env, template, fingerprint):
    profile = PROFILES[variant]
    output = (args.output / 'synthesis' if args.stage == 'synthesis' else args.output) / variant
    output.mkdir(parents=True, exist_ok=True)
    marker = output / 'build.json'
    key = {'source': fingerprint, 'profile': profile, 'tools': args.tools,
           'synthesis': args.stage == 'synthesis', 'emu_threads': 4, 'optimization': '-O1'}
    if marker.exists():
        old = json.loads(marker.read_text())
        changed = old['key'] != key
        if (changed and args.rebuild and old['status'] == 'PASS' and not key['synthesis']
                and {k: v for k, v in old['key'].items() if k != 'source'} == {k: v for k, v in key.items() if k != 'source'}):
            proof = baseline_compatibility(args.output, variant, old['key']['source'])
            if proof and (output / 'emu').is_file() and digest(output / 'emu') == old.get('emulator_sha256'):
                old['baseline_reuse'] = proof
                save(marker, old)  # retain the actual original build source/key
                print('RETAIN unchanged native baseline', variant, flush=True)
                return
        if changed:
            if not args.rebuild:
                raise RuntimeError(f'Build fingerprint mismatch: {marker}; use --rebuild or a new --output')
            history = output / 'attempts' / str(time.time_ns())
            history.mkdir(parents=True)
            shutil.copy2(marker, history / 'build.json')
            if (output / 'emu').exists(): shutil.copy2(output / 'emu', history / 'emu')
        if old['status'] == 'PASS' and not changed:
            if args.stage == 'synthesis':
                valid = all((output / name).is_file() and digest(output / name) == value for name, value in old['rtl_sha256'].items())
            else:
                valid = (output / 'emu').is_file() and digest(output / 'emu') == old['emulator_sha256']
            if not valid: raise RuntimeError(f'Completed build checksum mismatch: {output}')
            print('RETAIN build', variant, flush=True); return
        if key['synthesis'] and old['status'] != 'PASS':
            # TopMain can emit RTL before a later metadata write fails. Do not
            # let Make treat that partial attempt as a completed generation.
            (output / 'rtl/XSTop.sv').unlink(missing_ok=True)
    workspace = args.output / ('synthesis-workspaces' if args.stage == 'synthesis' else 'workspaces') / variant
    if not workspace.exists():
        shutil.copytree(template, workspace, symlinks=True)
    elif args.rebuild:
        prior_files = json.loads((workspace / 'snapshot.json').read_text())['files']
        files = json.loads((template / 'snapshot.json').read_text())['files']
        for name in prior_files.keys() - files.keys():
            old_file = workspace / name
            if old_file.is_file(): old_file.unlink()
        for name, checksum in files.items():
            target = workspace / name
            if not target.is_file() or digest(target) != checksum:
                target.parent.mkdir(parents=True, exist_ok=True)
                shutil.copy2(template / name, target)
        shutil.copy2(template / 'snapshot.json', workspace / 'snapshot.json')
        shutil.copy2(template / 'source.patch', workspace / 'source.patch')
    # TopMain writes FileRegisters metadata here even with an absolute BUILD_DIR.
    (workspace / 'build').mkdir(exist_ok=True)
    build_env = dict(env, NOOP_HOME=str(workspace), REVIMAP_LATENCY_TRACE='0' if args.stage == 'synthesis' else '1')
    common = [f'CONFIG={profile["config"]}', 'NUM_CORES=1', f'BUILD_DIR={output}', 'JVM_XMX=32G',
              'WITH_CHISELDB=0', 'WITH_CONSTANTIN=0', 'WITH_DRAMSIM3=0']
    save(marker, {'status': 'RUNNING', 'key': key})
    print('START build', variant, flush=True)
    for name in ('elaboration.log', 'build.log'):
        log = output / name
        if log.exists():
            archive = output / 'attempts' / str(time.time_ns())
            archive.mkdir(parents=True)
            shutil.copy2(log, archive / name)
    try:
        command(['make', 'verilog' if args.stage == 'synthesis' else 'sim-verilog', *common], output / 'elaboration.log', workspace, build_env)
        if args.stage != 'synthesis':
            shutil.copytree(workspace / 'build/generated-src', output / 'generated-src', dirs_exist_ok=True)
            command(['make', 'emu', *common, 'EMU_THREADS=4', 'EMU_OPTIMIZE=-O1', 'OPT_FAST=-O1', f'-j{args.jobs}'], output / 'build.log', workspace, build_env)
            assert (output / 'emu').is_file()
        record = {'status': 'PASS', 'key': key}
        if args.stage != 'synthesis':
            record['emulator_sha256'] = digest(output / 'emu')
        else:
            metadata = output / 'metadata'
            metadata.mkdir(exist_ok=True)
            for item in (workspace / 'build').glob('XSTop.*'):
                shutil.copy2(item, metadata / item.name)
            (output / 'CONFIG').write_text(profile['config'] + '\n')
            (output / 'BUILD_COMPLETE').write_text(time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime()) + '\n')
            paths = sorted(p for folder in ('rtl', 'metadata') for p in (output / folder).rglob('*') if p.is_file())
            (output / 'SHA256SUMS').write_text(''.join(f'{digest(p)}  {p.relative_to(output)}\n' for p in paths))
            record['rtl_sha256'] = {str(p.relative_to(output)): digest(p) for p in sorted((output / 'rtl').rglob('*')) if p.is_file()}
        save(marker, record)
        print('PASS build', variant, flush=True)
    except Exception as error:
        save(marker, {'status': 'FAIL', 'key': key, 'error': str(error)})
        raise


def cases(variant):
    profile = PROFILES[variant]
    regions = [('radix', (4096, 1 << 21))] if profile['mode'] < 12 else [('legacy', (4096, 1 << 21)), ('middle', (1 << profile['page_bits'],))]
    if profile['mode'] == 13:
        regions.append(('ecpt', (4096, 1 << 21)))
    for region, sizes in regions:
        for size in sizes:
            for kind in TARGETS:
                va = TARGETS[kind]
                if region == 'middle': va |= 1 << 48
                elif region == 'ecpt' or variant == 'radix64': va |= 1 << 62
                elif variant == 'radix57': va |= 1 << 55
                for condition in CONDITIONS:
                    yield region, size, kind, condition, va


def measurement_cases(variant, cold_samples):
    for region, size, kind, condition, va in cases(variant):
        count = cold_samples if kind == 'data' and condition == 'cold' else 1
        for sample in range(count):
            yield region, size, kind, condition, va, sample


def case_name(variant, region, size, kind, condition, sample):
    name = f'{variant}-{region}-{size}-{kind}-{condition}'
    return name + (f'-sample-{sample:02d}' if sample else '')


def images(args):
    from revimap_image_check import Machine
    checks = []
    for variant in args.variants:
        correctness = correctness_image(variant, args.output / 'correctness')
        checks.append(Machine(args.output / 'correctness' / f'{variant}.bin').run())
        for region, size, kind, condition, va, sample in measurement_cases(variant, args.cold_samples):
            manifest = generate(variant, kind, condition, args.output / 'images', table_variant=variant,
                                mode=PROFILES[variant]['mode'], target=va, region=region, page_bytes=size, sample=sample,
                                isolate_cold=getattr(args, 'controlled_cold', False) and condition == 'cold')
            checks.append(Machine(args.output / 'images' / (manifest['experiment'] + '.bin')).run())
            print('IMAGE', manifest['experiment'], flush=True)
    save(args.output / 'image-checks.json', checks)


def tests(args, env):
    command([sys.executable, '-m', 'unittest', 'discover', '-s', 'scripts/tests'], args.output / 'python-tests.log', env=env)
    command(['mill', '-i', 'xiangshan.test.testOnly', 'xiangshan.cache.mmu.HostTranslationTest', 'xiangshan.cache.mmu.EcptWalkerTest'], args.output / 'hardware-tests.log', env=env)


def run_variant(variant, args, env):
    # Correctness images check fault causes, stores, instruction fetches, ASIDs,
    # ECPT migration, and every 4KiB subpage of custom 64KiB leaves.
    image = args.output / 'correctness' / f'{variant}.bin'
    executable = args.output / variant / 'emu'
    build_record = json.loads((args.output / variant / 'build.json').read_text())
    if (build_record['status'] != 'PASS' or build_record['key']['synthesis']
            or build_record['key']['profile'] != PROFILES[variant]
            or build_record.get('emulator_sha256') != digest(executable)):
        raise RuntimeError(f'No completed, matching simulator build for {variant}')
    log = args.output / variant / 'correctness.log'
    record_path = args.output / variant / 'correctness.json'
    argv = [executable, '--no-diff', '--no-snapshot', '--ram-size=256MB', '-s', args.seed,
            '-C', '2000000', '-b', '0', '-e', '0', '-i', image]
    if record_path.exists() and log.exists():
        old = json.loads(record_path.read_text())
        if (old.get('result') == 'PASS' and old.get('command') == list(map(str, argv))
                and old.get('emulator_sha256') == build_record['emulator_sha256']
                and old.get('image_sha256') == digest(image)
                and old.get('manifest_sha256') == digest(image.with_suffix('.json'))
                and old.get('log_sha256') == digest(log)):
            print('RETAIN CPU correctness', variant, flush=True)
            command([sys.executable, REPO / 'scripts/revimap_latency_run.py', '--root', args.output,
                     '--variant', variant, '--seed', args.seed, '--jobs', args.run_jobs], args.output / variant / 'runs.log', env=env)
            return
    if log.exists():
        previous = args.output / variant / 'attempts' / f'correctness-{time.time_ns()}'
        previous.mkdir(parents=True)
        log.rename(previous / log.name)
        old_record = args.output / variant / 'correctness.json'
        if old_record.exists(): old_record.rename(previous / old_record.name)
    record = {'result': 'RUNNING', 'command': list(map(str, argv)), 'seed': args.seed,
              'image_sha256': digest(image), 'manifest_sha256': digest(image.with_suffix('.json')),
              'emulator_sha256': digest(executable)}
    save(record_path, record)
    try:
        command(argv, log, env=env)
        assert 'HIT GOOD TRAP' in log.read_text(), f'CPU correctness failed: {log}'
        record['result'] = 'PASS'
    except Exception as error:
        record.update(result='FAIL', error=str(error))
        raise
    finally:
        record['log_sha256'] = digest(log)
        save(record_path, record)
    command([sys.executable, REPO / 'scripts/revimap_latency_run.py', '--root', args.output,
             '--variant', variant, '--seed', args.seed, '--jobs', args.run_jobs], args.output / variant / 'runs.log', env=env)


def report(args):
    from revimap_latency_analyze import analyze
    from revimap_latency_report import validate
    rows, failures, correctness, baseline_reuse = [], [], [], []
    for variant in args.variants:
        emu_hash = digest(args.output / variant / 'emu')
        build_record = json.loads((args.output / variant / 'build.json').read_text())
        assert build_record['status'] == 'PASS' and build_record['emulator_sha256'] == emu_hash
        assert build_record['key']['profile'] == PROFILES[variant], 'Wrong CPU configuration'
        source_record = json.loads((args.output / 'source/snapshot.json').read_text())
        if build_record['key']['source'] != source_record['fingerprint']:
            proof = baseline_compatibility(args.output, variant, build_record['key']['source'])
            assert proof, 'Wrong source snapshot'
            baseline_reuse.append(proof)
        try:
            check = json.loads((args.output / variant / 'correctness.json').read_text())
            assert check['result'] == 'PASS' and check['emulator_sha256'] == emu_hash
            assert check['image_sha256'] == digest(args.output / 'correctness' / f'{variant}.bin')
            assert check['manifest_sha256'] == digest(args.output / 'correctness' / f'{variant}.json')
            assert check['log_sha256'] == digest(args.output / variant / 'correctness.log')
            correctness.append({'variant': variant, **check})
        except Exception as error:
            failures.append({'case': f'{variant}-correctness', 'error': str(error)})
        for region, size, kind, condition, _, sample in measurement_cases(variant, args.cold_samples):
            name = case_name(variant, region, size, kind, condition, sample)
            manifest_path = args.output / 'images' / f'{name}.json'
            directory = args.output / 'runs' / variant / f'seed-{args.seed}'
            log = directory / f'{name}.log'
            try:
                manifest = json.loads(manifest_path.read_text())
                assert manifest['variant'] == variant and manifest['profile'] == PROFILES[variant]
                if condition == 'cold':
                    expected_protocol = 'partitioned-tables-settled-startup-v1' if getattr(args, 'controlled_cold', False) else None
                    assert manifest.get('cold_protocol') == expected_protocol, 'Wrong cold-measurement protocol'
                record = json.loads(log.with_suffix('.run.json').read_text())
                assert record['result'] == 'PASS' and record['returncode'] == 0
                assert record['emulator_sha256'] == emu_hash
                assert record['image_sha256'] == digest(manifest_path.with_suffix('.bin'))
                assert record['manifest_sha256'] == digest(manifest_path)
                assert record['log_sha256'] == digest(log)
                assert record['stderr_sha256'] == digest(log.with_suffix('.stderr.log'))
                analysis = analyze(log, manifest)
                row = validate(analysis, manifest)
                assert manifest['sample'] == sample
                row.update(sample=sample, region=manifest['region'], page_bytes=manifest['page_bytes'], seed=args.seed, source_fingerprint=build_record['key']['source'],
                           image_sha256=record['image_sha256'], emulator_sha256=emu_hash)
                save(args.output / 'results' / f'{name}.analysis.json', analysis)
                rows.append(row)
            except Exception as error:
                failures.append({'case': name, 'error': str(error)})
    save(args.output / 'results/results.json', {'memory_model': 'default AXI4RAM', 'variants': args.variants, 'runs': rows, 'correctness': correctness, 'failures': failures, 'baseline_reuse': baseline_reuse})
    columns = ['variant', 'region', 'page_bytes', 'kind', 'condition', 'sample', 'seed', 'l1_hit_cycles', 'selected_refill_cycles',
               'selected_pte_memory_reads', 'selected_pte_ram_reads', 'selected_path', 'initial_cold_refill_cycles', 'cold_first_l1_request_to_hit_cycles']
    with (args.output / 'results/results.csv').open('w') as stream:
        writer = csv.DictWriter(stream, fieldnames=columns, extrasaction='ignore'); writer.writeheader(); writer.writerows(rows)
    comparison = []
    grouped = {}
    for row in rows:
        grouped.setdefault((row['variant'], row['region'], row['page_bytes']), {}).setdefault((row['kind'], row['condition']), []).append(row)
    for (variant, region, size), measurements in grouped.items():
        entry = {'variant': variant, 'region': region, 'page_bytes': size}
        for kind in TARGETS:
            for label, condition in (('cold', 'cold'), ('l1_evicted', 'warm-caches-l1-evicted'), ('fenced', 'warm-memory-fenced')):
                samples = measurements.get((kind, condition), [])
                values = [r['selected_refill_cycles'] for r in samples]
                entry[f'{label}_{kind}'] = sum(values) / len(values) if values else ''
                if label == 'cold':
                    entry[f'cold_{kind}_n'] = len(values)
                    entry[f'cold_{kind}_min'] = min(values) if values else ''
                    entry[f'cold_{kind}_max'] = max(values) if values else ''
                    entry[f'cold_{kind}_stdev'] = math.sqrt(sum((x - sum(values) / len(values)) ** 2 for x in values) / (len(values) - 1)) if len(values) > 1 else 0
            warm = measurements.get((kind, 'warm-hit'), [])
            hits = warm[0]['l1_hit_cycles'] if warm else {}
            entry[f'l1_hit_{kind}'] = '|'.join(map(str, sorted(hits)))
        comparison.append(entry)
    if comparison:
        with (args.output / 'results/comparison.csv').open('w') as stream:
            writer = csv.DictWriter(stream, fieldnames=list(comparison[0])); writer.writeheader(); writer.writerows(comparison)
    text = ['Kunminghu translation measurements', '', f'{len(rows)} validated cases; {len(failures)} failed/missing cases.',
            'Default AXI RAM; self-checking CPU execution, no ISA differential reference.', '',
            'Every cycle pair below is DATA / INSTRUCTION.',
            f'Cold DATA: mean of {args.cold_samples} distinct pages in fresh processes; range/count/stdev in comparison.csv.',
            'Cold INSTRUCTION: one fresh-process observation.',
            ('Cold protocol: partitioned tables, common supervisor PC, startup settling loop; instruction prefetch enabled.'
             if getattr(args, 'controlled_cold', False) else 'Cold data samples sweep 7-instruction startup phases.'),
            'Refill timing includes queueing. L1-evicted rows can be complete translation hits or partial PWC hits.',
            'results.csv records the observed path and PTE read count for each measurement.', '',
            'variant | region | page bytes | cold refill | L1 evicted, retained caches | fenced, memory warm | warm L1 hit']
    for r in comparison:
        pairs = [f'{r[label + "_data"]} / {r[label + "_instruction"]}' for label in ('cold', 'l1_evicted', 'fenced', 'l1_hit')]
        text.append(' | '.join([r['variant'], r['region'], str(r['page_bytes']), *pairs]))
    (args.output / 'results/summary.txt').write_text('\n'.join(text) + '\n')
    if failures: raise RuntimeError(f'{len(failures)} invalid/missing measurements: {args.output / "results/results.json"}')
    evidence = args.output / 'results/evidence.tar.gz'
    files = []
    for folder in ('images', 'correctness', 'runs'):
        files.extend(p for p in (args.output / folder).rglob('*') if p.is_file() and 'attempts' not in p.parts)
    for variant in args.variants:
        files.extend(args.output / variant / name for name in ('build.json', 'correctness.json', 'correctness.log'))
    files.extend(p for p in (args.output / 'results').glob('*.analysis.json'))
    files.extend(args.output / 'results' / name for name in ('results.json', 'results.csv', 'comparison.csv', 'summary.txt'))
    files.extend(args.output / 'source' / name for name in ('snapshot.json', 'source.patch'))
    files.extend(args.output / name for name in ('tools.json', 'hardware-tests.log', 'python-tests.log', 'image-checks.json') if (args.output / name).exists())
    for proof in baseline_reuse:
        files.extend(args.output / name for name in proof['evidence_files'])
    if baseline_reuse:
        files.append(args.output / 'source/src/main/scala/xiangshan/cache/mmu/PageTableCache.scala')
    manifest = {str(p.relative_to(args.output)): digest(p) for p in sorted(set(files))}
    with tarfile.open(evidence, 'w:gz') as archive:
        for name in manifest: archive.add(args.output / name, arcname=name)
    save(args.output / 'results/evidence-manifest.json', manifest)
    evidence_hash = digest(evidence)
    (args.output / 'results/evidence.tar.gz.sha256').write_text(f'{evidence_hash}  evidence.tar.gz\n')
    save(args.output / 'results/completion.json', {
        'status': 'PASS', 'validated_timing_cases': len(rows), 'directed_cpu_checks': len(correctness),
        'cold_data_samples_per_case': args.cold_samples, 'variants': args.variants,
        'source_fingerprints': sorted({r['source_fingerprint'] for r in rows}),
        'evidence_sha256': evidence_hash,
    })


def build_and_run(variant, args, env, template, fingerprint):
    build(variant, args, env, template, fingerprint)
    run_variant(variant, args, env)


def parallel(function, args, *extra):
    errors = []
    with concurrent.futures.ThreadPoolExecutor(max_workers=args.workers) as pool:
        futures = {pool.submit(function, variant, args, *extra): variant for variant in args.variants}
        for future in concurrent.futures.as_completed(futures):
            try: future.result()
            except Exception as error:
                errors.append(f'{futures[future]}: {error}'); print('FAIL', errors[-1], flush=True)
    if errors: raise RuntimeError('\n'.join(errors))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--variants', nargs='+', choices=PROFILES, default=PAPER_VARIANTS,
                        help="Configurations to evaluate (default: the six paper configurations)")
    parser.add_argument('--output', type=Path, default=REPO / 'build-revimap/evaluation-64k')
    parser.add_argument('--stage', choices=('all', 'test', 'build', 'images', 'run', 'report', 'synthesis'), default='all')
    parser.add_argument('--workers', type=int, default=2)
    parser.add_argument('--jobs', type=int, default=8)
    parser.add_argument('--run-jobs', type=int, help='Concurrent timing cases per variant; default uses available CPU cores')
    parser.add_argument('--seed', type=int, default=1)
    parser.add_argument('--cold-samples', type=int, default=8, help='Independent cold data pages/processes with a reproducible startup phase sweep')
    parser.add_argument('--controlled-cold', action='store_true', help='Use matched physical table pools, supervisor PC, and startup settling for cold measurements')
    parser.add_argument('--rebuild', action='store_true', help='Archive prior provenance, update isolated sources and rebuild changed configurations')
    args = parser.parse_args()
    args.output = args.output.resolve(); args.output.mkdir(parents=True, exist_ok=True)
    if args.workers < 1 or args.jobs < 1 or not 1 <= args.cold_samples <= 64:
        parser.error('workers/jobs must be positive; cold-samples must be in 1..64')
    if args.run_jobs is None:
        args.run_jobs = max(1, min(8, (os.cpu_count() or 1) // (4 * min(args.workers, len(args.variants)))))
    if args.run_jobs < 1: parser.error('run-jobs must be positive')
    env = environment()
    if args.stage in ('all', 'test', 'build', 'synthesis'):
        required = ['java', 'mill', 'verilator', 'make', 'g++', 'clang++']
        missing = [x for x in required if not shutil.which(x, path=env.get('PATH'))]
        if missing: raise RuntimeError('Missing tools on PATH: ' + ', '.join(missing))
        args.tools = {tool: subprocess.check_output([tool, '--version'] if tool != 'java' else [tool, '-version'], env=env, stderr=subprocess.STDOUT).decode().strip() for tool in ('java', 'mill', 'verilator', 'g++', 'clang++')}
        save(args.output / 'tools.json', args.tools)
    if args.stage in ('all', 'test'): tests(args, env)
    if args.stage in ('all', 'build', 'synthesis'):
        free = shutil.disk_usage(args.output).free
        if free < len(args.variants) * 5 * (1 << 30): raise RuntimeError('Insufficient free disk: allow 5 GiB per selected build')
        available = int(next(line.split()[1] for line in Path('/proc/meminfo').read_text().splitlines() if line.startswith('MemAvailable:'))) << 10
        if available < args.workers * 40 * (1 << 30): raise RuntimeError('Insufficient available RAM: allow 40 GiB per concurrent build or reduce --workers')
        template = args.output / 'source'
        fingerprint = snapshot(template, args.rebuild)
        if args.stage == 'all':
            images(args)
            parallel(build_and_run, args, env, template, fingerprint)
        else:
            parallel(build, args, env, template, fingerprint)
    if args.stage == 'images': images(args)
    if args.stage == 'run': parallel(run_variant, args, env)
    if args.stage in ('all', 'report'): report(args)


if __name__ == '__main__':
    main()
