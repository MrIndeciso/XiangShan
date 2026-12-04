#!/usr/bin/env python3
"""Validate full-CPU cache-state evidence and export translation timings.

Run only after both variants complete. Raw traces, per-request records and their
hashes remain the evidence; successful bare-metal execution alone is insufficient.
"""
import argparse
import csv
import hashlib
import json
from collections import Counter
from pathlib import Path

from revimap_latency_analyze import analyze, events
from revimap_latency_images import CONDITIONS, COLD_PWC

VARIANTS = ('radix48', 'revimap64-ecpt')
KINDS = ('data', 'instruction')


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def validate(result, manifest):
    if manifest.get("schema") == 2:
        return validate_profile(result, manifest)
    data = events(Path(result['trace_log']).read_text())
    walks = result['walks']
    condition = manifest['condition']
    lines = {x['cacheline'] for x in manifest['target_pte_path']}
    assert len(lines) == manifest.get('table_levels', 4), 'Unexpected standard radix PTE path'
    assert all(x['request']['mode'] == manifest['satp_mode'] for x in walks)
    assert not result['unmatched_walk_requests'], 'Unfinished target walk'
    assert all(x['cycles'] > 0 for x in walks + result['lookups'])
    assert all(x['response']['level'] == 0 for x in walks), 'Expected 4KiB leaf'
    ram = result['target_pte_dram_requests']
    assert len(ram) == len(lines) and {x['addr'] & ~63 for x in ram} == lines, 'Target PTE lines must be fetched once each'
    initial = walks[0]
    assert initial['request']['log_line'] < min(x['log_line'] for x in ram)
    assert max(x['log_line'] for x in ram) < initial['response']['log_line']
    assert [x['addr'] & ~63 for x in initial['pte_memory_requests']] == [x['cacheline'] for x in manifest['target_pte_path']], 'Unexpected initial walk PTE sequence'
    expected_walks = 1 if condition in ('cold', 'warm-hit') else 2
    assert len(walks) == expected_walks, f'Expected {expected_walks} target refills, found {len(walks)}'
    hits = [x for x in result['lookups'] if not x['miss']]
    assert hits, 'No successful target L1 response'
    if condition == 'warm-hit':
        # The warmup and load replays can add observations. At least the eight
        # requested repetitions must be visible; report counts as interface
        # observations, not retired instructions or independent samples.
        assert len(hits) >= 8, 'Insufficient warm L1-hit observations'
    selected = None if condition == 'warm-hit' else walks[-1]
    if condition == 'warm-caches-l1-evicted':
        aliases = {x >> 12 for x in manifest['eviction_addresses']}
        observed = {x['vpn'] for x in data if x['event'] == 'WALK_REQ'}
        assert aliases <= observed, 'Not all intended eviction aliases walked'
        assert len(aliases) > 48, 'Insufficient pressure for the 48-way L1 TLB'
    if condition == 'warm-memory-fenced':
        fences = [x for x in result['fences'] if x['event'] == 'WALK_FENCE' and x['va'] == manifest['target_va']]
        assert len(fences) == 1, 'Missing targeted translation fence'
        assert walks[0]['response']['cycle'] < fences[0]['cycle'] < walks[1]['request']['cycle']
    selected_ram = []
    if selected:
        selected_ram = [x for x in ram if selected['request']['log_line'] <= x['log_line'] <= selected['response']['log_line']]
        if condition != 'cold':
            assert not selected_ram, 'Warm measurement fetched a target PTE from backing RAM'
        reads = len(selected['pte_memory_requests'])
        expected_reads = len(lines) if condition == 'cold' else (0 if condition == 'warm-caches-l1-evicted' else 1)
        assert reads == expected_reads, f'Unexpected warm/cold walker path: {reads} PTE memory reads, expected {expected_reads}'
    return {
        'variant': manifest['variant'], 'kind': manifest['kind'], 'condition': condition,
        'l1_hit_cycles': dict(sorted(Counter(x['cycles'] for x in hits).items())),
        'l1_miss_response_cycles': dict(sorted(Counter(x['cycles'] for x in result['lookups'] if x['miss']).items())),
        'selected_refill_cycles': selected['cycles'] if selected else None,
        'selected_pte_memory_reads': len(selected['pte_memory_requests']) if selected else 0,
        'selected_pte_ram_reads': len(selected_ram),
        'initial_cold_refill_cycles': initial['cycles'],
        'cold_first_l1_request_to_hit_cycles': (min(x['response']['cycle'] for x in hits) -
            min(x['request']['cycle'] for x in result['lookups'])) if condition == 'cold' else None,
        'target_refills': len(walks), 'total_target_pte_ram_reads': len(ram),
        'unmatched_l1_requests': len(result['unmatched_l1_requests']),
        'superseded_l1_requests': len(result['superseded_l1_requests']),
        'checks': 'PASS: CPU good trap, expected physical translation, mode, PTE path, cold RAM traffic, warm cache traffic, and condition-specific refill behavior',
        'selected_walk': selected,
    }


def validate_profile(result, manifest):
    """Validate observed traffic without imposing native 4KiB cache behavior."""
    walks = result['walks']
    condition, region = manifest['condition'], manifest['region']
    lines = {x['cacheline'] for x in manifest['target_pte_path']}
    assert lines and not result['unmatched_walk_requests'], 'Missing PTE path or unfinished walk'
    assert all(x['request']['mode'] == manifest['satp_mode'] for x in walks)
    assert all(x['cycles'] > 0 for x in walks + result['lookups'])
    assert all(x['response']['level'] == manifest['expected_leaf_level'] for x in walks)
    initial = walks[0]
    initial_reads = [x['addr'] & ~63 for x in initial['pte_memory_requests']]
    expected = [x['cacheline'] for x in manifest['target_pte_path']]
    assert initial_reads == expected, f'Cold walk path differs: {initial_reads} != {expected}'
    ram = result['target_pte_dram_requests']
    initial_ram = [x for x in ram if initial['request']['log_line'] < x['log_line'] < initial['response']['log_line']]
    assert {x['addr'] & ~63 for x in initial_ram} == lines, 'Cold walk did not fetch all PTE lines from RAM'
    assert len(initial_ram) == len(lines), 'Duplicate cold PTE RAM fetches'
    assert len(walks) == (1 if condition in ('cold', 'warm-hit') else 2), 'Unexpected number of target walks'
    hits = [x for x in result['lookups'] if not x['miss']]
    assert hits, 'No successful target L1 response'
    if condition == 'warm-hit': assert len(hits) >= 8, 'Missing repeated warm hits'
    data = events(Path(result['trace_log']).read_text())
    if condition == 'warm-caches-l1-evicted':
        aliases = {x >> 12 for x in manifest['eviction_addresses']}
        observed = {x['vpn'] for x in data if x['event'] == 'WALK_REQ'}
        assert aliases <= observed and len(aliases) > 48, 'L1 pressure was not observed'
    if condition == 'warm-memory-fenced':
        fences = [x for x in result['fences'] if x['event'] == 'WALK_FENCE' and x['va'] == manifest['target_va']]
        assert len(fences) == 1 and initial['response']['cycle'] < fences[0]['cycle'] < walks[-1]['request']['cycle'], 'Missing targeted fence'
    if condition == COLD_PWC:
        fences = [x for x in result['fences'] if x['event'] == 'WALK_FENCE'
                  and initial['response']['cycle'] < x['cycle'] < walks[-1]['request']['cycle']]
        assert len(fences) == 1 and fences[0]['rs1'] == 1 and fences[0]['rs2'] == 1, 'Missing full translation fence'
    selected = None if condition == 'warm-hit' else walks[-1]
    selected_ram = []
    if selected:
        selected_ram = [x for x in ram if selected['request']['log_line'] < x['log_line'] < selected['response']['log_line']]
        reads = len(selected['pte_memory_requests'])
        if condition != 'cold':
            assert not selected_ram, 'Warm walk unexpectedly accessed backing RAM'
            if condition == COLD_PWC:
                assert [x['addr'] & ~63 for x in selected['pte_memory_requests']] == expected, 'Cold PWC walk skipped or reordered target PTE levels'
                assert not [x for x in ram if initial['response']['log_line'] < x['log_line']], 'Page-table lines fetched from RAM after warmup'
            elif region == 'middle':
                # Older manifests describe the pre-fix walker, which flushed
                # all custom nonleaf entries even for a targeted leaf fence.
                policy = manifest.get('custom_nonleaf_fence_policy', 'flush-all')
                assert policy in ('native', 'flush-all'), 'Unknown custom fence policy'
                expected_reads = 0 if condition == 'warm-caches-l1-evicted' else (1 if policy == 'native' else len(lines))
                assert reads == expected_reads, 'Custom PWC did not follow the expected warm/flush path'
                expected_path = [] if expected_reads == 0 else expected[-expected_reads:]
                assert [x['addr'] & ~63 for x in selected['pte_memory_requests']] == expected_path, 'Custom warm walk read the wrong PTEs'
            elif region == 'ecpt':
                assert reads == (0 if condition == 'warm-caches-l1-evicted' else 4), 'Expected retained completed ECPT translation or four fenced probes'
            elif manifest['page_bytes'] == 4096:
                assert reads == (0 if condition == 'warm-caches-l1-evicted' else 1), 'Unexpected native 4KiB PWC behavior'
            elif condition == 'warm-caches-l1-evicted' and manifest.get('eviction_page_bytes') == 4096:
                assert reads == 0, 'Native superpage translation did not remain cached under 4KiB L1 pressure'
            else:
                assert reads <= len(lines), 'Unexpected native superpage walk'
    if selected is None:
        selected_path = 'L1 TLB hit'
    elif condition == 'cold':
        selected_path = 'Cold walk'
    elif condition == COLD_PWC:
        selected_path = 'Cold translation caches; full walk/probes served by memory caches'
    elif not selected['pte_memory_requests']:
        selected_path = 'Complete translation cache hit'
    elif region == 'ecpt':
        selected_path = 'ECPT probes served by memory caches'
    elif condition == 'warm-caches-l1-evicted':
        selected_path = 'Nonleaf PWC hit plus cached leaf PTE read'
    else:
        selected_path = 'Fenced translation; PTE reads served by memory caches'
    return {
        'variant': manifest['variant'], 'kind': manifest['kind'], 'condition': condition,
        'selected_path': selected_path,
        'l1_hit_cycles': dict(sorted(Counter(x['cycles'] for x in hits).items())),
        'selected_refill_cycles': selected['cycles'] if selected else None,
        'selected_pte_memory_reads': len(selected['pte_memory_requests']) if selected else 0,
        'selected_pte_ram_reads': len(selected_ram),
        'initial_cold_refill_cycles': initial['cycles'],
        'cold_first_l1_request_to_hit_cycles': (min(x['response']['cycle'] for x in hits) - min(x['request']['cycle'] for x in result['lookups'])) if condition == 'cold' else None,
        'target_refills': len(walks), 'checks': 'PASS: geometry, successful CPU execution, translation, walk path and measured cache state'
    }


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--root', type=Path, default=Path('build-revimap/latency-pwc-reuse'))
    parser.add_argument('--seed', type=int, default=1)
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    root = args.root.resolve()
    args.output.mkdir(parents=True, exist_ok=True)
    rows = []
    for variant in VARIANTS:
        emulator = root / variant / 'emu'
        emulator_hash = digest(emulator)
        for kind in KINDS:
            for condition in CONDITIONS:
                name = f'{variant}-{kind}-{condition}'
                directory = root / 'runs' / variant / f'seed-{args.seed}'
                record_path = directory / f'{name}.run.json'
                record = json.loads(record_path.read_text())
                image = root / 'images' / f'{name}.bin'
                log = directory / f'{name}.log'
                assert record['result'] == 'PASS' and record['returncode'] == 0
                assert record['emulator_sha256'] == emulator_hash
                assert record['image_sha256'] == digest(image)
                assert record['log_sha256'] == digest(log)
                assert record['stderr_sha256'] == digest(log.with_suffix('.stderr.log'))
                manifest = json.loads(image.with_suffix('.json').read_text())
                analysis = analyze(log, manifest)
                result = validate(analysis, manifest)
                result.update(seed=args.seed, record=str(record_path), emulator_sha256=emulator_hash,
                              image_sha256=record['image_sha256'], trace_sha256=digest(Path(analysis['trace_log'])))
                analysis['validation'] = result['checks']
                (args.output / f'{name}.analysis.json').write_text(json.dumps(analysis, indent=2) + '\n')
                rows.append(result)
                print(name, result['l1_hit_cycles'], 'refill:', result['selected_refill_cycles'], flush=True)
    # Pairwise binary equality apart from the deliberately selected SATP mode.
    for kind in KINDS:
        for condition in CONDITIONS:
            a, b = [(root / 'images' / f'{v}-{kind}-{condition}.bin').read_bytes() for v in VARIANTS]
            assert len(a) == len(b)
            different = [i for i, (x, y) in enumerate(zip(a, b)) if x != y]
            assert different == [147], f'Unmatched workloads: {different}'
    report = {'memory_model': 'XiangShan default AXI4RAM; WITH_DRAMSIM3=0',
              'measurement': 'L1 accepted request to valid response; L2TLB accepted request to refill, including queue/PWC/memory time',
              'page_size': 4096, 'segment': 'canonical48 legacy', 'runs': rows}
    (args.output / 'results.json').write_text(json.dumps(report, indent=2) + '\n')
    columns = ['variant', 'kind', 'condition', 'seed', 'l1_hit_cycles', 'selected_refill_cycles',
               'selected_pte_memory_reads', 'selected_pte_ram_reads', 'initial_cold_refill_cycles',
               'cold_first_l1_request_to_hit_cycles']
    with (args.output / 'results.csv').open('w') as stream:
        writer = csv.DictWriter(stream, fieldnames=columns, extrasaction='ignore', lineterminator='\n')
        writer.writeheader()
        writer.writerows(rows)


if __name__ == '__main__':
    main()
