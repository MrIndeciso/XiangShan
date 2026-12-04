#!/usr/bin/env python3
"""Extract translation interface events from a passing full-CPU simulation.

Raw events and every matched latency are retained for auditing. Cycle differences
are only computed within one module's counter domain. AXI backing-memory events
establish cold/warm line traffic; their counter is not mixed with TLB counters.
"""
import argparse
import json
import re
from collections import defaultdict
from pathlib import Path


EVENT_FIELDS = {
    'L1_REQ': 'name fetch port cycle va cmd kill bypass',
    'L1_RESP': 'name fetch port cycle va ready miss pa pf af',
    'L1_FENCE': 'name cycle va rs1 rs2',
    'WALK_REQ': 'port cycle vpn mode',
    'WALK_RESP': 'port cycle tag level pf af',
    'WALK_FENCE': 'cycle va rs1 rs2',
    'PTMEM_REQ': 'cycle id addr size',
    'PTMEM_RESP': 'cycle id denied',
    'DRAM_REQ': 'cycle id addr len',
    'DRAM_RESP': 'cycle id',
}


def events(text):
    result = []
    for number, line in enumerate(text.splitlines(), 1):
        match = re.search(r"XLAT (\w+) (.*)", line)
        if not match:
            continue
        item = {"event": match[1], "log_line": number}
        for key, value in re.findall(r"(\w+)=\s*(0x[0-9a-fA-F]+|[^\s]+)", match[2]):
            if value.startswith("0x"):
                item[key] = int(value, 16)
            elif value.isdigit():
                item[key] = int(value)
            else:
                item[key] = value
        assert item['event'] in EVENT_FIELDS, f"Unknown trace event on line {number}: {line}"
        for field in EVENT_FIELDS[item['event']].split():
            assert field in item, f"Incomplete trace event on line {number}: {line}"
            if field != 'name':
                assert isinstance(item[field], int), f"Corrupt trace field on line {number}: {line}"
        result.append(item)
    return result


def analyze(log, manifest):
    text = log.read_text(errors="replace")
    diagnostics = log.with_suffix(".stderr.log")
    stderr = diagnostics.read_text(errors="replace") if diagnostics.exists() else ""
    status_text = text + stderr
    assert "HIT GOOD TRAP" in status_text, f"CPU did not report success: {log}"
    # Chisel printf emits to stderr in this build. Keep line references in
    # the stream that actually contains events; never interleave two streams.
    assert not ("XLAT " in text and "XLAT " in stderr), "Trace events appear in both streams"
    trace_log = diagnostics if "XLAT " in stderr else log
    data = events(stderr if trace_log == diagnostics else text)
    assert data, "No translation events: check elaboration trace flag"
    target = manifest['target_va']
    fetch = int(manifest['kind'] == 'instruction')
    wanted_name = 'itlb' if fetch else 'ldtlb'
    target_vpn = target >> 12
    target_sector = target_vpn >> 3
    outstanding = defaultdict(list)
    superseded = []
    lookups = []
    walk_pending = defaultdict(list)
    walks = []
    for event in data:
        kind = event['event']
        if kind in ('L1_REQ', 'L1_RESP') and event.get('name') == wanted_name and event.get('va', 0) >> 12 == target_vpn:
            key = (event['name'], event['port'])
            if kind == 'L1_REQ' and not event['kill'] and not event['bypass']:
                outstanding[key].append(event)
            elif kind == 'L1_RESP':
                # TLB registers accepted requests, so a response cannot belong
                # to an input accepted on this same edge. This matters for
                # back-to-back same-address requests on a pipelined port.
                candidates = [x for x in outstanding[key] if x['cycle'] < event['cycle'] and x['va'] == event['va']]
                if candidates:
                    request = candidates[-1]
                    superseded.extend(x for x in outstanding[key] if x['cycle'] < request['cycle'])
                    outstanding[key] = [x for x in outstanding[key] if x['cycle'] > request['cycle']]
                    lookups.append({'cycles': event['cycle'] - request['cycle'], 'miss': bool(event['miss']),
                                    'request': request, 'response': event})
        elif kind == 'WALK_REQ' and event['vpn'] >> 3 == target_sector:
            walk_pending[event['port']].append(event)
        elif kind == 'WALK_RESP' and event['tag'] == target_sector:
            for request in walk_pending[event['port']]:
                walks.append({'cycles': event['cycle'] - request['cycle'], 'request': request, 'response': event})
            walk_pending[event['port']].clear()
    target_lines = {x['cacheline'] for x in manifest['target_pte_path']}
    memory = [x for x in data if x['event'] == 'PTMEM_REQ' and (x['addr'] & ~63) in target_lines]
    dram = [x for x in data if x['event'] == 'DRAM_REQ' and (x['addr'] & ~63) in target_lines]
    for walk in walks:
        start, end = walk['request']['cycle'], walk['response']['cycle']
        walk['pte_memory_requests'] = [x for x in memory if start <= x['cycle'] <= end]
    assert lookups, "No target L1 lookups found"
    assert walks, "No initial target translation refill found"
    hits = [x for x in lookups if not x['miss']]
    assert all(not x['response']['pf'] and not x['response']['af'] for x in hits), 'Target L1 translation fault'
    if 'target_pa' in manifest:
        assert all(x['response']['pa'] == manifest['target_pa'] + (x['response']['va'] & (manifest.get('page_bytes', 4096) - 1))
                   for x in hits), 'Target translation returned an unexpected physical address'
    assert all(not x['response']['pf'] and not x['response']['af'] for x in walks), 'Target page-walk fault'
    return {
        'experiment': manifest['experiment'], 'log': str(log), 'trace_log': str(trace_log), 'target_va': target,
        'memory_model': 'XiangShan default AXI4RAM, WITH_DRAMSIM3=0',
        'condition': manifest['condition'], 'lookups': lookups, 'walks': walks,
        'target_pte_memory_requests': memory, 'target_pte_dram_requests': dram,
        'unmatched_l1_requests': [x for pending in outstanding.values() for x in pending],
        'superseded_l1_requests': superseded,
        'unmatched_walk_requests': [x for pending in walk_pending.values() for x in pending],
        'fences': [x for x in data if x['event'].endswith('_FENCE')],
        'validation': 'Raw extraction only: inspect warm/cold invariants and speculative/canceled requests before summarizing',
    }


if __name__ == '__main__':
    parser = argparse.ArgumentParser()
    parser.add_argument('log', type=Path)
    parser.add_argument('manifest', type=Path)
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    result = analyze(args.log, json.loads(args.manifest.read_text()))
    args.output.write_text(json.dumps(result, indent=2) + '\n')
    print(result['experiment'], 'L1 observations:', len(result['lookups']),
          'walk/refill latencies:', [x['cycles'] for x in result['walks']],
          'target PTE RAM reads:', len(result['target_pte_dram_requests']))
