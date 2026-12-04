"""Regression checks for cycle accounting; these are not CPU correctness tests."""
import sys
import copy
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from revimap_latency_analyze import analyze, events
from revimap_latency_report import validate


class TraceAccountingTest(unittest.TestCase):
    va = 128 << 39

    def request(self, cycle):
        return (f"XLAT L1_REQ name=ldtlb fetch=0 port=0 cycle={cycle} "
                f"va=0x{self.va:x} cmd=0 kill=0 bypass=0")

    def response(self, cycle, ready=1):
        return (f"XLAT L1_RESP name=ldtlb fetch=0 port=0 cycle={cycle} "
                f"va=0x{self.va:x} ready={ready} miss=0 pa=0x80200000 pf=0 af=0")

    def extract(self, lines):
        manifest = {'experiment': 'fixture', 'kind': 'data', 'condition': 'cold',
                    'target_va': self.va, 'target_pte_path': []}
        prefix = [f"XLAT WALK_REQ port=1 cycle=10 vpn=0x{self.va >> 12:x} mode=9",
                  f"XLAT WALK_RESP port=1 cycle=20 tag=0x{self.va >> 15:x} level=0 pf=0 af=0"]
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory) / 'fixture.log'
            path.write_text('\n'.join(prefix + lines + ['HIT GOOD TRAP']))
            return analyze(path, manifest)

    def test_back_to_back_same_address(self):
        # A request accepted on the response edge belongs to the NEXT lookup.
        result = self.extract([self.request(30), self.request(31), self.response(31), self.response(32)])
        self.assertEqual([x['cycles'] for x in result['lookups']], [1, 1])
        self.assertEqual(result['walks'][0]['cycles'], 10)

    def test_canceled_input_and_held_output(self):
        result = self.extract([self.request(30), self.request(40),
                               self.response(41, ready=0), self.response(42)])
        self.assertEqual([x['cycles'] for x in result['lookups']], [1])
        self.assertEqual([x['cycle'] for x in result['superseded_l1_requests']], [30])


class TraceIntegrityTest(unittest.TestCase):
    def test_custom_fence_policy_and_leaf_path(self):
        # Synthetic report fixtures exercise validation only, not CPU timing.
        with tempfile.TemporaryDirectory() as directory:
            trace = Path(directory) / 'fixture.log'
            trace.write_text('')
            addresses = [0x80000000, 0x90000000, 0x91000000]
            manifest = dict(schema=2, variant='fixture', kind='data', region='middle',
                            condition='warm-memory-fenced', satp_mode=13, expected_leaf_level=0,
                            target_va=1 << 48, page_bytes=65536,
                            target_pte_path=[{'cacheline': a} for a in addresses],
                            custom_nonleaf_fence_policy='native')
            initial = dict(cycles=10, request=dict(mode=13, cycle=10, log_line=1),
                           response=dict(level=0, cycle=20, log_line=10),
                           pte_memory_requests=[dict(addr=a) for a in addresses])
            selected = dict(cycles=10, request=dict(mode=13, cycle=30, log_line=20),
                            response=dict(level=0, cycle=40, log_line=30),
                            pte_memory_requests=[dict(addr=addresses[-1])])
            result = dict(trace_log=str(trace), walks=[initial, selected],
                          unmatched_walk_requests=[], lookups=[dict(cycles=1, miss=False)],
                          target_pte_dram_requests=[dict(addr=a, log_line=i+2) for i, a in enumerate(addresses)],
                          fences=[dict(event='WALK_FENCE', va=1 << 48, cycle=25)])
            self.assertEqual(validate(result, manifest)['selected_pte_memory_reads'], 1)
            wrong = copy.deepcopy(result)
            wrong['walks'][-1]['pte_memory_requests'][0]['addr'] = addresses[0]
            with self.assertRaisesRegex(AssertionError, 'wrong PTEs'):
                validate(wrong, manifest)
            old = copy.deepcopy(result)
            old['walks'][-1]['pte_memory_requests'] = initial['pte_memory_requests']
            with self.assertRaisesRegex(AssertionError, 'expected warm/flush path'):
                validate(old, manifest)
            del manifest['custom_nonleaf_fence_policy']
            self.assertEqual(validate(old, manifest)['selected_pte_memory_reads'], 3)
            with self.assertRaisesRegex(AssertionError, 'expected warm/flush path'):
                validate(result, manifest)

            # Full fence must force all PTE levels even on fixed hardware.
            manifest['condition'] = 'warm-memory-cold-pwc'
            old['fences'][0].update(rs1=1, rs2=1)
            self.assertEqual(validate(old, manifest)['selected_pte_memory_reads'], 3)
            missing = copy.deepcopy(old)
            missing['walks'][-1]['pte_memory_requests'] = selected['pte_memory_requests']
            with self.assertRaisesRegex(AssertionError, 'skipped or reordered'):
                validate(missing, manifest)
            targeted = copy.deepcopy(old)
            targeted['fences'][0]['rs1'] = 0
            with self.assertRaisesRegex(AssertionError, 'Missing full'):
                validate(targeted, manifest)
            ram_miss = copy.deepcopy(old)
            ram_miss['target_pte_dram_requests'].append(dict(addr=addresses[0], log_line=25))
            with self.assertRaisesRegex(AssertionError, 'backing RAM'):
                validate(ram_miss, manifest)

    def test_rejects_truncated_events(self):
        with self.assertRaisesRegex(AssertionError, 'Incomplete trace'):
            events('XLAT WALK_RESP port=0 cycle=42 tag=0x123 level=0')

    def test_rejects_interleaved_diagnostics(self):
        with self.assertRaisesRegex(AssertionError, 'Corrupt trace'):
            events('XLAT WALK_RESP port=0 cycle=42 tag=0x123 level=emu pf=0 af=0')

    def test_separate_trace_stream(self):
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory) / 'cpu.log'
            path.write_text('HIT GOOD TRAP')
            path.with_suffix('.stderr.log').write_text('\n'.join([
                'XLAT WALK_REQ port=1 cycle=10 vpn=0x400000000 mode=9',
                'XLAT WALK_RESP port=1 cycle=20 tag=0x80000000 level=0 pf=0 af=0',
                'XLAT L1_REQ name=ldtlb fetch=0 port=0 cycle=30 va=0x400000000000 cmd=0 kill=0 bypass=0',
                'XLAT L1_RESP name=ldtlb fetch=0 port=0 cycle=31 va=0x400000000000 ready=1 miss=0 pa=0x80200000 pf=0 af=0',
            ]))
            result = analyze(path, {'experiment': 'fixture', 'kind': 'data', 'condition': 'cold',
                                    'target_va': 128 << 39, 'target_pa': 0x80200000, 'target_pte_path': []})
            self.assertEqual(result['trace_log'], str(path.with_suffix('.stderr.log')))
            self.assertEqual(result['lookups'][0]['cycles'], 1)


if __name__ == '__main__':
    unittest.main()
