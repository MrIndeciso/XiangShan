"""Independent checks of page-table geometry and workload coverage."""
import json
import struct
import sys
import tempfile
import unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from revimap_baremetal import BASE, DATA, Memory, Tables, PROFILES, generate
from revimap_eval import cases, measurement_cases, baseline_compatibility, SP_CAPTURE_BEFORE, SP_CAPTURE_AFTER, digest
from revimap_latency_images import generate as latency_image
from revimap_image_check import Machine


class ProfilesTest(unittest.TestCase):
    def test_controlled_cold_legacy_layouts_match(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            for size in (4096, 1 << 21):
                for sample in (0, 7):
                    baseline = None
                    for variant in ('radix48', 'revimap57-2m', 'revimap64-ecpt-2m', 'revimap55-64k', 'revimap64-ecpt-64k'):
                        m = latency_image(variant, 'data', 'cold', root, table_variant=variant,
                                          mode=PROFILES[variant]['mode'], region='radix' if variant == 'radix48' else 'legacy',
                                          page_bytes=size, sample=sample, isolate_cold=True)
                        comparable = {key: m[key] for key in ('target_pte_path', 'boot_pte_path', 'supervisor_code_sha256', 'labels')}
                        if baseline is None: baseline = comparable
                        self.assertEqual(baseline, comparable)
                        self.assertEqual(m['labels']['supervisor'], BASE + 4096)
                        allocations = sorted((a['address'], a['address'] + a['bytes']) for a in m['allocations'])
                        self.assertTrue(all(a[1] <= b[0] for a, b in zip(allocations, allocations[1:])))
                        self.assertTrue(Machine(root / (m['experiment'] + '.bin')).run()['result'].startswith('PASS'))

    def test_case_matrix(self):
        self.assertEqual(sum(len(list(cases(v))) for v in PROFILES), 176)
        for variant in PROFILES:
            entries = list(cases(variant))
            self.assertEqual({x[2] for x in entries}, {'data', 'instruction'})
            for region, size, _, _, va in entries:
                self.assertEqual(va % size, 0)
                if region == 'middle':
                    self.assertEqual(size, 1 << PROFILES[variant]['page_bits'])
                    self.assertFalse(Tables.canonical(va, 48))
                    self.assertTrue(Tables.canonical(va, PROFILES[variant]['middle_bits']))

    def test_cold_samples_are_distinct_and_cold(self):
        self.assertEqual(sum(len(list(measurement_cases(v, 8))) for v in PROFILES), 330)
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            for variant, region, size in (('radix64', 'radix', 4096),
                                         ('revimap55-64k', 'middle', 65536),
                                         ('revimap64-ecpt-64k', 'ecpt', 4096)):
                va = (1 << 48) if region == 'middle' else (1 << 62)
                manifests = [latency_image(variant, 'data', 'cold', root, table_variant=variant,
                             mode=PROFILES[variant]['mode'], target=va, region=region,
                             page_bytes=size, sample=sample) for sample in (0, 7)]
                self.assertNotEqual(manifests[0]['target_va'], manifests[1]['target_va'])
                for m in manifests:
                    self.assertEqual(m['target_va'] % size, 0)
                    self.assertFalse({x['cacheline'] for x in m['target_pte_path']} &
                                     {x['cacheline'] for x in m['boot_pte_path']})
                    self.assertTrue(Machine(root / (m['experiment'] + '.bin')).run()['result'].startswith('PASS'))

    def test_baseline_reuse_rejects_any_unguarded_hardware_change(self):
        cache = 'src/main/scala/xiangshan/cache/mmu/PageTableCache.scala'
        real = Path(__file__).resolve().parents[2] / cache
        after = real.read_text()
        self.assertEqual(after.count(SP_CAPTURE_AFTER), 1)
        before = after.replace(SP_CAPTURE_AFTER, SP_CAPTURE_BEFORE, 1)
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            current, previous = root / 'source', root / 'source-history/old-1'
            for folder, text in ((current, after), (previous, before)):
                (folder / cache).parent.mkdir(parents=True)
                (folder / cache).write_text(text)
            old = {'fingerprint': 'old', 'hardware_files': {cache: digest(previous / cache), 'src/main/scala/top/Configs.scala': 'same'}}
            new = {'fingerprint': 'new', 'hardware_files': {cache: digest(current / cache), 'src/main/scala/top/Configs.scala': 'same'}}
            (previous / 'snapshot.json').write_text(json.dumps(old))
            (current / 'snapshot.json').write_text(json.dumps(new))
            for variant in ('radix48', 'radix57', 'radix64'):
                self.assertIsNotNone(baseline_compatibility(root, variant, 'old'))
            self.assertIsNone(baseline_compatibility(root, 'revimap55-64k', 'old'))
            new['hardware_files']['src/main/scala/top/Configs.scala'] = 'changed'
            (current / 'snapshot.json').write_text(json.dumps(new))
            self.assertIsNone(baseline_compatibility(root, 'radix64', 'old'))
            new['hardware_files']['src/main/scala/top/Configs.scala'] = 'same'
            (current / cache).write_text(after + '\n// unrelated source change\n')
            new['hardware_files'][cache] = digest(current / cache)
            (current / 'snapshot.json').write_text(json.dumps(new))
            self.assertIsNone(baseline_compatibility(root, 'radix64', 'old'))

    def test_custom_table_geometry_independently(self):
        for variant, shifts, mask, size in (
            ('revimap55-64k', (42, 29, 16), 8191, 65536),
            ('revimap57-2m', (39, 21), 262143, 2097152),
        ):
            memory = Memory(); tables = Tables(memory, variant)
            va, pa = (1 << 48) + 0x1234000000, 0x80200000
            va &= ~(size - 1)
            tables.map(va, pa, size)
            table = tables.root57
            self.assertEqual(table % size, 0)
            for index, shift in enumerate(shifts):
                pte = memory.read64(table + ((va >> shift) & mask) * 8)
                if index < len(shifts) - 1:
                    self.assertEqual(pte & 255, 1)
                    table = (pte >> 10) << 12
                    self.assertEqual(table % size, 0)
                else:
                    self.assertEqual(pte & 255, 0xcf)
                    self.assertEqual((pte >> 10) << 12, pa)
                    self.assertEqual(pte >> 63, 0)  # no architectural NAPOT encoding on disk

    def test_new_cpu_correctness_images(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            for variant in ('revimap55-64k', 'revimap64-ecpt-64k'):
                manifest = generate(variant, root)
                result = Machine(root / f'{variant}.bin').run()
                self.assertTrue(result['result'].startswith('PASS'))
                self.assertGreaterEqual(manifest['expected_faults'], 7)
                self.assertTrue(any(m['size'] == 65536 for m in manifest['mappings']))

    def test_supervisor_custom_csrs_require_machine_enable(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            generate('revimap64-ecpt-64k', root)
            image = root / 'revimap64-ecpt-64k.bin'
            data = bytearray(image.read_bytes())
            enable = struct.pack('<I', (0x30c << 20) | (5 << 15) | (1 << 12) | 0x73)
            index = data.index(enable)
            data[index:index + 4] = struct.pack('<I', 0x13)
            image.write_bytes(data)
            with self.assertRaisesRegex(AssertionError, 'test reported failure'):
                Machine(image).run()

    def test_instruction_subpage_alias_is_detected(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            generate('revimap55-64k', root)
            image = root / 'revimap55-64k.bin'
            data = bytearray(image.read_bytes())
            # Returning subpage zero's value from subpage seven must fail.
            offset = DATA - BASE + (7 << 12) + 256
            data[offset:offset + 4] = struct.pack('<I', (42 << 20) | (9 << 7) | 0x13)
            image.write_bytes(data)
            with self.assertRaisesRegex(AssertionError, 'test reported failure'):
                Machine(image).run()


if __name__ == '__main__':
    unittest.main()
