#!/usr/bin/env python3
"""Full-CPU translation workloads with auditable PTE paths and cache conditions.

Optional cold isolation uses partitioned table allocation and a common resident
measurement program after CSR initialization. Loading an image initializes RAM,
not hardware caches. Each cold sample starts a fresh emulator.
"""
import argparse
import hashlib
import json
import struct
from pathlib import Path

from revimap_baremetal import BASE, DATA, VALUE, Memory, Program, Tables, PROFILES, crc49

TARGETS = {"data": 128 << 39, "instruction": 192 << 39}
CODE = 0x80400000
CONDITIONS = ("cold", "warm-hit", "warm-caches-l1-evicted", "warm-memory-fenced")
# Optional extra condition; keep historical evaluation cohorts reproducible.
COLD_PWC = "warm-memory-cold-pwc"


class PartitionedMemory(Memory):
    """Keep native table addresses independent of optional translation formats."""
    def __init__(self):
        super().__init__()
        self.cursors = {'native': 0x80800000, 'middle': 0x81000000, 'ecpt': 0x81800000}
        self.limits = {name: start + (8 << 20) for name, start in self.cursors.items()}

    def alloc(self, size, name):
        pool = 'ecpt' if name.startswith('ecpt-') else 'middle' if name.startswith('revimap-') else 'native'
        self.next = self.cursors[pool]
        address = super().alloc(size, name)
        assert self.next <= self.limits[pool], f'{pool} table partition exhausted'
        self.cursors[pool] = self.next
        return address


def pte_path(memory, root, va, levels=4):
    result = []
    table = root
    for level in range(levels - 1, -1, -1):
        address = table + ((va >> (12 + 9 * level)) & 511) * 8
        pte = memory.read64(address)
        result.append({"level": level, "address": address, "cacheline": address & ~63})
        if pte & 0xe:
            break
        table = (pte >> 10) << 12
    return result


def generate(variant, kind, condition, output, table_variant="radix48", mode=None, target=None, region=None, page_bytes=4096, sample=0, isolate_cold=False):
    assert not isolate_cold or condition == 'cold'
    memory = PartitionedMemory() if isolate_cold else Memory()
    # Mode 13's legacy region uses ordinary four-level tables at the SATP root.
    tables = Tables(memory, table_variant)
    levels = {9: 4, 10: 5, 11: 6, 12: 4, 13: 4}[tables.mode]
    mode = (9 if variant == "radix48" else 13) if mode is None else mode
    target = TARGETS[kind] if target is None else target
    assert sample >= 0 and (sample == 0 or (kind == "data" and condition == "cold"))
    # Independent cold processes, distinct aligned target pages and a fixed
    # startup phase sweep. This samples boot/IFetch contention reproducibly;
    # repeating a deterministic identical image would add no information.
    target += sample * (17 << 21)
    physical = DATA if kind == "data" else CODE
    tables.map(BASE, BASE, 1 << 21)
    tables.map(target, physical, page_bytes)
    # 64 distinct L1 sector tags exceed its 48 ways. Avoid PWC leaf-cache set 0
    # (the target) and set 31 (whose next-sector prefetch could enter set 0), so
    # eviction pressure is on the L1 rather than the target's PWC cache set.
    groups = [(i // 30) * 32 + (i % 30) + 1 for i in range(64)]
    eviction_addresses = [target + (1 << 21) + group * (8 << 12) for group in groups]
    eviction_page_bytes = page_bytes
    if page_bytes != 4096:
        eviction_addresses = [target + (i + 1) * page_bytes for i in range(64)]
    if condition == 'warm-caches-l1-evicted' and (region in ('middle', 'ecpt') or page_bytes == 1 << 21):
        # The shared complete-leaf SP cache has 16 entries. Ordinary legacy
        # 4KiB translations evict L1 without replacing the measured SP leaf.
        # This isolates retained-cache latency, not cache capacity/thrashing.
        eviction_page_bytes = 4096
        eviction_addresses = [0x20000000 + group * (8 << 12) for group in groups]
    for address in eviction_addresses:
        tables.map(address, physical, eviction_page_bytes)
    memory.u64(DATA, VALUE)
    memory.write(CODE, struct.pack("<II", (42 << 20) | (9 << 7) | 0x13, (1 << 15) | 0x67))
    program = Program()
    program.li(5, (1 << 64) - 1)
    program.csr_write(0x3b0, 5)
    program.li(5, 0x1f)
    program.csr_write(0x3a0, 5)
    program.li_label(5, "bad")
    program.csr_write(0x305, 5)
    for csr, value in tables.csrs(resizing=False):
        if csr == 0x180:
            value = (mode << 60) | (tables.root >> 12)
        program.li(5, value)
        program.csr_write(csr, 5)
    program.emit(0x12000073)
    program.li(5, 0x800)
    program.csr_write(0x300, 5)
    program.li_label(5, "supervisor")
    program.csr_write(0x341, 5)
    program.emit(0x30200073)
    if isolate_cold:
        # CSR initialization lengths differ. Put all measured supervisor code
        # at the same physical PC, independently of those initialization bytes.
        assert len(program.words) * 4 <= 4096
        while len(program.words) * 4 < 4096:
            program.emit(0x13)
    program.label("supervisor")

    def access(address, label):
        program.label(label)
        program.li(5, address)
        if kind == "data":
            program.ld(6, 5)
            program.li(7, VALUE)
            program.assert_eq(6, 7)
        else:
            program.addi(9, 0, 0)
            program.emit((5 << 15) | (1 << 7) | 0x67)
            program.li(7, 42)
            program.assert_eq(9, 7)
        # Serialize accesses and allow refill/prefetch activity to settle. This
        # delay is outside the interface-to-interface latency being measured.
        program.emit(0x0ff0000f)  # fence iorw,iorw
        for _ in range(64):
            program.addi(31, 31, 1)

    if condition != "cold":
        access(target, "warmup")
    if condition == "warm-caches-l1-evicted":
        for i, address in enumerate(eviction_addresses):
            access(address, f"evict_{i}")
    elif condition in ("warm-memory-fenced", COLD_PWC):
        program.li(5, target)
        # A full translation fence invalidates nonleaf PWCs too, while leaving
        # ordinary memory caches intact. Target and boot PTE paths are disjoint.
        program.emit(0x12000073 if condition == COLD_PWC else 0x12000073 | (5 << 15))
        for _ in range(64):
            program.addi(31, 31, 1)
    if isolate_cold:
        program.emit(0x0ff0000f)  # drain prior data-memory activity
        program.li(28, 512 + sample * 7)
        program.label('quiesce')
        program.addi(28, 28, -1)
        program.emit((28 << 15) | (4 << 8) | 0x63)  # beq x28,x0,+8
        program.jump('quiesce')
        # XiangShan decodes CSRRW as noSpecExec/blockBackward. This prevents
        # a wrongly predicted loop exit from speculatively starting the load.
        # sscratch does not flush or prewarm the target translation.
        program.csr_write(0x140, 0)
    else:
        for _ in range(sample * 7):
            program.addi(31, 31, 1)
    repeats = 8 if condition == "warm-hit" else 1
    for i in range(repeats):
        access(target, f"measurement_{i}")
    program.li(10, 0)
    program.emit((10 << 15) | 0x6b)
    program.label("bad")
    program.li(10, 1)
    program.emit((10 << 15) | 0x6b)
    program.jump("bad")
    code = program.bytes()
    assert len(code) < 1 << 21
    memory.write(BASE, code)
    name = f"{variant}-{kind}-{condition}"
    if region is not None:
        name = f"{variant}-{region}-{page_bytes}-{kind}-{condition}"
    if sample:
        name += f"-sample-{sample:02d}"
    manifest = {
        "experiment": name, "sample": sample, "startup_phase_instructions": 0 if isolate_cold else sample * 7, "variant": variant, "kind": kind, "condition": condition,
        "satp_mode": mode, "table_variant": table_variant, "table_levels": levels, "expected_faults": 0, "target_va": target,
        "target_pa": physical, "page_bytes": page_bytes, "program_bytes": len(code),
        "target_pte_path": [] if region in ("middle", "ecpt") else pte_path(memory, tables.root, target, levels),
        "boot_pte_path": pte_path(memory, tables.root, BASE, levels),
        "eviction_addresses": eviction_addresses if condition == "warm-caches-l1-evicted" else [],
        "expected_target_accesses": repeats + int(condition != "cold"),
        "labels": program.labels, "mappings": tables.mappings,
        "allocations": memory.allocations,
        "cold_definition": "First target access in a fresh CPU simulation; no target PTE cache line overlaps the boot path",
        "warm_definition": "Target preaccess; L1 eviction preserves PWC/memory state, VA-specific fence invalidates leaf translations while retaining nonleaf PWC entries",
    }
    if isolate_cold:
        manifest.update(cold_protocol='partitioned-tables-settled-startup-v1',
                        quiescence_iterations=512 + sample * 7,
                        supervisor_code_sha256=hashlib.sha256(code[4096:]).hexdigest(),
                        cold_definition='Fresh CPU; partitioned physical tables; common supervisor PC; resident settling loop; target PTE lines must still come from RAM; ordinary instruction prefetch remains enabled')
    if region is not None:
        if eviction_page_bytes != page_bytes:
            manifest['eviction_page_bytes'] = eviction_page_bytes
        if region == "middle":
            if condition == "warm-memory-fenced":
                manifest['custom_nonleaf_fence_policy'] = 'native'
            shifts = [tables.page_bits + tables.index_bits * level for level in range(tables.custom_levels - 1, -1, -1)]
            table, path = tables.root57, []
            for shift in shifts:
                address = table + ((target >> shift) & ((1 << tables.index_bits) - 1)) * 8
                path.append({"level": shift, "address": address, "cacheline": address & ~63})
                table = (memory.read64(address) >> 10) << 12
            manifest["target_pte_path"] = path
        elif region == "ecpt":
            path = []
            for way, descriptor in enumerate(tables.ways):
                shift = 12 if way < 2 else 21
                address = descriptor["old"] + (crc49(target >> (shift + 3), descriptor["old_seed"]) & 511) * 64
                path.append({"level": way, "address": address, "cacheline": address})
            manifest["target_pte_path"] = path
        manifest.update(region=region, profile=PROFILES[variant], schema=2,
                        expected_leaf_level=1 if page_bytes == 1 << 21 else 0,
                        warm_definition="Preaccess then L1 pressure or a VA-specific fence; validate actual PTE and RAM traffic separately for each geometry")
    if condition == COLD_PWC:
        manifest.update(warm_definition='Target preaccess then SFENCE.VMA x0,x0; all target PTE levels must be read again with zero target backing-RAM reads',
                        translation_fence='all-addresses-all-asids',
                        warm_protocol='full-fence-hot-memory-v1')
    assert not ({x['cacheline'] for x in manifest['target_pte_path']} &
                {x['cacheline'] for x in manifest['boot_pte_path']})
    output.mkdir(parents=True, exist_ok=True)
    (output / f"{name}.bin").write_bytes(memory.data)
    (output / f"{name}.json").write_text(json.dumps(manifest, indent=2) + "\n")
    return manifest


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--pwc-mode", choices=("radix57", "radix64"),
                        help="Generate supplementary radix workloads for the extended CPU")
    args = parser.parse_args()
    if args.pwc_mode:
        mode, bit = (10, 55) if args.pwc_mode == "radix57" else (11, 62)
        for kind, va in TARGETS.items():
            for condition in CONDITIONS:
                result = generate("revimap64-ecpt", kind, condition, args.output,
                                  table_variant=args.pwc_mode, mode=mode, target=va | (1 << bit))
                print(result['experiment'], result['program_bytes'])
        raise SystemExit(0)
    for variant in ("radix48", "revimap64-ecpt"):
        for kind in TARGETS:
            for condition in CONDITIONS:
                result = generate(variant, kind, condition, args.output)
                print(result['experiment'], result['program_bytes'])
