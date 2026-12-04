#!/usr/bin/env python3
"""Generate self-checking RV64 CPU tests and packed page tables without a cross compiler."""
import argparse
import json
import struct
from pathlib import Path

BASE = 0x80000000
DATA = 0x80200000
MASK64 = (1 << 64) - 1
FLAGS = 0xcf  # V, R, W, X, A, D; supervisor mapping.
VALUE = 0x1122334455667788
EXPERIMENTS = {
    "radix48": (9, 48), "radix57": (10, 57), "revimap57": (12, 57),
    "radix64": (11, 64), "revimap64-ecpt": (13, 64),
}

# One registry shared by the build, image, run and report stages.
PROFILES = {
    "radix48": {"config": "Radix48FpgaConfig", "mode": 9, "bits": 48},
    "radix57": {"config": "Radix57FpgaConfig", "mode": 10, "bits": 57},
    "radix64": {"config": "Radix64FpgaConfig", "mode": 11, "bits": 64},
    "revimap57-2m": {"config": "Revimap57FpgaConfig", "mode": 12, "bits": 57, "middle_bits": 57, "page_bits": 21},
    "revimap64-ecpt-2m": {"config": "Revimap64EcptFpgaConfig", "mode": 13, "bits": 64, "middle_bits": 57, "page_bits": 21},
    "revimap55-64k": {"config": "Revimap55_64kFpgaConfig", "mode": 12, "bits": 55, "middle_bits": 55, "page_bits": 16},
    "revimap64-ecpt-64k": {"config": "Revimap64Ecpt64kFpgaConfig", "mode": 13, "bits": 64, "middle_bits": 55, "page_bits": 16},
}
EXPERIMENTS.update({name: (p["mode"], p["bits"]) for name, p in PROFILES.items()})


def crc49(tag, seed):
    crc = seed
    for bit in range(48, -1, -1):
        feedback = ((crc >> 31) ^ (tag >> bit)) & 1
        crc = ((crc << 1) & 0xffffffff) ^ (0x04c11db7 if feedback else 0)
    return crc


class Memory:
    def __init__(self):
        self.data = bytearray()
        self.next = 0x80800000
        self.allocations = []

    def write(self, address, payload):
        offset = address - BASE
        assert offset >= 0
        end = offset + len(payload)
        if len(self.data) < end:
            self.data.extend(bytes(end - len(self.data)))
        self.data[offset:end] = payload

    def u64(self, address, value):
        self.write(address, struct.pack("<Q", value & MASK64))

    def read64(self, address):
        offset = address - BASE
        if offset + 8 > len(self.data):
            return 0
        return struct.unpack_from("<Q", self.data, offset)[0]

    def alloc(self, size, name):
        self.next = (self.next + size - 1) & ~(size - 1)
        address = self.next
        self.next += size
        self.allocations.append({"name": name, "address": address, "bytes": size})
        self.write(address + size - 1, b"\0")
        return address


class Tables:
    def __init__(self, memory, experiment):
        self.mem = memory
        self.experiment = experiment
        self.mode, self.bits = EXPERIMENTS[experiment]
        self.root = memory.alloc(4096, "satp-root")
        profile = PROFILES.get(experiment, {})
        self.middle_bits = profile.get("middle_bits", 57)
        self.page_bits = profile.get("page_bits", 21)
        self.index_bits = 13 if self.page_bits == 16 else 18
        self.custom_levels = 3 if self.page_bits == 16 else 2
        self.root57 = memory.alloc(1 << (self.index_bits + 3), "revimap-middle-root") if self.mode >= 12 else 0
        self.ways = []
        if self.mode == 13:
            for way in range(4):
                self.ways.append({
                    "old": memory.alloc(512 * 64, f"ecpt-way{way}-old"),
                    "new": memory.alloc(1024 * 64, f"ecpt-way{way}-new"),
                    "old_seed": way + 1, "new_seed": 100 + way,
                })
        self.mappings = []

    @staticmethod
    def canonical(va, bits):
        signed = (va & MASK64)
        if signed >> 63:
            signed -= 1 << 64
        return -(1 << (bits - 1)) <= signed < (1 << (bits - 1))

    def map(self, va, pa, size=4096, flags=FLAGS):
        va &= MASK64
        assert va % size == 0 and pa % size == 0
        if self.mode >= 12 and not self.canonical(va, 48):
            if self.canonical(va, self.middle_bits):
                assert size == 1 << self.page_bits
                table = self.root57
                for level in range(self.custom_levels - 1, 0, -1):
                    shift = self.page_bits + self.index_bits * level
                    slot = table + ((va >> shift) & ((1 << self.index_bits) - 1)) * 8
                    pointer = self.mem.read64(slot)
                    if pointer == 0:
                        next_table = self.mem.alloc(1 << (self.index_bits + 3), f"revimap-level{level - 1}")
                        self.mem.u64(slot, ((next_table >> 12) << 10) | 1)
                    else:
                        assert pointer & 0xe == 0, "mapping overlaps an existing leaf"
                        next_table = (pointer >> 10) << 12
                    table = next_table
                leaf = table + ((va >> self.page_bits) & ((1 << self.index_bits) - 1)) * 8
                self.mem.u64(leaf, ((pa >> 12) << 10) | flags)
            else:
                assert self.mode == 13
                leaf = self.map_ecpt(va, pa, size, flags)
        else:
            levels = 4 if self.mode >= 12 else {9: 4, 10: 5, 11: 6}[self.mode]
            leaf_level = 1 if size == 1 << 21 else 0
            table = self.root
            for level in range(levels - 1, leaf_level, -1):
                slot = table + ((va >> (12 + 9 * level)) & 511) * 8
                pointer = self.mem.read64(slot)
                if pointer == 0:
                    next_table = self.mem.alloc(4096, f"radix-level{level - 1}")
                    self.mem.u64(slot, ((next_table >> 12) << 10) | 1)
                else:
                    assert pointer & 0xe == 0, "mapping overlaps an existing leaf"
                    next_table = (pointer >> 10) << 12
                table = next_table
            leaf = table + ((va >> (12 + 9 * leaf_level)) & 511) * 8
            self.mem.u64(leaf, ((pa >> 12) << 10) | flags)
        self.mappings.append({"virtual": va, "physical": pa, "size": size, "flags": flags, "leaf": leaf})
        return leaf

    def map_ecpt(self, va, pa, size, flags):
        assert size in (4096, 1 << 21)
        shift = 12 if size == 4096 else 21
        page = va >> shift
        tag, slot = page >> 3, page & 7
        way = 0 if size == 4096 else 2
        descriptor = self.ways[way]
        old_address = None
        for which, mask in (("old", 511), ("new", 1023)):
            index = crc49(tag, descriptor[which + "_seed"]) & mask
            address = descriptor[which] + index * 64
            old_tag = self.mem.read64(address)
            assert old_tag in (0, tag | (1 << 49)), "test builder encountered a cuckoo collision"
            self.mem.u64(address, tag | (1 << 49))
            entry = 1 | ((pa >> 12) << 1) | (flags << 37)
            self.mem.write(address + 64 // 8 + slot * 7, entry.to_bytes(7, "little"))
            if which == "old":
                old_address = address
        return old_address

    def csrs(self, resizing=True):
        result = [(0x180, (self.mode << 60) | (self.root >> 12))]
        if self.root57:
            result.append((0x5e0, self.root57 >> 12))
        for i, d in enumerate(self.ways):
            values = [d["old"] >> 12, d["new"] >> 12, 511 | (1023 << 32),
                      d["old_seed"] | (d["new_seed"] << 32), (1 << 62) | (int(resizing) << 63)]
            result.extend((0x5e1 + 5 * i + j, value) for j, value in enumerate(values))
        return result


class Program:
    def __init__(self):
        self.words = []
        self.labels = {}
        self.fixups = []

    def emit(self, word):
        self.words.append(word)

    def label(self, name):
        assert name not in self.labels
        self.labels[name] = BASE + 4 * len(self.words)

    @staticmethod
    def li_words(reg, value):
        value &= MASK64
        parts = [(value >> bit) & 2047 for bit in (55, 44, 33, 22, 11, 0)]
        words = [(parts[0] << 20) | (reg << 7) | 0x13]
        for part in parts[1:]:
            words.append((11 << 20) | (reg << 15) | (1 << 12) | (reg << 7) | 0x13)
            words.append((part << 20) | (reg << 15) | (reg << 7) | 0x13)
        return words

    def li(self, reg, value):
        self.words.extend(self.li_words(reg, value))

    def li_label(self, reg, label):
        self.fixups.append((len(self.words), "li", reg, label))
        self.words.extend([0] * 11)

    def jump(self, label):
        self.fixups.append((len(self.words), "jal", 0, label))
        self.emit(0)

    def addi(self, dst, src, value):
        assert -2048 <= value < 2048
        self.emit(((value & 4095) << 20) | (src << 15) | (dst << 7) | 0x13)

    def csr_write(self, csr, reg):
        self.emit((csr << 20) | (reg << 15) | (1 << 12) | 0x73)

    def csr_read(self, reg, csr):
        self.emit((csr << 20) | (2 << 12) | (reg << 7) | 0x73)

    def ld(self, dst, address, offset=0):
        self.emit(((offset & 4095) << 20) | (address << 15) | (3 << 12) | (dst << 7) | 3)

    def sd(self, value, address, offset=0):
        imm = offset & 4095
        self.emit(((imm >> 5) << 25) | (value << 20) | (address << 15) | (3 << 12) | ((imm & 31) << 7) | 0x23)

    def assert_eq(self, left, right):
        self.emit((right << 20) | (left << 15) | (4 << 8) | 0x63)  # beq +8
        self.jump("bad")

    def bytes(self):
        words = list(self.words)
        for index, kind, reg, label in self.fixups:
            address = self.labels[label]
            if kind == "li":
                words[index:index + 11] = self.li_words(reg, address)
            else:
                offset = address - (BASE + index * 4)
                assert -(1 << 20) <= offset < 1 << 20 and offset % 2 == 0
                imm = offset & ((1 << 21) - 1)
                words[index] = (((imm >> 20) & 1) << 31) | (((imm >> 1) & 1023) << 21) | (((imm >> 11) & 1) << 20) | (((imm >> 12) & 255) << 12) | (reg << 7) | 0x6f
        return struct.pack("<" + "I" * len(words), *words)


def generate(experiment, destination):
    memory = Memory()
    tables = Tables(memory, experiment)
    mode, bits = EXPERIMENTS[experiment]
    tables.map(BASE, BASE, 1 << 21)
    addresses = [0x10000000, -(1 << 47)]
    if bits >= 55:
        addresses += [1 << 48, -(1 << ((tables.middle_bits if mode >= 12 else bits) - 1))]
    if bits == 64:
        addresses += [1 << 62, -(1 << 62)]
    for address in addresses:
        custom = mode >= 12 and not tables.canonical(address, 48) and tables.canonical(address, tables.middle_bits)
        size = 1 << tables.page_bits if custom else 4096
        tables.map(address, DATA, size)
        if size == 4096:
            tables.map(address + 4096, DATA + 4096, size)
    user_address = 0x20000000
    tables.map(user_address, DATA, 4096, FLAGS | 0x10)
    if mode == 13:
        addresses.append((1 << 62) + (1 << 25))
        tables.map(addresses[-1], DATA, 1 << 21)
    if tables.page_bits == 16 and mode >= 12:
        for i in range(16):
            memory.u64(DATA + (i << 12) + 128, VALUE ^ i)
            memory.write(DATA + (i << 12) + 256, struct.pack("<II", ((42 + i) << 20) | (9 << 7) | 0x13, (1 << 15) | 0x67))
        memory.u64(DATA + (1 << 16) - 8, VALUE ^ 0xabcdef)
        memory.u64(DATA + (1 << 16), VALUE ^ 0x123456)
        for address in addresses:
            if not tables.canonical(address, 48) and tables.canonical(address, tables.middle_bits):
                tables.map(address + (1 << 16), DATA + (1 << 16), 1 << 16)
    permission_cases = []
    if mode >= 12:
        size = 1 << tables.page_bits
        permission_cases.append((1 << 49, size))
    if mode == 13:
        permission_cases.append((1 << 61, 4096))
    for address, size in permission_cases:
        tables.map(address, DATA, size, 0xc3)  # valid read-only, accessed/dirty
        tables.map(address + size, DATA, size, 0x0f)  # missing accessed/dirty
    memory.u64(DATA, VALUE)
    memory.u64(DATA + (1 << 21) - 8, VALUE ^ 0xabcdef)
    memory.write(DATA + 4096, struct.pack("<II", (42 << 20) | (9 << 7) | 0x13, (1 << 15) | 0x67))
    program = Program()
    program.li(5, MASK64)
    program.csr_write(0x3b0, 5)
    program.li(5, 0x1f)
    program.csr_write(0x3a0, 5)
    if mode >= 12:
        # XiangShan's Smstateen gate requires M-mode to authorize later
        # supervisor accesses to the research CSRs (e.g. ECPT resize pointers).
        program.li(5, 1)
        program.csr_write(0x30c, 5)  # mstateen0.C
    program.li_label(5, "handler")
    program.csr_write(0x305, 5)
    for csr, value in tables.csrs():
        program.li(5, value)
        program.csr_write(csr, 5)
    program.emit(0x12000073)  # sfence.vma x0,x0
    program.li(5, 0x800)  # mstatus.MPP = S
    program.csr_write(0x300, 5)
    program.li_label(5, "supervisor")
    program.csr_write(0x341, 5)
    program.li(20, 0)
    program.emit(0x30200073)
    program.label("supervisor")
    for index, address in enumerate(addresses):
        program.li(5, address)
        program.ld(6, 5)
        program.li(7, VALUE)
        program.assert_eq(6, 7)
        program.li(6, VALUE ^ (index + 1))
        program.sd(6, 5)
        program.emit(0x12000073)
        program.ld(7, 5)
        program.assert_eq(6, 7)
        program.li(6, VALUE)
        program.sd(6, 5)
        program.emit(0x0000100f)  # fence.i
        program.li(5, address + 4096)
        program.emit((5 << 15) | (1 << 7) | 0x67)  # jalr ra,t0
        program.li(7, 42)
        program.assert_eq(9, 7)
        mapping = next(m for m in tables.mappings if m["virtual"] == (address & MASK64))
        if mapping["size"] in (1 << 16, 1 << 21):
            program.li(5, address + mapping["size"] - 8)
            program.ld(6, 5)
            program.li(7, VALUE ^ 0xabcdef)
            program.assert_eq(6, 7)
        if mapping["size"] == 1 << 16:
            for i in range(16):
                program.li(5, address + (i << 12) + 128)
                program.ld(6, 5)
                program.li(7, VALUE ^ i)
                program.assert_eq(6, 7)
                program.li(5, address + (i << 12) + 256)
                program.emit((5 << 15) | (1 << 7) | 0x67)
                program.li(7, 42 + i)
                program.assert_eq(9, 7)
            program.li(5, address + (1 << 16))
            program.ld(6, 5)
            program.li(7, VALUE ^ 0x123456)
            program.assert_eq(6, 7)
    expected_faults = 0

    def expect_fault(address, operation="load"):
        nonlocal expected_faults
        cause = {"load": 13, "store": 15, "fetch": 12}[operation]
        label = f"resume{expected_faults}"
        program.li(21, address)
        program.li(22, cause)
        program.li_label(23, label)
        program.li(5, address)
        if operation == "load":
            program.ld(6, 5)
        elif operation == "store":
            program.sd(6, 5)
        else:
            program.emit((5 << 15) | (1 << 7) | 0x67)  # jalr ra,t0
        program.jump("bad")  # A successful access must fail this test.
        program.label(label)
        expected_faults += 1

    expect_fault(user_address)
    expect_fault(user_address, "store")
    expect_fault(user_address, "fetch")
    program.li(5, 1 << 18)
    program.emit((0x100 << 20) | (5 << 15) | (2 << 12) | 0x73)  # csrrs x0,sstatus,t0
    program.li(5, user_address)
    program.ld(6, 5)
    program.li(7, VALUE)
    program.assert_eq(6, 7)
    # SUM permits data access but never supervisor instruction fetch from U pages.
    expect_fault(user_address, "fetch")
    for operation in ("load", "store", "fetch"):
        expect_fault(0x30000000, operation)
    if bits < 64:
        for operation in ("load", "store", "fetch"):
            expect_fault(1 << (bits - 1), operation)
    for address, size in permission_cases:
        program.li(5, address)
        program.ld(6, 5)
        program.li(7, VALUE)
        program.assert_eq(6, 7)
        expect_fault(address, "store")
        expect_fault(address, "fetch")
        for operation in ("load", "store", "fetch"):
            expect_fault(address + size, operation)
    # Change ASID, fence that ASID, and repeat both data and instruction translations.
    program.li(5, (mode << 60) | (1 << 44) | (tables.root >> 12))
    program.csr_write(0x180, 5)
    program.li(6, 1)
    program.emit(0x12000073 | (6 << 20))  # sfence.vma x0,t1
    for address in addresses:
        program.li(5, address)
        program.ld(6, 5)
        program.li(7, VALUE)
        program.assert_eq(6, 7)
        program.li(5, address + 4096)
        program.emit((5 << 15) | (1 << 7) | 0x67)
        program.li(7, 42)
        program.assert_eq(9, 7)
    if mode == 13:
        for pointer in (256, 512):
            for way in range(4):
                program.li(5, (1 << 62) | (1 << 63) | pointer)
                program.csr_write(0x5e5 + 5 * way, 5)
            program.emit(0x12000073)
            for address in addresses[-3:]:
                program.li(5, address)
                program.ld(6, 5)
                program.li(7, VALUE)
                program.assert_eq(6, 7)
                program.li(5, address + 4096)
                program.emit((5 << 15) | (1 << 7) | 0x67)
                program.li(7, 42)
                program.assert_eq(9, 7)
    program.li(7, expected_faults)
    program.assert_eq(20, 7)
    program.li(10, 0)
    program.emit((10 << 15) | 0x6b)
    program.jump("bad")
    program.label("handler")
    program.csr_read(5, 0x342)
    program.assert_eq(5, 22)
    program.csr_read(5, 0x343)
    program.assert_eq(5, 21)
    program.csr_write(0x341, 23)
    program.addi(20, 20, 1)
    program.emit(0x30200073)
    program.label("bad")
    program.li(10, 1)
    program.emit((10 << 15) | 0x6b)
    program.jump("bad")
    code = program.bytes()
    assert len(code) < 1 << 21
    memory.write(BASE, code)
    destination.mkdir(parents=True, exist_ok=True)
    (destination / f"{experiment}.bin").write_bytes(memory.data)
    manifest = {"experiment": experiment, "satp_mode": mode, "host_bits": bits,
                "profile": PROFILES.get(experiment, {}), "physical_bits": 48, "entry": BASE, "program_bytes": len(code),
                "expected_faults": expected_faults, "virtual_test_addresses": [a & MASK64 for a in addresses],
                "csrs": tables.csrs(), "mappings": tables.mappings, "allocations": memory.allocations,
                "labels": program.labels}
    (destination / f"{experiment}.json").write_text(json.dumps(manifest, indent=2) + "\n")
    return manifest


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    for name in EXPERIMENTS:
        result = generate(name, args.output)
        print(name, "program bytes:", result["program_bytes"], "expected faults:", result["expected_faults"])
