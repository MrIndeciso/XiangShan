#!/usr/bin/env python3
"""Check generated RV64 tests with an independent, deliberately small interpreter.

This validates the test image and software page-table format. It is not a CPU
simulation and does not model TLBs, fences, pipelines, PMP, or guest translation.
Run the same images on the RTL simulator for hardware validation.
"""
import argparse
import json
from collections import Counter
from pathlib import Path

MASK = (1 << 64) - 1
BASE = 0x80000000


def signed(value, bits):
    value &= (1 << bits) - 1
    return value - (1 << bits) if value >> (bits - 1) else value


def crc_remainder(tag, seed):
    # Polynomial long division, independent of the generator's serial CRC loop.
    dividend = (seed << 49) ^ (tag << 32)
    polynomial = (1 << 32) | 0x04c11db7
    for degree in range(80, 31, -1):
        if dividend & (1 << degree):
            dividend ^= polynomial << (degree - 32)
    return dividend


class PageFault(Exception):
    def __init__(self, va, access):
        self.va = va
        self.cause = {"fetch": 12, "load": 13, "store": 15}[access]


class IllegalInstruction(PageFault):
    def __init__(self, instruction):
        self.va = instruction
        self.cause = 2


class Machine:
    def __init__(self, path):
        self.memory = bytearray(path.read_bytes())
        self.manifest = json.loads(path.with_suffix('.json').read_text())
        self.regs = [0] * 32
        self.csr = {0x300: 0}
        self.pc = BASE
        self.privilege = 3
        self.faults = Counter()
        self.regions = Counter()
        self.ecpt_tables = Counter()
        self.steps = 0

    def read(self, address, size):
        offset = address - BASE
        if offset < 0 or offset + size > len(self.memory):
            raise AssertionError(f"physical read outside test image: {address:#x}")
        return int.from_bytes(self.memory[offset:offset + size], 'little')

    def translate(self, va, access):
        va &= MASK
        satp = self.csr.get(0x180, 0)
        mode = satp >> 60
        if self.privilege == 3 or mode == 0:
            return va

        def fail():
            raise PageFault(va, access)

        def canonical(bits):
            return -(1 << (bits - 1)) <= signed(va, 64) < (1 << (bits - 1))

        profile = self.manifest.get('profile', {})
        middle_bits = profile.get('middle_bits', 57)
        page_bits = profile.get('page_bits', 21)
        if mode in (9, 10, 12) and not canonical(48 if mode == 9 else middle_bits if mode == 12 else 57):
            fail()
        custom = mode in (12, 13) and not canonical(48) and canonical(middle_bits)
        hashed = mode == 13 and not canonical(middle_bits)
        self.regions['ecpt64' if hashed else 'custom57' if custom else f'radix{mode}'] += 1
        if hashed:
            matches = []
            for way in range(4):
                start = 0x5e1 + 5 * way
                control = self.csr[start + 4]
                if not control & (1 << 62):
                    continue
                masks, seeds = self.csr[start + 2], self.csr[start + 3]
                shift = 12 if way < 2 else 21
                tag, slot = va >> (shift + 3), (va >> shift) & 7
                old_index = crc_remainder(tag, seeds & 0xffffffff) & (masks & 0xffffffff)
                pointer = control & ((1 << 33) - 1)
                use_new = bool(control & (1 << 63)) and old_index < pointer
                index = crc_remainder(tag, seeds >> 32) & (masks >> 32) if use_new else old_index
                address = (self.csr[start + int(use_new)] << 12) + index * 64
                self.ecpt_tables[f'{pointer}:{"new" if use_new else "old"}'] += 1
                header = self.read(address, 8)
                entry = self.read(address + 8 + slot * 7, 7)
                if (header & ((1 << 50) - 1)) == tag | (1 << 49) and entry & 1:
                    assert header >> 50 == 0 and entry >> 47 == 0
                    ppn = (entry >> 1) & ((1 << 36) - 1)
                    flags = (entry >> 37) & 255
                    matches.append((ppn, flags, shift))
            if len(matches) != 1:
                fail()
            ppn, flags, shift = matches[0]
        else:
            root = self.csr[0x5e0] if custom else satp & ((1 << 44) - 1)
            table = root << 12
            levels = ([(42, 13), (29, 13), (16, 13)] if page_bits == 16 else [(39, 18), (21, 18)]) if custom else [
                (12 + 9 * level, 7 if level == 5 else 9)
                for level in range((4 if mode in (12, 13) else {9: 4, 10: 5, 11: 6}[mode]) - 1, -1, -1)
            ]
            for index, (shift, width) in enumerate(levels):
                pte = self.read(table + ((va >> shift) & ((1 << width) - 1)) * 8, 8)
                flags = pte & 255
                ppn = (pte >> 10) & ((1 << 44) - 1)
                if not flags & 1 or (flags & 4 and not flags & 2):
                    fail()
                if flags & 0xa:
                    if shift == 57 or (custom and index != len(levels) - 1):
                        fail()
                    break
                if index == len(levels) - 1:
                    fail()
                table = ppn << 12
        if not flags & 1 or not flags & 64 or (flags & 4 and not flags & 2):
            fail()
        if ppn & ((1 << (shift - 12)) - 1):
            fail()
        if self.privilege == 0 and not flags & 16:
            fail()
        if self.privilege == 1 and flags & 16:
            if access == 'fetch' or not self.csr[0x300] & (1 << 18):
                fail()
        required = {'load': 2, 'store': 4 | 128, 'fetch': 8}[access]
        if flags & required != required:
            fail()
        return (ppn << 12) | (va & ((1 << shift) - 1))

    def run(self):
        for step in range(100000):
            self.steps = step + 1
            try:
                inst = self.read(self.translate(self.pc, 'fetch'), 4)
                next_pc = self.pc + 4
                op, rd, f3, rs1, rs2 = inst & 127, (inst >> 7) & 31, (inst >> 12) & 7, (inst >> 15) & 31, (inst >> 20) & 31
                a, b = self.regs[rs1], self.regs[rs2]
                imm = signed(inst >> 20, 12)
                if op == 0x13 and f3 == 0:
                    self.regs[rd] = (a + imm) & MASK
                elif op == 0x13 and f3 == 1:
                    self.regs[rd] = (a << ((inst >> 20) & 63)) & MASK
                elif op == 3 and f3 == 3:
                    self.regs[rd] = self.read(self.translate(a + imm, 'load'), 8)
                elif op == 0x23 and f3 == 3:
                    offset = signed(((inst >> 25) << 5) | ((inst >> 7) & 31), 12)
                    address = self.translate(a + offset, 'store') - BASE
                    assert 0 <= address <= len(self.memory) - 8
                    self.memory[address:address + 8] = b.to_bytes(8, 'little')
                elif op == 0x63 and f3 == 0:
                    offset = signed(((inst >> 31) << 12) | (((inst >> 7) & 1) << 11) | (((inst >> 25) & 63) << 5) | (((inst >> 8) & 15) << 1), 13)
                    if a == b:
                        next_pc = self.pc + offset
                elif op == 0x6f:
                    offset = signed(((inst >> 31) << 20) | (((inst >> 12) & 255) << 12) | (((inst >> 20) & 1) << 11) | (((inst >> 21) & 1023) << 1), 21)
                    self.regs[rd], next_pc = next_pc, self.pc + offset
                elif op == 0x67:
                    self.regs[rd], next_pc = next_pc, (a + imm) & ~1
                elif op == 0x73 and f3 in (1, 2):
                    number = inst >> 20
                    if self.privilege != 3 and 0x5c0 <= number <= 0x5ff and not self.csr.get(0x30c, 0) & 1:
                        raise IllegalInstruction(inst)
                    actual = 0x300 if number == 0x100 else number
                    old = self.csr.get(actual, 0)
                    self.csr[actual] = a if f3 == 1 else old | a
                    self.regs[rd] = old
                elif inst == 0x30200073:
                    self.privilege = (self.csr[0x300] >> 11) & 3
                    self.csr[0x300] &= ~(3 << 11)
                    next_pc = self.csr[0x341]
                elif op == 0x0f or (inst & 0xfe007fff) == 0x12000073:
                    pass
                elif op == 0x6b:
                    assert self.regs[10] == 0, f'test reported failure at {self.pc:#x}, mcause={self.csr.get(0x342, 0)}, mtval={self.csr.get(0x343, 0):#x}'
                    assert sum(self.faults.values()) == self.manifest['expected_faults']
                    return {'experiment': self.manifest['experiment'], 'instructions': self.steps,
                            'faults': dict(self.faults), 'translations': dict(self.regions),
                            'ecpt_tables': dict(self.ecpt_tables), 'result': 'PASS (software image check)'}
                else:
                    raise AssertionError(f'unsupported instruction {inst:#010x} at {self.pc:#x}')
                self.regs[0] = 0
                self.pc = next_pc & MASK
            except PageFault as fault:
                self.faults[fault.cause] += 1
                self.csr[0x341], self.csr[0x342], self.csr[0x343] = self.pc, fault.cause, fault.va
                self.csr[0x300] = (self.csr[0x300] & ~(3 << 11)) | (self.privilege << 11)
                self.privilege = 3
                self.pc = self.csr[0x305]
        raise AssertionError('image did not finish within 100000 instructions')


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('images', type=Path, nargs='+')
    args = parser.parse_args()
    for path in args.images:
        print(json.dumps(Machine(path).run(), sort_keys=True))
