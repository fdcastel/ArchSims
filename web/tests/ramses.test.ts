import { beforeEach, describe, expect, it } from 'vitest';
import {
  RamsesAddressMode,
  RamsesInstruction,
  RamsesRegister,
  createRamsesCpu,
  ramsesDisassembleInstruction,
  ramsesDisassembleInstructions,
  ramsesReset,
  ramsesStep,
  type RamsesCpu,
} from '@/core/ramses';
import { memoryReadByte, memoryWriteByte } from '@/core/memory';
import { expectRamsesState, type RamsesExpect } from './helpers';
import {
  createRamsesEmulator,
  ramsesEmulatorReset,
  ramsesEmulatorStep,
  type RamsesEmulator,
} from './ramses-emulator';

// The Ramses emulator written for Cesar must behave like our Ramses core, and
// must mirror its state in the host's registers, flags and display.
function expectEmulatorState(cpu: RamsesCpu, expected: RamsesExpect): void {
  // The memory counters are the host's own.
  expectRamsesState(cpu, { ...expected, memoryReads: undefined, memoryWrites: undefined });

  const { registers, host } = cpu as RamsesEmulator;
  const { ra, rb, rx, programCounter, flags } = registers;
  const hostRegisters = [...host.registers.r];
  expect(hostRegisters.slice(0, 4).map((r) => r & 0xff)).toEqual([ra, rb, rx, programCounter]);
  expect(hostRegisters.slice(4, 7)).toEqual([0, 0, 10000]);
  expect(host.registers.flags).toMatchObject({
    negative: flags.negative,
    zero: flags.zero,
    carry: flags.carry,
  });

  const display = (address: number, length: number): string =>
    String.fromCharCode(...host.memory.data.slice(address, address + length));
  const hex = (value: number): string => value.toString(16).toUpperCase().padStart(2, '0');
  expect([0xffe0, 0xffe8, 0xfff0, 0xfff8].map((address) => display(address, 2))).toEqual(
    [ra, rb, rx, programCounter].map(hex),
  );
  const lamp = (on: boolean, letter: string): string => (on ? letter : '\0');
  expect(display(0xfffc, 4)).toBe(
    lamp(flags.halted, 'H') +
      lamp(flags.negative, 'N') +
      lamp(flags.zero, 'Z') +
      lamp(flags.carry, 'C'),
  );
}

describe.each([
  {
    name: 'ramses',
    create: createRamsesCpu,
    step: ramsesStep,
    reset: ramsesReset,
    expectState: expectRamsesState,
  },
  {
    name: 'ramses emulator on Cesar',
    create: createRamsesEmulator,
    step: (cpu: RamsesCpu) => ramsesEmulatorStep(cpu as RamsesEmulator),
    reset: (cpu: RamsesCpu) => ramsesEmulatorReset(cpu as RamsesEmulator),
    expectState: expectEmulatorState,
  },
])('$name', ({ create, step, reset, expectState }) => {
  const expectClean = (cpu: RamsesCpu): void => {
    expectState(cpu, {
      programCounter: 0,
      ra: 0,
      rb: 0,
      rx: 0,
      hidden: 0,
      halted: false,
      negative: false,
      zero: true,
      carry: false,
      memoryReads: 0,
      memoryWrites: 0,
    });
    expect(cpu.registers.instructionRegister).toEqual({ opCode: 0, operandAddress: 0 });
    for (const byte of cpu.memory.data) expect(byte).toBe(0);
  };

  const writeRegister = (cpu: RamsesCpu, register: number, value: number): void => {
    switch (register) {
      case 0:
        cpu.registers.ra = value;
        break;
      case 1:
        cpu.registers.rb = value;
        break;
      case 2:
        cpu.registers.rx = value;
        break;
      default:
        cpu.registers.programCounter = value;
        break;
    }
  };

  const stepJump = (cpu: RamsesCpu, instruction: number, jumpExpected: boolean): void => {
    cpu.memory.data[0] = instruction;
    cpu.memory.data[1] = 123;
    step(cpu);
    expectState(cpu, {
      programCounter: jumpExpected ? 123 : 2,
      memoryReads: 2,
    });
  };

  let cpu: RamsesCpu;

  beforeEach(() => {
    cpu = create();
  });

  it('new CPU starts in clean state', () => {
    expectClean(cpu);
  });

  it('Program Counter wraps at end of memory', () => {
    cpu.registers.programCounter = cpu.memory.data.length - 1;
    step(cpu);
    expectState(cpu, { programCounter: 0, memoryReads: 1 });
  });

  it('Reset reverts to clean state', () => {
    cpu.registers.ra = 1;
    cpu.registers.rb = 2;
    cpu.registers.rx = 3;
    cpu.registers.programCounter = 1;
    memoryReadByte(cpu.memory, 1);
    memoryWriteByte(cpu.memory, 1, RamsesInstruction.Hlt);
    step(cpu);
    expectState(cpu, {
      ra: 1,
      rb: 2,
      rx: 3,
      programCounter: 2,
      memoryReads: 2,
      memoryWrites: 1,
    });
    reset(cpu);
    expectClean(cpu);
  });

  it('Flags Zero and Negative are set when a register changes', () => {
    for (let r = 0; r <= 2; r++) {
      cpu.memory.data[0] = RamsesInstruction.Not | (r << 2);
      cpu.memory.data[1] = RamsesInstruction.Not | (r << 2);
      for (let i = 0; i <= 0xff; i++) {
        writeRegister(cpu, r, i);
        cpu.registers.programCounter = 0;
        step(cpu);
        const noti = ~i & 0xff;
        expectState(cpu, {
          negative: noti > 127,
          zero: noti === 0,
        });
        step(cpu);
        expectState(cpu, {
          negative: i > 127,
          zero: i === 0,
        });
      }
    }
  });

  it('AddressModes works as expected', () => {
    cpu.memory.data[0] = RamsesInstruction.Ldr | RamsesRegister.Ra | RamsesAddressMode.Direct;
    cpu.memory.data[1] = 123;
    cpu.memory.data[123] = 234;
    step(cpu);
    expectState(cpu, { ra: 234, programCounter: 2, memoryReads: 3 });

    reset(cpu);
    cpu.memory.data[0] = RamsesInstruction.Ldr | RamsesRegister.Rb | RamsesAddressMode.Indirect;
    cpu.memory.data[1] = 123;
    cpu.memory.data[123] = 234;
    cpu.memory.data[234] = 245;
    step(cpu);
    expectState(cpu, { rb: 245, programCounter: 2, memoryReads: 4 });

    reset(cpu);
    cpu.memory.data[0] = RamsesInstruction.Ldr | RamsesRegister.Rx | RamsesAddressMode.Immediate;
    cpu.memory.data[1] = 123;
    step(cpu);
    expectState(cpu, { rx: 123, programCounter: 2, memoryReads: 2 });

    reset(cpu);
    cpu.registers.rx = 23;
    cpu.memory.data[0] = RamsesInstruction.Ldr | RamsesRegister.Ra | RamsesAddressMode.Indexed;
    cpu.memory.data[1] = 123;
    cpu.memory.data[146] = 234;
    step(cpu);
    expectState(cpu, { ra: 234, rx: 23, programCounter: 2, memoryReads: 3 });
  });

  it('NOP does nothing', () => {
    cpu.memory.data[0] = RamsesInstruction.Nop;
    step(cpu);
    expectState(cpu, { programCounter: 1, memoryReads: 1 });
  });

  it('LDR loads value from memory into any register', () => {
    for (let r = 0; r <= 2; r++) {
      reset(cpu);
      cpu.memory.data[0] = RamsesInstruction.Ldr | (r << 2) | RamsesAddressMode.Immediate;
      cpu.memory.data[1] = 123;
      step(cpu);
      const rCheck = (rr: number): number => (rr === r ? 123 : 0);
      expectState(cpu, {
        ra: rCheck(0),
        rb: rCheck(1),
        rx: rCheck(2),
        programCounter: 2,
        memoryReads: 2,
      });
    }
  });

  it('STR stores value from any register into memory', () => {
    for (let r = 0; r <= 2; r++) {
      reset(cpu);
      writeRegister(cpu, r, 234);
      cpu.memory.data[0] = RamsesInstruction.Str | (r << 2) | RamsesAddressMode.Direct;
      cpu.memory.data[1] = 123;
      cpu.memory.data[122] = 10;
      cpu.memory.data[123] = 20;
      cpu.memory.data[124] = 30;
      step(cpu);
      expectState(cpu, {
        programCounter: 2,
        memoryReads: 2,
        memoryWrites: 1,
        memoryAt: [
          [122, 10],
          [123, 234],
          [124, 30],
        ],
      });
    }
  });

  it('ADD works as expected', () => {
    cpu.registers.ra = 12;
    cpu.memory.data[0] = RamsesInstruction.Add | RamsesAddressMode.Immediate;
    cpu.memory.data[1] = 23;
    step(cpu);
    expectState(cpu, {
      ra: 12 + 23,
      programCounter: 2,
      memoryReads: 2,
      negative: false,
      zero: false,
      carry: false,
    });

    reset(cpu);
    cpu.registers.ra = (256 - 12) & 0xff;
    cpu.memory.data[0] = RamsesInstruction.Add | RamsesAddressMode.Immediate;
    cpu.memory.data[1] = (256 - 23) & 0xff;
    step(cpu);
    expectState(cpu, {
      ra: (256 - 12 - 23) & 0xff,
      programCounter: 2,
      memoryReads: 2,
      negative: true,
      zero: false,
      carry: true,
    });
  });

  it('OR works as expected', () => {
    cpu.registers.ra = 234;
    cpu.memory.data[0] = RamsesInstruction.Or;
    cpu.memory.data[1] = 123;
    cpu.memory.data[123] = 12;
    step(cpu);
    expectState(cpu, {
      ra: 234 | 12,
      programCounter: 2,
      memoryReads: 3,
    });
  });

  it('AND works as expected', () => {
    cpu.registers.ra = 234;
    cpu.memory.data[0] = RamsesInstruction.And;
    cpu.memory.data[1] = 123;
    cpu.memory.data[123] = 12;
    step(cpu);
    expectState(cpu, {
      ra: 234 & 12,
      programCounter: 2,
      memoryReads: 3,
    });
  });

  it('NOT works as expected', () => {
    cpu.registers.ra = 85; // 01010101
    cpu.memory.data[0] = RamsesInstruction.Not;
    step(cpu);
    expectState(cpu, {
      ra: 170, // 10101010
      programCounter: 1,
      memoryReads: 1,
    });
  });

  it('SUB sets Carry when there is no borrow', () => {
    cpu.registers.ra = 23;
    cpu.memory.data[0] = RamsesInstruction.Sub | RamsesAddressMode.Immediate;
    cpu.memory.data[1] = 12;
    step(cpu);
    expectState(cpu, {
      ra: 23 - 12,
      programCounter: 2,
      memoryReads: 2,
      negative: false,
      zero: false,
      carry: true,
    });

    reset(cpu);
    cpu.registers.ra = 12;
    cpu.memory.data[0] = RamsesInstruction.Sub | RamsesAddressMode.Immediate;
    cpu.memory.data[1] = 23;
    step(cpu);
    expectState(cpu, {
      ra: (256 + 12 - 23) & 0xff,
      programCounter: 2,
      memoryReads: 2,
      negative: true,
      zero: false,
      carry: false,
    });

    reset(cpu);
    cpu.registers.ra = 23;
    cpu.memory.data[0] = RamsesInstruction.Sub | RamsesAddressMode.Immediate;
    cpu.memory.data[1] = 23;
    step(cpu);
    expectState(cpu, {
      ra: 0,
      programCounter: 2,
      memoryReads: 2,
      negative: false,
      zero: true,
      carry: true,
    });
  });

  it('JMP changes Program Counter', () => {
    stepJump(cpu, RamsesInstruction.Jmp, true);
  });

  it('JN jumps only if Negative flag is set', () => {
    cpu.registers.flags.negative = false;
    stepJump(cpu, RamsesInstruction.Jn, false);
    reset(cpu);
    cpu.registers.flags.negative = true;
    stepJump(cpu, RamsesInstruction.Jn, true);
  });

  it('JZ jumps only if Zero flag is set', () => {
    cpu.registers.flags.zero = false;
    stepJump(cpu, RamsesInstruction.Jz, false);
    reset(cpu);
    cpu.registers.flags.zero = true;
    stepJump(cpu, RamsesInstruction.Jz, true);
  });

  it('JC jumps only if Carry flag is set', () => {
    cpu.registers.flags.carry = false;
    stepJump(cpu, RamsesInstruction.Jc, false);
    reset(cpu);
    cpu.registers.flags.carry = true;
    stepJump(cpu, RamsesInstruction.Jc, true);
  });

  it('JSR jumps and saves Program Counter', () => {
    cpu.memory.data[0] = RamsesInstruction.Jsr;
    cpu.memory.data[1] = 123;
    cpu.memory.data[122] = 10;
    cpu.memory.data[123] = 20;
    cpu.memory.data[124] = 30;
    step(cpu);
    expectState(cpu, {
      programCounter: 124,
      memoryReads: 2,
      memoryWrites: 1,
      memoryAt: [
        [122, 10],
        [123, 2],
        [124, 30],
      ],
    });
  });

  it('NEG works as expected', () => {
    cpu.registers.ra = 23;
    cpu.memory.data[0] = RamsesInstruction.Neg;
    step(cpu);
    expectState(cpu, {
      ra: (256 - 23) & 0xff,
      programCounter: 1,
      memoryReads: 1,
      negative: true,
      zero: false,
      carry: false,
    });

    reset(cpu);
    cpu.registers.ra = 234;
    cpu.memory.data[0] = RamsesInstruction.Neg;
    step(cpu);
    expectState(cpu, {
      ra: (256 - 234) & 0xff,
      programCounter: 1,
      memoryReads: 1,
      negative: false,
      zero: false,
      carry: false,
    });

    reset(cpu);
    cpu.registers.ra = 128;
    cpu.memory.data[0] = RamsesInstruction.Neg;
    step(cpu);
    expectState(cpu, {
      ra: (256 - 128) & 0xff,
      programCounter: 1,
      memoryReads: 1,
      negative: true,
      zero: false,
      carry: false,
    });

    reset(cpu);
    cpu.registers.ra = 0;
    cpu.memory.data[0] = RamsesInstruction.Neg;
    step(cpu);
    expectState(cpu, {
      ra: (256 - 0) & 0xff,
      programCounter: 1,
      memoryReads: 1,
      negative: false,
      zero: true,
      carry: true,
    });
  });

  it('SHR works as expected', () => {
    cpu.registers.ra = 85; // 01010101
    cpu.memory.data[0] = RamsesInstruction.Shr;
    step(cpu);
    expectState(cpu, {
      ra: 42,
      programCounter: 1,
      memoryReads: 1,
      negative: false,
      zero: false,
      carry: true,
    });

    cpu.memory.data[1] = RamsesInstruction.Shr;
    step(cpu);
    expectState(cpu, {
      ra: 21,
      programCounter: 2,
      memoryReads: 2,
      negative: false,
      zero: false,
      carry: false,
    });

    cpu.memory.data[2] = RamsesInstruction.Shr;
    step(cpu);
    expectState(cpu, {
      ra: 10,
      programCounter: 3,
      memoryReads: 3,
      negative: false,
      zero: false,
      carry: true,
    });
  });

  it('register code 3 is a hidden register, not the Program Counter', () => {
    const { Ldr, Shr, Str } = RamsesInstruction;
    const { Hidden } = RamsesRegister;
    cpu.memory.data.set([Ldr | Hidden | RamsesAddressMode.Immediate, 0x91, Shr | Hidden]);
    cpu.memory.data.set([Str | Hidden | RamsesAddressMode.Direct, 100], 3);
    step(cpu);
    expectState(cpu, { hidden: 0x91, programCounter: 2, negative: true, zero: false });
    step(cpu);
    expectState(cpu, { hidden: 0x48, programCounter: 3, negative: false, carry: true });
    step(cpu);
    expectState(cpu, { programCounter: 5, memoryAt: [[100, 0x48]], ra: 0, rb: 0, rx: 0 });
    reset(cpu);
    expectClean(cpu);
  });

  it('addresses wrap at the end of memory', () => {
    cpu.registers.programCounter = 255;
    cpu.registers.rx = 192;
    cpu.memory.data.set([65, 77]);
    cpu.memory.data[255] = RamsesInstruction.Ldr | RamsesAddressMode.Indexed;
    step(cpu);
    expectState(cpu, { ra: 77, programCounter: 1, memoryReads: 3 });

    cpu.memory.data.set([RamsesInstruction.Jsr, 255], 1);
    step(cpu);
    expectState(cpu, { programCounter: 0, memoryAt: [[255, 3]] });
  });

  it('HLT sets Halted flag', () => {
    cpu.memory.data[1] = RamsesInstruction.Hlt;
    step(cpu);
    expectState(cpu, { halted: false });
    step(cpu);
    expectState(cpu, { halted: true });
    step(cpu);
    expectState(cpu, { halted: false });
  });
});

describe('ramses disassembler', () => {
  it('DisassembleInstruction works as expected', () => {
    expect(ramsesDisassembleInstruction([RamsesInstruction.Nop])).toEqual({
      text: 'NOP',
      size: 1,
    });
    expect(ramsesDisassembleInstruction([RamsesInstruction.Nop + 5])).toEqual({
      text: 'NOP',
      size: 1,
    });
    expect(ramsesDisassembleInstruction([RamsesInstruction.Hlt])).toEqual({
      text: 'HLT',
      size: 1,
    });

    expect(
      ramsesDisassembleInstruction([
        RamsesInstruction.Str | RamsesRegister.Ra | RamsesAddressMode.Direct,
        12,
      ]),
    ).toEqual({ text: 'STR A 12', size: 2 });
    expect(
      ramsesDisassembleInstruction([
        RamsesInstruction.Str | RamsesRegister.Rb | RamsesAddressMode.Indirect,
        23,
      ]),
    ).toEqual({ text: 'STR B 23,I', size: 2 });
    expect(
      ramsesDisassembleInstruction([
        RamsesInstruction.Str | RamsesRegister.Rx | RamsesAddressMode.Immediate,
        34,
      ]),
    ).toEqual({ text: 'STR X #34', size: 2 });
    expect(
      ramsesDisassembleInstruction([
        RamsesInstruction.Str | RamsesRegister.Ra | RamsesAddressMode.Indexed,
        45,
      ]),
    ).toEqual({ text: 'STR A 45,X', size: 2 });

    expect(ramsesDisassembleInstruction([RamsesInstruction.Not | RamsesRegister.Ra])).toEqual({
      text: 'NOT A',
      size: 1,
    });
    expect(ramsesDisassembleInstruction([RamsesInstruction.Not | RamsesRegister.Rb])).toEqual({
      text: 'NOT B',
      size: 1,
    });
    expect(ramsesDisassembleInstruction([RamsesInstruction.Not | RamsesRegister.Rx])).toEqual({
      text: 'NOT X',
      size: 1,
    });
    expect(ramsesDisassembleInstruction([RamsesInstruction.Not | RamsesRegister.Hidden])).toEqual({
      text: 'NOT ?',
      size: 1,
    });
    expect(
      ramsesDisassembleInstruction([RamsesInstruction.Ldr | RamsesRegister.Hidden, 78]),
    ).toEqual({ text: 'LDR ? 78', size: 2 });

    expect(
      ramsesDisassembleInstruction([RamsesInstruction.Jmp | RamsesAddressMode.Direct, 12]),
    ).toEqual({ text: 'JMP 12', size: 2 });
    expect(
      ramsesDisassembleInstruction([RamsesInstruction.Jmp | RamsesAddressMode.Indirect, 23]),
    ).toEqual({ text: 'JMP 23,I', size: 2 });
    expect(
      ramsesDisassembleInstruction([RamsesInstruction.Jmp | RamsesAddressMode.Immediate, 34]),
    ).toEqual({ text: 'JMP #34', size: 2 });
    expect(
      ramsesDisassembleInstruction([RamsesInstruction.Jmp | RamsesAddressMode.Indexed, 45]),
    ).toEqual({ text: 'JMP 45,X', size: 2 });

    expect(
      ramsesDisassembleInstruction([
        RamsesInstruction.Ldr | RamsesRegister.Rx | RamsesAddressMode.Immediate,
        0,
      ]),
    ).toEqual({ text: 'LDR X #0', size: 2 });
    expect(
      ramsesDisassembleInstruction([
        RamsesInstruction.Ldr | RamsesRegister.Rx | RamsesAddressMode.Immediate,
        127,
      ]),
    ).toEqual({ text: 'LDR X #127', size: 2 });
    expect(
      ramsesDisassembleInstruction([
        RamsesInstruction.Ldr | RamsesRegister.Rx | RamsesAddressMode.Immediate,
        128,
      ]),
    ).toEqual({ text: 'LDR X #128', size: 2 });
    expect(
      ramsesDisassembleInstruction([
        RamsesInstruction.Ldr | RamsesRegister.Rx | RamsesAddressMode.Immediate,
        255,
      ]),
    ).toEqual({ text: 'LDR X #255', size: 2 });
  });

  it('DisassembleInstructions works as expected', () => {
    const content = [
      RamsesInstruction.Str | RamsesRegister.Ra | RamsesAddressMode.Direct,
      12,
      RamsesInstruction.Not | RamsesRegister.Rb,
      RamsesInstruction.Nop,
      RamsesInstruction.Jmp | RamsesAddressMode.Indirect,
      23,
      RamsesInstruction.Ldr | RamsesRegister.Rx | RamsesAddressMode.Immediate,
      255,
      RamsesInstruction.Hlt,
    ];

    expect(ramsesDisassembleInstructions(content)).toEqual([
      { text: 'STR A 12', size: 2 },
      { text: 'NOT B', size: 1 },
      { text: 'NOP', size: 1 },
      { text: 'JMP 23,I', size: 2 },
      { text: 'LDR X #255', size: 2 },
      { text: 'HLT', size: 1 },
    ]);
  });
});
