import { describe, expect, it } from 'vitest';
import { ahmesRegistersReset, ahmesStep, createAhmesCpu } from '@/core/ahmes';
import {
  CesarDisplayMemoryAddress,
  CesarKeyboardMemoryAddress,
  cesarRegistersReset,
  cesarStep,
  createCesarCpu,
} from '@/core/cesar';
import { createNeanderCpu, neanderRegistersReset, neanderStep } from '@/core/neander';
import { createRamsesCpu, ramsesRegistersReset, ramsesStep } from '@/core/ramses';
import { SAMPLES_BY_MACHINE, type Sample, type SampleMachine } from '@/samples';

const createCpu = {
  neander: createNeanderCpu,
  ahmes: createAhmesCpu,
  ramses: createRamsesCpu,
  cesar: createCesarCpu,
};
const step = { neander: neanderStep, ahmes: ahmesStep, ramses: ramsesStep, cesar: cesarStep };
const resetRegisters = {
  neander: neanderRegistersReset,
  ahmes: ahmesRegistersReset,
  ramses: ramsesRegistersReset,
  cesar: cesarRegistersReset,
};

function load<M extends SampleMachine>({ machine, bytes }: Sample & { machine: M }) {
  const cpu = createCpu[machine]();
  cpu.memory.data.set(bytes);
  return {
    memory: cpu.memory.data,
    registers: cpu.registers,
    /** Runs to HLT. `keys` go in one by one, each when the program has taken the last one. */
    run(keys = ''): void {
      const waiting = [...keys];
      for (let steps = 0; !cpu.registers.flags.halted; steps++) {
        if (steps > 5000) throw new Error('does not stop');
        if (waiting.length && !cpu.memory.data[CesarKeyboardMemoryAddress]) {
          cpu.memory.data[CesarKeyboardMemoryAddress] = 0x80;
          cpu.memory.data[CesarKeyboardMemoryAddress + 1] = waiting.shift()!.charCodeAt(0);
        }
        (step[machine] as (c: typeof cpu) => void)(cpu);
      }
    },
    reset: () => (resetRegisters[machine] as (r: typeof cpu.registers) => void)(cpu.registers),
  };
}

const samples = Object.values(SAMPLES_BY_MACHINE).flat();
const sample = (id: string) => samples.find((s) => s.id === id)!;
const text = (memory: Uint8Array) =>
  String.fromCharCode(...memory.subarray(CesarDisplayMemoryAddress)).replace(/\0+$/, '');

// Where each program leaves its result.
const results: Record<string, [address: number, bytes: number[]]> = {
  'neander-sum': [0x84, [30]],
  'neander-multiply': [0x82, [42]],
  'neander-list': [0x80, [14]],
  'ahmes-subshift': [0x82, [50, 12]], // SHR gives 25 and C = 0, ROR gives 12
  'ahmes-add16': [0x84, [0x04, 0x4c]], // 1100
  'ahmes-multiply': [0x82, [143]],
  'ramses-list': [128, [14]],
  'ramses-subroutine': [128, [42]],
  'cesar-list': [138, [0x3a, 0x98]], // 15000
};

describe('samples', () => {
  for (const [id, [address, bytes]] of Object.entries(results)) {
    it(`${id} gives its result, and again after a RESET`, () => {
      const { memory, run, reset } = load(sample(id));
      const result = memory.subarray(address, address + bytes.length);
      for (let i = 0; i < 2; i++) {
        run();
        expect([...result]).toEqual(bytes);
        reset(); // the memory stays as the program left it
      }
    });
  }

  it('ramses-bitshift leaves 0 in the three registers', () => {
    const { registers, run } = load(sample('ramses-bitshift'));
    run();
    expect(registers).toMatchObject({ ra: 0, rb: 0, rx: 0 });
  });

  it('cesar-bitshift reaches the HLT at 32774', () => {
    const { registers, run } = load(sample('cesar-bitshift'));
    run();
    expect(registers).toMatchObject({ r: { 7: 32775 } });
  });

  it('cesar-hello writes on the display', () => {
    const { memory, run } = load(sample('cesar-hello'));
    run();
    expect(text(memory)).toBe('HELLO, CESAR!');
  });

  it('cesar-factorial leaves 5! in R1, and the stack empty', () => {
    const { registers, run } = load(sample('cesar-factorial'));
    run();
    expect(registers).toMatchObject({ r: { 0: 5, 1: 120, 6: 1024 } });
  });

  it('cesar-keyboard shows the keys, up to a full stop or the end of the display', () => {
    const typed = load(sample('cesar-keyboard'));
    typed.run('Weber.');
    expect(text(typed.memory)).toBe('Weber');

    const full = load(sample('cesar-keyboard'));
    const long = 'abcdefghijklmnopqrstuvwxyz0123456789';
    full.run(long);
    expect(text(full.memory)).toBe(long);
    expect(full.memory.slice(0, 40)).toEqual(sample('cesar-keyboard').bytes.slice(0, 40));
  });

  it('every sample has its own id and says what it does', () => {
    expect(new Set(samples.map((s) => s.id)).size).toBe(samples.length);
    for (const s of samples) expect(s.description, s.id).toMatch(/\.$/);
  });

  // An unmarked list would be shown as instructions, and a marked instruction as data.
  it('marks the data and only the data', () => {
    const data = (id: string) => sample(id).data;
    expect(data('ramses-bitshift')).toEqual([]);
    expect(data('ramses-list')).toEqual([128, 129, 130, 131, 132, 133]);
    expect(data('ramses-subroutine')).toEqual([19, 128, 129]);
    expect(data('cesar-list')).toEqual(Array.from({ length: 12 }, (_, i) => 128 + i));
    expect(data('neander-list')).toEqual([
      ...[0x80, 0x81, 0x82, 0x83, 0x84, 0x85, 0x86],
      ...[0x90, 0x91, 0x92, 0x93, 0x94],
    ]);
  });
});
