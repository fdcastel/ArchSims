import { describe, expect, it } from 'vitest';
import { assembleProgram } from '@/assemblers/cesar';
import { cesarStep, createCesarCpu } from '@/core/cesar';
import { sobLoopRegisters } from '../src/ui/panels/sob-loops';

/** Runs a program, and tells for each step which registers count a loop there, and their value. */
function trace(source: string): Record<number, number>[] {
  const cpu = createCesarCpu();
  cpu.memory.data.set(assembleProgram(source).bytes);
  const steps = [];
  for (let i = 0; i < 200 && !cpu.registers.flags.halted; i += 1) {
    const { r } = cpu.registers;
    const registers = sobLoopRegisters(cpu.memory.data, r[7]!);
    steps.push(Object.fromEntries([...registers].map((n) => [n, r[n]!])));
    cesarStep(cpu);
  }
  expect(cpu.registers.flags.halted).toBe(true);
  return steps;
}

describe('the registers that count SOB loops', () => {
  it('has the passes left, with the current one', () => {
    const steps = trace(`
        MOV #3, R1
      :Again
        INC R2
        SOB R1, :Again
        HLT`);
    expect(steps).toEqual([{}, { 1: 3 }, { 1: 3 }, { 1: 2 }, { 1: 2 }, { 1: 1 }, { 1: 1 }, {}]);
  });

  it('finds both loops when one is inside the other', () => {
    const steps = trace(`
        MOV #2, R1
      :Outer
        MOV #2, R2
      :Inner
        ADD #7, R3
        SOB R2, :Inner
        SOB R1, :Outer
        HLT`);
    const outer = (n: number) => [
      { 1: n }, // R2 does not count yet
      ...[2, 2, 1, 1].map((inner) => ({ 1: n, 2: inner })),
      { 1: n },
    ];
    expect(steps).toEqual([{}, ...outer(2), ...outer(1), {}]);
  });

  it('a SOB that jumps ahead is not a loop', () => {
    expect(trace('INC R1\nSOB R1, :End\nNOP\n:End HLT')).toEqual([{}, {}, {}, {}]);
    const memory = new Uint8Array(65536);
    memory.set([0x51, 0xf6]);
    expect(sobLoopRegisters(memory, 0).size).toBe(0);
  });

  it('works for the longest loop, and at the end of memory', () => {
    const memory = new Uint8Array(65536);
    memory.set([0x53, 127], 125); // jumps to 0
    expect([...sobLoopRegisters(memory, 0)]).toEqual([3]);
    memory.set([0x54, 2], 65534); // jumps to itself
    expect([...sobLoopRegisters(memory, 65534)]).toEqual([4]);
    expect(sobLoopRegisters(memory, 65535).size).toBe(0);
  });
});
