import { describe, expect, it } from 'vitest';
import { ahmesStep, createAhmesCpu } from '@/core/ahmes';
import { cesarStep, createCesarCpu } from '@/core/cesar';
import type { Memory } from '@/core/memory';
import { createNeanderCpu, neanderStep } from '@/core/neander';
import { createRamsesCpu, ramsesStep } from '@/core/ramses';
import { createHistory } from '@/ui/panels/history';

interface Cpu {
  registers: { flags: { halted: boolean } };
  memory: Memory;
}

const machines = {
  neander: () => machine(createNeanderCpu(), neanderStep),
  ahmes: () => machine(createAhmesCpu(), ahmesStep),
  ramses: () => machine(createRamsesCpu(), ramsesStep),
  cesar: () => machine(createCesarCpu(), cesarStep),
};

function machine<C extends Cpu>(cpu: C, step: (cpu: C) => void) {
  return {
    cpu: cpu as Cpu,
    step: () => {
      cpu.memory.lastRead = null;
      cpu.memory.lastWrite = null;
      step(cpu);
    },
  };
}

// The same programs in every run.
function randomBytes(seed: number, length: number): Uint8Array {
  let state = seed;
  return Uint8Array.from({ length }, () => {
    state = (Math.imul(state, 1103515245) + 12345) & 0x7fffffff;
    return state >> 16;
  });
}

const stateOf = ({ registers, memory }: Cpu) => structuredClone({ registers, memory });

describe('history', () => {
  for (const [name, create] of Object.entries(machines)) {
    // Random bytes reach every instruction and mode, also those no program would use.
    it(`${name}: goes back through random programs, to the first byte`, () => {
      const large = name === 'cesar';
      let steps = 0;
      for (let seed = 1; seed <= (large ? 100 : 300); seed++) {
        const { cpu, step } = create();
        cpu.memory.data.set(randomBytes(seed, cpu.memory.data.length));
        const history = createHistory<number>(cpu, 1000);
        const start = stateOf(cpu);
        // Twice: the second time it undoes what was done again after an undo.
        for (let round = 0; round < 2; round++) {
          const registers: object[] = [];
          for (let i = 0; i < 100 && !cpu.registers.flags.halted; i++) {
            registers.push(structuredClone(cpu.registers));
            history.record(i, step);
          }
          steps += registers.length;
          while (history.size > 0) {
            const i = history.undo();
            expect(cpu.registers).toEqual(registers[i]);
          }
          expect(Buffer.compare(cpu.memory.data, start.memory.data)).toBe(0);
          expect({ ...cpu.memory, data: null }).toEqual({ ...start.memory, data: null });
        }
      }
      expect(steps).toBeGreaterThan(3000);
    });
  }

  it('forgets the oldest changes after the limit, and all on clear', () => {
    const { cpu, step } = machines.neander();
    const history = createHistory<number>(cpu, 5);
    for (let i = 0; i < 12; i++) history.record(i, step); // NOP
    expect(history.size).toBe(5);
    expect([1, 2, 3].map(() => history.undo())).toEqual([11, 10, 9]);
    history.record(100, step);
    expect([1, 2, 3].map(() => history.undo())).toEqual([100, 8, 7]);
    expect(history.size).toBe(0);
    expect(cpu.registers).toMatchObject({ programCounter: 7 });

    history.record(1, step);
    history.clear();
    expect(history.size).toBe(0);
  });
});
