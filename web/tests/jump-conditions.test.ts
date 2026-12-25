import { describe, expect, it } from 'vitest';
import { ahmesDisassembleInstruction, ahmesStep, createAhmesCpu } from '@/core/ahmes';
import { cesarDisassembleInstruction, cesarStep, createCesarCpu } from '@/core/cesar';
import { createNeanderCpu, neanderDisassembleInstruction, neanderStep } from '@/core/neander';
import { createRamsesCpu, ramsesDisassembleInstruction, ramsesStep } from '@/core/ramses';
import { explainJump, JUMP_CONDITIONS } from '../src/ui/panels/jump-conditions';

type Flags = Record<string, boolean>;
const NAMES: Record<string, string> = {
  N: 'negative',
  Z: 'zero',
  V: 'overflow',
  C: 'carry',
  B: 'borrow',
};

/** Works out a condition such as "N ≠ V or Z = 1" for some flags. */
function holds(condition: string, flags: Flags): boolean {
  const value = (word: string): boolean => (word in NAMES ? flags[NAMES[word]!]! : word === '1');
  const compare = (text: string): boolean => {
    const [left, operator, right] = text.split(' ') as [string, string, string];
    return (value(left) === value(right)) === (operator === '=');
  };
  if (condition.includes(' or ')) return condition.split(' or ').some(compare);
  return condition.split(' and ').every(compare);
}

const machines = [
  {
    name: 'neander',
    create: createNeanderCpu,
    step: neanderStep,
    disassemble: neanderDisassembleInstruction,
    pc: (r: { programCounter: number }) => r.programCounter,
    jumps: 2,
  },
  {
    name: 'ahmes',
    create: createAhmesCpu,
    step: ahmesStep,
    disassemble: ahmesDisassembleInstruction,
    pc: (r: { programCounter: number }) => r.programCounter,
    jumps: 10,
  },
  {
    name: 'ramses',
    create: createRamsesCpu,
    step: ramsesStep,
    disassemble: ramsesDisassembleInstruction,
    pc: (r: { programCounter: number }) => r.programCounter,
    jumps: 3,
  },
  {
    name: 'cesar',
    create: createCesarCpu,
    step: cesarStep,
    disassemble: cesarDisassembleInstruction,
    pc: (r: { r: ArrayLike<number> }) => r.r[7]!,
    jumps: 14,
  },
];

describe('the condition of each jump', () => {
  // Runs the real CPU with every opcode and every combination of the flags.
  for (const { name, create, step, disassemble, pc, jumps } of machines) {
    it(`${name}: is the one the CPU uses`, () => {
      const seen = new Set<string>();
      for (let opcode = 0; opcode < 256; opcode += 1) {
        const mnemonic = disassemble([opcode, 100, 0, 0, 0, 0]).text.split(' ')[0]!;
        const condition = JUMP_CONDITIONS[mnemonic];
        if (!condition) continue;
        seen.add(mnemonic);
        expect(explainJump(`${mnemonic} 100`)).toBe(`jumps if ${condition}`);
        for (let bits = 0; bits < 32; bits += 1) {
          const cpu = create();
          const flags = cpu.registers.flags as unknown as Flags;
          Object.values(NAMES).forEach((flag, i) => {
            if (flag in flags) flags[flag] = ((bits >> i) & 1) === 1;
          });
          const expected = holds(condition, { ...flags });
          cpu.memory.data[0] = opcode;
          cpu.memory.data[1] = 100;
          (step as (c: unknown) => void)(cpu);
          const jumped = (pc as (r: unknown) => number)(cpu.registers) !== 2;
          expect(jumped, `${mnemonic} with ${JSON.stringify(flags)}`).toBe(expected);
        }
      }
      expect(seen.size, [...seen].join(' ')).toBe(jumps);
    });
  }

  it('SOB depends on its register, and other instructions on nothing', () => {
    expect(explainJump(cesarDisassembleInstruction([0x51, 4]).text)).toBe(
      'subtracts 1 from R1 and jumps if the result is not 0',
    );
    for (const text of ['JMP 10', 'JSR 10', 'BR 4', 'ADD 5', 'HLT']) {
      expect(explainJump(text), text).toBe('');
    }
  });
});
