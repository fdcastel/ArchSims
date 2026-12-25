import { describe, expect, it } from 'vitest';
import {
  CesarAddressMode as Mode,
  cesarFetch,
  CesarInstruction,
  createCesarCpu,
  encodeCesarInstructionTwoOperand,
} from '@/core/cesar';
import { operandOrigins } from '../src/ui/panels/operand-origins';

const START = 0x100;

/** Checks on the real CPU that the address of an operand comes from the byte we point to. */
function check(
  data: Uint8Array,
  before: number,
  register: number,
  mode: number,
  modeByte: number,
  origin: number,
  address: number,
): void {
  const word = (at: number) => (data[at & 0xffff]! << 8) | data[(at + 1) & 0xffff]!;
  if (mode === Mode.Indexed) {
    expect((before + word(origin)) & 0xffff).toBe(address);
  } else if (mode === Mode.IndexedIndirect) {
    expect(word(before + word(origin))).toBe(address);
  } else if (mode === Mode.RegPostIncIndirect && register === 7) {
    expect(word(origin)).toBe(address);
  } else {
    expect(origin).toBe(modeByte);
  }
}

describe('where the operands of a Cesar instruction come from', () => {
  it('matches the CPU, for every pair of modes, with a register and with R7', () => {
    const modes = Object.values(Mode).filter((mode) => mode !== Mode.Register);
    let checks = 0;
    for (const sourceMode of modes) {
      for (const targetMode of modes) {
        for (const [s, t] of [
          [1, 2],
          [7, 2],
          [1, 7],
          [7, 7],
        ] as const) {
          // Going back in R7 decodes the instruction again, which no program does.
          const back: number[] = [Mode.RegPreDec, Mode.RegPreDecIndirect];
          if (s === 7 && back.includes(sourceMode)) continue;
          if (t === 7 && back.includes(targetMode)) continue;
          // With an indexed R7 the base depends on how much of the instruction was read.
          const indexed: number[] = [Mode.Indexed, Mode.IndexedIndirect];
          if (s === 7 && indexed.includes(sourceMode)) continue;
          if (t === 7 && indexed.includes(targetMode)) continue;

          const cpu = createCesarCpu();
          const { data } = cpu.memory;
          for (let i = 0; i < data.length; i += 1) data[i] = (i * 167 + 13) & 0xff;
          const code = encodeCesarInstructionTwoOperand(
            CesarInstruction.Mov,
            sourceMode,
            s,
            targetMode,
            t,
          );
          data.set([code >> 8, code & 0xff], START);
          const { r, instructionRegister: ir } = cpu.registers;
          r.set([0, 0x2000, 0x3000, 0, 0, 0, 0, START]);
          const before = r.slice();
          cesarFetch(cpu);

          const origins = operandOrigins(START, code >> 8, code & 0xff);
          const { sourceOperand, targetOperand } = ir;
          if (sourceOperand.kind !== 'addr' || targetOperand.kind !== 'addr') throw new Error();
          check(data, before[s]!, s, sourceMode, START, origins.source, sourceOperand.address);
          check(data, before[t]!, t, targetMode, START + 1, origins.target, targetOperand.address);
          checks += 1;
        }
      }
    }
    expect(checks).toBe(7 * 7 + 3 * 7 + 7 * 3 + 3 * 3);
  });

  it('an instruction with one operand has its word after the second byte', () => {
    expect(operandOrigins(10, CesarInstruction.Clr, Mode.Indexed | 1).target).toBe(12);
    expect(operandOrigins(10, CesarInstruction.Clr, Mode.RegisterIndirect | 1).target).toBe(11);
  });
});
