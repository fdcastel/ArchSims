import { cesarDisassembleInstruction, CesarInstruction } from '../../core/cesar';

const LONGEST_INSTRUCTION = 6;
const LONGEST_JUMP = 127;

/**
 * The registers that count the `SOB` loops around the next instruction. Such a
 * loop goes from the target of a `SOB` up to the `SOB` itself, so it is found
 * from the program alone, also before its first pass ends.
 */
export function sobLoopRegisters(bytes: Uint8Array, pc: number): Set<number> {
  const registers = new Set<number>();
  for (let address = pc; address < pc + LONGEST_JUMP;) {
    const code = bytes.subarray(address, address + LONGEST_INSTRUCTION);
    const { size } = cesarDisassembleInstruction(code);
    if (size === 0) break; // end of memory
    const [first, second] = code as unknown as [number, number];
    if ((first & 0xf0) === CesarInstruction.Sob) {
      const target = address + 2 - ((second << 24) >> 24);
      if (target <= pc) registers.add(first & 7);
    }
    address += size;
  }
  return registers;
}
