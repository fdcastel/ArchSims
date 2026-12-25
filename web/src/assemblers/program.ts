import type { AssembledProgram } from './ramses';

/** In bytes: a Cesar instruction with two operands that are not in registers. */
export const LONGEST_INSTRUCTION = 6;

/** Assembles a program, and lists the addresses that hold data, not instructions. */
export function programFromSource(
  sourceText: string,
  assemble: (source: string) => AssembledProgram,
  disassemble: (bytes: ArrayLike<number>) => { size: number },
) {
  const { bytes, addrToLine, labels, instrAddrs } = assemble(sourceText);
  const code = new Set<number>();
  for (const start of instrAddrs) {
    const { size } = disassemble(bytes.subarray(start, start + LONGEST_INSTRUCTION));
    for (let i = 0; i < size; i += 1) code.add(start + i);
  }
  const data = [...addrToLine.keys()].filter((address) => !code.has(address));
  return { sourceText, bytes, addrToLine, labels, data };
}
