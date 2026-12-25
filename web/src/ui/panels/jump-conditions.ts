/** When each conditional jump of the four machines jumps, in terms of the flags. */
export const JUMP_CONDITIONS: Readonly<Record<string, string>> = {
  JN: 'N = 1',
  JP: 'N = 0',
  JZ: 'Z = 1',
  JNZ: 'Z = 0',
  JV: 'V = 1',
  JNV: 'V = 0',
  JC: 'C = 1',
  JNC: 'C = 0',
  JB: 'B = 1',
  JNB: 'B = 0',
  BNE: 'Z = 0',
  BEQ: 'Z = 1',
  BPL: 'N = 0',
  BMI: 'N = 1',
  BVC: 'V = 0',
  BVS: 'V = 1',
  BCC: 'C = 0',
  BCS: 'C = 1',
  BGE: 'N = V',
  BLT: 'N ≠ V',
  BGT: 'N = V and Z = 0',
  BLE: 'N ≠ V or Z = 1',
  BHI: 'C = 0 and Z = 0',
  BLS: 'C = 1 or Z = 1',
};

/** Explains the condition of an instruction, given its disassembly. Empty if it has none. */
export function explainJump(text: string): string {
  const [mnemonic = '', register = ''] = text.split(' ');
  if (mnemonic === 'SOB') {
    return `subtracts 1 from ${register.replace(',', '')} and jumps if the result is not 0`;
  }
  const condition = JUMP_CONDITIONS[mnemonic];
  return condition ? `jumps if ${condition}` : '';
}
