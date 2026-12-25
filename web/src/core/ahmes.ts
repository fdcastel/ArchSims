import { createMemory, memoryReadByte, memoryReset, memoryWriteByte, type Memory } from './memory';

export const AhmesInstruction = {
  Nop: 0x00,
  Sta: 0x10,
  Lda: 0x20,
  Add: 0x30,
  Or: 0x40,
  And: 0x50,
  Not: 0x60,
  Sub: 0x70,
  Jmp: 0x80,
  Jn: 0x90,
  Jp: 0x94,
  Jv: 0x98,
  Jnv: 0x9c,
  Jz: 0xa0,
  Jnz: 0xa4,
  Jc: 0xb0,
  Jnc: 0xb4,
  Jb: 0xb8,
  Jnb: 0xbc,
  Shr: 0xe0,
  Shl: 0xe1,
  Ror: 0xe2,
  Rol: 0xe3,
  Hlt: 0xf0,
} as const;

export type AhmesInstruction = (typeof AhmesInstruction)[keyof typeof AhmesInstruction];

/** The instruction that an opcode byte runs, without the bits that it ignores. */
export function ahmesDecodeInstruction(opCode: number): number {
  switch (opCode & 0xf0) {
    case 0x90: // JN, JP, JV, JNV
    case 0xb0: // JC, JNC, JB, JNB
      return opCode & 0xfc;
    case 0xa0: // JNZ; everything else is JZ
      return (opCode & 0xfc) === AhmesInstruction.Jnz ? AhmesInstruction.Jnz : AhmesInstruction.Jz;
    case 0xe0: // SHR, SHL, ROR, ROL
      return opCode & 0xe3;
    default:
      return opCode & 0xf0;
  }
}

export interface AhmesInstructionRegister {
  opCode: number;
  operandAddress: number;
}

export interface AhmesFlags {
  halted: boolean;
  negative: boolean;
  zero: boolean;
  carry: boolean;
  overflow: boolean;
  borrow: boolean;
}

export interface AhmesRegisters {
  programCounter: number;
  accumulator: number;
  instructionRegister: AhmesInstructionRegister;
  flags: AhmesFlags;
}

export interface AhmesCpu {
  registers: AhmesRegisters;
  memory: Memory;
}

export function createAhmesRegisters(): AhmesRegisters {
  return {
    programCounter: 0,
    accumulator: 0,
    instructionRegister: { opCode: 0, operandAddress: 0 },
    flags: {
      halted: false,
      negative: false,
      zero: true,
      carry: false,
      overflow: false,
      borrow: false,
    },
  };
}

export function ahmesRegistersReset(registers: AhmesRegisters): void {
  registers.programCounter = 0;
  registers.accumulator = 0;
  registers.instructionRegister.opCode = 0;
  registers.instructionRegister.operandAddress = 0;
  registers.flags.halted = false;
  registers.flags.negative = false;
  registers.flags.zero = true;
  registers.flags.carry = false;
  registers.flags.overflow = false;
  registers.flags.borrow = false;
}

export function createAhmesCpu(): AhmesCpu {
  return { registers: createAhmesRegisters(), memory: createMemory(256) };
}

function instructionTakesOperand(opCode: number): boolean {
  switch (ahmesDecodeInstruction(opCode)) {
    case AhmesInstruction.Sta:
    case AhmesInstruction.Lda:
    case AhmesInstruction.Add:
    case AhmesInstruction.Or:
    case AhmesInstruction.And:
    case AhmesInstruction.Sub:
    case AhmesInstruction.Jmp:
    case AhmesInstruction.Jn:
    case AhmesInstruction.Jp:
    case AhmesInstruction.Jv:
    case AhmesInstruction.Jnv:
    case AhmesInstruction.Jz:
    case AhmesInstruction.Jnz:
    case AhmesInstruction.Jc:
    case AhmesInstruction.Jnc:
    case AhmesInstruction.Jb:
    case AhmesInstruction.Jnb:
      return true;
    default:
      return false;
  }
}

export function ahmesFetch(cpu: AhmesCpu): void {
  const advance = (): number => {
    const value = memoryReadByte(cpu.memory, cpu.registers.programCounter);
    cpu.registers.programCounter = (cpu.registers.programCounter + 1) & 0xff;
    return value;
  };
  const ir = cpu.registers.instructionRegister;
  ir.opCode = advance();
  ir.operandAddress = instructionTakesOperand(ir.opCode) ? advance() : 0;
}

const isNegativeByte = (value: number): boolean => (value & 0xff) > 0x7f;

export function ahmesExecute(cpu: AhmesCpu): void {
  const r = cpu.registers;
  const ir = r.instructionRegister;
  const op = ahmesDecodeInstruction(ir.opCode);
  const flags = r.flags;
  const readOperand = (): number => memoryReadByte(cpu.memory, ir.operandAddress);

  const writeAc = (value: number): void => {
    const v = value & 0xff;
    r.accumulator = v;
    flags.zero = v === 0;
    flags.negative = v > 0x7f;
  };

  const addAndUpdateFlags = (a: number, b: number): number => {
    const full = (a & 0xff) + (b & 0xff);
    flags.carry = full > 0xff;
    const result = full & 0xff;
    const sa = isNegativeByte(a);
    const sb = isNegativeByte(b);
    const sr = isNegativeByte(result);
    flags.overflow = sa === sb && sa !== sr;
    return result;
  };

  const subAndUpdateFlags = (a: number, b: number): number => {
    const full = (a & 0xff) - (b & 0xff);
    flags.borrow = full < 0;
    const result = full & 0xff;
    const sa = isNegativeByte(a);
    const sb = isNegativeByte(b);
    const sr = isNegativeByte(result);
    flags.overflow = sa !== sb && sa !== sr;
    return result;
  };

  const jumpIf = (cond: boolean): void => {
    if (cond) r.programCounter = ir.operandAddress;
  };

  switch (op) {
    case AhmesInstruction.Sta:
      memoryWriteByte(cpu.memory, ir.operandAddress, r.accumulator);
      break;
    case AhmesInstruction.Lda:
      writeAc(readOperand());
      break;
    case AhmesInstruction.Add:
      writeAc(addAndUpdateFlags(r.accumulator, readOperand()));
      break;
    case AhmesInstruction.Or:
      writeAc(r.accumulator | readOperand());
      break;
    case AhmesInstruction.And:
      writeAc(r.accumulator & readOperand());
      break;
    case AhmesInstruction.Not:
      writeAc(~r.accumulator);
      break;
    case AhmesInstruction.Sub:
      writeAc(subAndUpdateFlags(r.accumulator, readOperand()));
      break;
    case AhmesInstruction.Jmp:
      jumpIf(true);
      break;
    case AhmesInstruction.Jn:
      jumpIf(flags.negative);
      break;
    case AhmesInstruction.Jp:
      jumpIf(!flags.negative);
      break;
    case AhmesInstruction.Jv:
      jumpIf(flags.overflow);
      break;
    case AhmesInstruction.Jnv:
      jumpIf(!flags.overflow);
      break;
    case AhmesInstruction.Jz:
      jumpIf(flags.zero);
      break;
    case AhmesInstruction.Jnz:
      jumpIf(!flags.zero);
      break;
    case AhmesInstruction.Jc:
      jumpIf(flags.carry);
      break;
    case AhmesInstruction.Jnc:
      jumpIf(!flags.carry);
      break;
    case AhmesInstruction.Jb:
      jumpIf(flags.borrow);
      break;
    case AhmesInstruction.Jnb:
      jumpIf(!flags.borrow);
      break;
    case AhmesInstruction.Shr: {
      const ac = r.accumulator;
      flags.carry = (ac & 0x01) !== 0;
      writeAc(ac >>> 1);
      break;
    }
    case AhmesInstruction.Shl: {
      const ac = r.accumulator;
      flags.carry = (ac & 0x80) !== 0;
      writeAc(ac << 1);
      break;
    }
    case AhmesInstruction.Ror: {
      const ac = r.accumulator;
      const newHighBit = flags.carry ? 0x80 : 0x00;
      flags.carry = (ac & 0x01) !== 0;
      writeAc((ac >>> 1) | newHighBit);
      break;
    }
    case AhmesInstruction.Rol: {
      const ac = r.accumulator;
      const newLowBit = flags.carry ? 0x01 : 0x00;
      flags.carry = (ac & 0x80) !== 0;
      writeAc((ac << 1) | newLowBit);
      break;
    }
    default:
      // Hlt, Nop, or unknown opcode: nothing else to do.
      break;
  }

  flags.halted = op === AhmesInstruction.Hlt;
}

export function ahmesStep(cpu: AhmesCpu): void {
  ahmesFetch(cpu);
  ahmesExecute(cpu);
}

export function ahmesReset(cpu: AhmesCpu): void {
  ahmesRegistersReset(cpu.registers);
  memoryReset(cpu.memory);
}

interface DisassembledInstruction {
  text: string;
  size: number;
  mnemonic: string;
  category: AhmesCategory;
}

export type AhmesCategory = 'neander' | 'arith' | 'shift' | 'jump-ext' | 'other';

const AHMES_MNEMONICS: Record<number, { name: string; category: AhmesCategory }> = {
  [AhmesInstruction.Nop]: { name: 'NOP', category: 'other' },
  [AhmesInstruction.Sta]: { name: 'STA', category: 'neander' },
  [AhmesInstruction.Lda]: { name: 'LDA', category: 'neander' },
  [AhmesInstruction.Add]: { name: 'ADD', category: 'neander' },
  [AhmesInstruction.Or]: { name: 'OR ', category: 'neander' },
  [AhmesInstruction.And]: { name: 'AND', category: 'neander' },
  [AhmesInstruction.Not]: { name: 'NOT', category: 'neander' },
  [AhmesInstruction.Sub]: { name: 'SUB', category: 'arith' },
  [AhmesInstruction.Jmp]: { name: 'JMP', category: 'neander' },
  [AhmesInstruction.Jn]: { name: 'JN ', category: 'neander' },
  [AhmesInstruction.Jp]: { name: 'JP ', category: 'jump-ext' },
  [AhmesInstruction.Jv]: { name: 'JV ', category: 'jump-ext' },
  [AhmesInstruction.Jnv]: { name: 'JNV', category: 'jump-ext' },
  [AhmesInstruction.Jz]: { name: 'JZ ', category: 'neander' },
  [AhmesInstruction.Jnz]: { name: 'JNZ', category: 'jump-ext' },
  [AhmesInstruction.Jc]: { name: 'JC ', category: 'jump-ext' },
  [AhmesInstruction.Jnc]: { name: 'JNC', category: 'jump-ext' },
  [AhmesInstruction.Jb]: { name: 'JB ', category: 'jump-ext' },
  [AhmesInstruction.Jnb]: { name: 'JNB', category: 'jump-ext' },
  [AhmesInstruction.Shr]: { name: 'SHR', category: 'shift' },
  [AhmesInstruction.Shl]: { name: 'SHL', category: 'shift' },
  [AhmesInstruction.Ror]: { name: 'ROR', category: 'shift' },
  [AhmesInstruction.Rol]: { name: 'ROL', category: 'shift' },
  [AhmesInstruction.Hlt]: { name: 'HLT', category: 'other' },
};

export function ahmesDisassembleInstruction(content: ArrayLike<number>): DisassembledInstruction {
  if (content.length === 0) return { text: '', size: 0, mnemonic: '', category: 'other' };
  const op = content[0] ?? 0;
  const entry = AHMES_MNEMONICS[ahmesDecodeInstruction(op)] ?? {
    name: 'NOP',
    category: 'other' as const,
  };
  if (instructionTakesOperand(op)) {
    if (content.length < 2)
      return { text: '', size: 0, mnemonic: entry.name, category: entry.category };
    const operand = content[1] ?? 0;
    return {
      text: `${entry.name.trimEnd()} ${operand}`,
      size: 2,
      mnemonic: entry.name,
      category: entry.category,
    };
  }
  return { text: entry.name.trimEnd(), size: 1, mnemonic: entry.name, category: entry.category };
}

export function ahmesDisassembleInstructions(
  content: ArrayLike<number>,
): DisassembledInstruction[] {
  const out: DisassembledInstruction[] = [];
  let offset = 0;
  while (offset < content.length) {
    const slice: number[] = [];
    for (let i = offset; i < content.length; i++) slice.push(content[i] ?? 0);
    const item = ahmesDisassembleInstruction(slice);
    if (item.size === 0) break;
    out.push(item);
    offset += item.size;
  }
  return out;
}
