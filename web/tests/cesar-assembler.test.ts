import { describe, expect, it } from 'vitest';
import { AssemblerError } from '@/assemblers/error';
import { assembleInstruction, assembleProgram } from '@/assemblers/cesar';
import {
  CesarAddressMode,
  CesarFlagBit,
  CesarInstruction,
  CesarRegister,
  cesarStep,
  createCesarCpu,
  type CesarCpu,
  encodeCesarInstructionTwoOperand,
} from '@/core/cesar';
import { expectCesarState } from './helpers';

describe('cesar assembler parity', () => {
  it('AssembleInstruction works as expected', () => {
    expect(assembleInstruction('NOP')).toEqual([CesarInstruction.Nop]);
    expect(assembleInstruction('HLT')).toEqual([CesarInstruction.Hlt]);

    expect(assembleInstruction('CCC')).toEqual([CesarInstruction.Ccc]);
    expect(assembleInstruction('CCC NZVC')).toEqual([
      CesarInstruction.Ccc |
        CesarFlagBit.Negative |
        CesarFlagBit.Zero |
        CesarFlagBit.Overflow |
        CesarFlagBit.Carry,
    ]);
    expect(assembleInstruction('SCC')).toEqual([CesarInstruction.Scc]);
    expect(assembleInstruction('SCC ZC')).toEqual([
      CesarInstruction.Scc | CesarFlagBit.Zero | CesarFlagBit.Carry,
    ]);

    expect(assembleInstruction('BR 0')).toEqual([CesarInstruction.Br, 0]);
    expect(assembleInstruction('BNE 10')).toEqual([CesarInstruction.Bne, 10]);
    expect(assembleInstruction('BNE -10')).toEqual([CesarInstruction.Bne, 246]);
    expect(assembleInstruction('BNE 246')).toEqual([CesarInstruction.Bne, 246]);

    expect(assembleInstruction('JMP (R7)+')).toEqual([
      CesarInstruction.Jmp,
      CesarRegister.R7 | CesarAddressMode.RegPostInc,
    ]);
    expect(assembleInstruction('JMP ((R7)+)')).toEqual([
      CesarInstruction.Jmp,
      CesarRegister.R7 | CesarAddressMode.RegPostIncIndirect,
    ]);

    expect(assembleInstruction('JMP #10')).toEqual([
      CesarInstruction.Jmp,
      CesarRegister.R7 | CesarAddressMode.RegPostInc,
      0,
      10,
    ]);
    expect(assembleInstruction('JMP 10')).toEqual([
      CesarInstruction.Jmp,
      CesarRegister.R7 | CesarAddressMode.RegPostIncIndirect,
      0,
      10,
    ]);
    expect(assembleInstruction('JMP #-10')).toEqual([
      CesarInstruction.Jmp,
      CesarRegister.R7 | CesarAddressMode.RegPostInc,
      255,
      246,
    ]);
    expect(assembleInstruction('JMP -10')).toEqual([
      CesarInstruction.Jmp,
      CesarRegister.R7 | CesarAddressMode.RegPostIncIndirect,
      255,
      246,
    ]);

    expect(assembleInstruction('SOB R1, 123')).toEqual([
      CesarInstruction.Sob | CesarRegister.R1,
      123,
    ]);
    expect(assembleInstruction('SOB R2, -22')).toEqual([
      CesarInstruction.Sob | CesarRegister.R2,
      234,
    ]);

    expect(assembleInstruction('JSR R2, (R7)+')).toEqual([
      CesarInstruction.Jsr | CesarRegister.R2,
      CesarRegister.R7 | CesarAddressMode.RegPostInc,
    ]);
    expect(assembleInstruction('JSR R3, ((R7)+)')).toEqual([
      CesarInstruction.Jsr | CesarRegister.R3,
      CesarRegister.R7 | CesarAddressMode.RegPostIncIndirect,
    ]);

    expect(assembleInstruction('RTS R4')).toEqual([CesarInstruction.Rts | CesarRegister.R4]);

    expect(assembleInstruction('NOT #15')).toEqual([
      CesarInstruction.Not,
      CesarRegister.R7 | CesarAddressMode.RegPostInc,
      0,
      15,
    ]);
    expect(assembleInstruction('NOT 15')).toEqual([
      CesarInstruction.Not,
      CesarRegister.R7 | CesarAddressMode.RegPostIncIndirect,
      0,
      15,
    ]);

    expect(assembleInstruction('NOT R7')).toEqual([
      CesarInstruction.Not,
      CesarRegister.R7 | CesarAddressMode.Register,
    ]);
    expect(assembleInstruction('NOT (R7)+')).toEqual([
      CesarInstruction.Not,
      CesarRegister.R7 | CesarAddressMode.RegPostInc,
    ]);
    expect(assembleInstruction('NOT -(R7)')).toEqual([
      CesarInstruction.Not,
      CesarRegister.R7 | CesarAddressMode.RegPreDec,
    ]);
    expect(assembleInstruction('NOT 2(R7)')).toEqual([
      CesarInstruction.Not,
      CesarRegister.R7 | CesarAddressMode.Indexed,
      0,
      2,
    ]);
    expect(assembleInstruction('NOT (R7)')).toEqual([
      CesarInstruction.Not,
      CesarRegister.R7 | CesarAddressMode.RegisterIndirect,
    ]);
    expect(assembleInstruction('NOT ((R7)+)')).toEqual([
      CesarInstruction.Not,
      CesarRegister.R7 | CesarAddressMode.RegPostIncIndirect,
    ]);
    expect(assembleInstruction('NOT (-(R7))')).toEqual([
      CesarInstruction.Not,
      CesarRegister.R7 | CesarAddressMode.RegPreDecIndirect,
    ]);
    expect(assembleInstruction('NOT (2(R7))')).toEqual([
      CesarInstruction.Not,
      CesarRegister.R7 | CesarAddressMode.IndexedIndirect,
      0,
      2,
    ]);

    const e = encodeCesarInstructionTwoOperand(
      CesarInstruction.Mov,
      CesarAddressMode.RegPostInc,
      CesarRegister.R7,
      CesarAddressMode.Register,
      CesarRegister.R1,
    );
    expect(assembleInstruction('MOV #10, R1')).toEqual([(e >>> 8) & 0xff, e & 0xff, 0, 10]);

    const f = encodeCesarInstructionTwoOperand(
      CesarInstruction.Mov,
      CesarAddressMode.RegPostIncIndirect,
      CesarRegister.R7,
      CesarAddressMode.Register,
      CesarRegister.R2,
    );
    expect(assembleInstruction('MOV 1000, R2')).toEqual([(f >>> 8) & 0xff, f & 0xff, 3, 232]);

    const g = encodeCesarInstructionTwoOperand(
      CesarInstruction.Mov,
      CesarAddressMode.Register,
      CesarRegister.R1,
      CesarAddressMode.RegPostInc,
      CesarRegister.R2,
    );
    expect(assembleInstruction('MOV R1, (R2)+')).toEqual([(g >>> 8) & 0xff, g & 0xff]);

    const h = encodeCesarInstructionTwoOperand(
      CesarInstruction.Mov,
      CesarAddressMode.RegisterIndirect,
      CesarRegister.R1,
      CesarAddressMode.RegPreDec,
      CesarRegister.R2,
    );
    expect(assembleInstruction('MOV (R1), -(R2)')).toEqual([(h >>> 8) & 0xff, h & 0xff]);

    const i = encodeCesarInstructionTwoOperand(
      CesarInstruction.Mov,
      CesarAddressMode.Indexed,
      CesarRegister.R1,
      CesarAddressMode.RegPostIncIndirect,
      CesarRegister.R2,
    );
    expect(assembleInstruction('MOV 10(R1), ((R2)+)')).toEqual([(i >>> 8) & 0xff, i & 0xff, 0, 10]);

    const j = encodeCesarInstructionTwoOperand(
      CesarInstruction.Mov,
      CesarAddressMode.IndexedIndirect,
      CesarRegister.R1,
      CesarAddressMode.IndexedIndirect,
      CesarRegister.R2,
    );
    expect(assembleInstruction('MOV (10(R1)), (20(R2))')).toEqual([
      (j >>> 8) & 0xff,
      j & 0xff,
      0,
      10,
      0,
      20,
    ]);

    const k = encodeCesarInstructionTwoOperand(
      CesarInstruction.Mov,
      CesarAddressMode.RegPreDecIndirect,
      CesarRegister.R1,
      CesarAddressMode.IndexedIndirect,
      CesarRegister.R2,
    );
    expect(assembleInstruction('MOV (-(R1)), (20(R2))')).toEqual([
      (k >>> 8) & 0xff,
      k & 0xff,
      0,
      20,
    ]);

    expect(assembleInstruction('MOV #32768, R1')).toEqual([147, 193, 128, 0]);
    expect(assembleInstruction('MOV #-32768, R1')).toEqual([147, 193, 128, 0]);
    expect(assembleInstruction('MOV #65535, R1')).toEqual([147, 193, 255, 255]);
    expect(assembleInstruction('MOV #-1, R1')).toEqual([147, 193, 255, 255]);
  });

  it('AssembleProgram works as expected', () => {
    const program = `
        MOV #10, R1
        MOV 1000, R2
        MOV :L1, R3
        MOV :L2, R4
        MOV :L2, R5
    :L1
        HLT              ; End of program
        NOP
        NOP
        BR :L1           ; Test branch/jump backwards
        SOB R1, :L1
        JMP :L1
        BR :L3           ; Test branch/jump forward
        SOB R3, :L1
        JMP :L3
        NOP
        NOP
    :L3
        JMP :L2
    @1000
        0                ; R2 value
        123
    :L2
        1234             ; R4,R5 value
    `;

    const expectedProgram = new Uint8Array([
      147, 193, 0, 10, 155, 194, 3, 232, 155, 195, 0, 20, 155, 196, 3, 234, 155, 197, 3, 234, 240,
      0, 0, 48, 251, 81, 7, 64, 47, 0, 20, 48, 8, 83, 15, 64, 47, 0, 41, 0, 0, 64, 47, 3, 234,
    ]);
    const expectedData = new Uint8Array([0, 123, 4, 210]);

    const result = assembleProgram(program);
    expect(result.bytes.subarray(0, 45)).toEqual(expectedProgram);
    expect(result.bytes.subarray(1000, 1004)).toEqual(expectedData);

    const cpu = createCesarCpu();
    cpu.memory.data.set(result.bytes);
    cesarStep(cpu);
    cesarStep(cpu);
    cesarStep(cpu);
    cesarStep(cpu);
    cesarStep(cpu);
    cesarStep(cpu);
    expectCesarState(cpu, {
      r1: 10,
      r2: 123,
      r3: 61440,
      r4: 1234,
      r5: 1234,
      programCounter: 21,
      halted: true,
    });
  });

  it('#:Label is the address of the label as a number', () => {
    const labels = 'MOV #:List, R1\n:L1\nMOV (R1)+, R0\nCMP R1, #:L1\nHLT\n@1000\n:List\n1234';
    const numbers = 'MOV #1000, R1\nMOV (R1)+, R0\nCMP R1, #4\nHLT\n@1000\n1234';
    const { bytes } = assembleProgram(labels);
    expect(bytes).toEqual(assembleProgram(numbers).bytes);

    const cpu = createCesarCpu();
    cpu.memory.data.set(bytes);
    cesarStep(cpu);
    cesarStep(cpu);
    expectCesarState(cpu, { r0: 1234, r1: 1002, programCounter: 6 });
    expect(() => assembleProgram('NOP\nMOV #:L1, R1')).toThrow('Line 2: undefined label: L1');
  });

  it('AssembleProgram fails with undeclared label', () => {
    expect(() => assembleProgram('JMP :L1')).toThrow('Line 1: undefined label: L1');
  });

  it('errors tell the line', () => {
    const errors: Array<[source: string, line: number, message: string]> = [
      ['NOP\n:L1\nNOP\n:L1', 4, 'duplicate label: L1'],
      ['NOP\nMOV R1, :L1\nBR :L1', 2, 'undefined label: L1'],
      ['@65535 1\n2', 2, 'the program does not fit in memory'],
      ['@65535\n256', 2, 'the program does not fit in memory'],
      ['@65535\nBR 1', 2, 'the program does not fit in memory'],
      ['BR :L1\nBR :L2\n:L1\nBR :L3\nBR :L2', 2, 'undefined label: L2'], // the first one
      ['NOP\nBR :L1\n@1000\n:L1', 2, 'label out of reach of the branch: L1'], // the branch, not the label
      [':L1\n@1000\nBR :L1', 3, 'label out of reach of the branch: L1'],
      ['NOP\nSOB R1, 128', 2, 'SOB offset out of range -128..127: 128'],
      ['NOP\nJMP R1', 2, 'JMP and JSR cannot take a register as the target'],
      ['NOP\nCLR\n\nHLT', 2, 'expected an operand'], // not the line of HLT
    ];
    for (const [source, line, problem] of errors) {
      expect(() => assembleProgram(source), source).toThrow(new AssemblerError(line, problem));
    }
  });

  it('AssembleProgram fails with far branches', () => {
    const program = `
        BR :L1
    @1000
    :L1
        HLT
    `;
    expect(() => assembleProgram(program)).toThrow('Line 2: label out of reach of the branch: L1');
  });

  it('accepts hex, octal and binary numbers', () => {
    expect(assembleInstruction('MOV #0x12AB, R0')).toEqual(assembleInstruction('MOV #4779, R0'));
    expect(assembleInstruction('CLR -0x10(R1)')).toEqual(assembleInstruction('CLR -16(R1)'));
    const { bytes } = assembleProgram('@0x10 0xFF 0b101 0o17 0xffda');
    expect([...bytes.slice(0x10, 0x15)]).toEqual([0xff, 5, 15, 0xff, 0xda]);
  });

  it('a jump to a register is an error', () => {
    for (const source of ['JMP R1', 'JSR R1, R2']) {
      expect(() => assembleInstruction(source), source).toThrow(
        'Line 1: JMP and JSR cannot take a register as the target',
      );
    }
  });

  it('SOB reaches a label from 127 bytes back to 128 ahead', () => {
    const run = (source: string, address: number): CesarCpu => {
      const cpu = createCesarCpu();
      cpu.memory.data.set(assembleProgram(source).bytes);
      cpu.registers.r[1] = 2;
      cpu.registers.r[7] = address;
      cesarStep(cpu);
      return cpu;
    };
    const back = run(':L1 @125 SOB R1, :L1', 125);
    expectCesarState(back, { r1: 1, programCounter: 0, memoryAt: [[126, 127]] });
    const ahead = run('@200 SOB R1, :L2 @330 :L2', 200);
    expectCesarState(ahead, { r1: 1, programCounter: 330, memoryAt: [[201, 0x80]] });

    for (const source of [':L1 @126 SOB R1, :L1', 'SOB R1, :L1 @131 :L1']) {
      expect(() => assembleProgram(source), source).toThrow(
        'Line 1: label out of reach of the branch: L1',
      );
    }
  });

  it('SOB with a number outside -128..127 is an error', () => {
    expect(assembleInstruction('SOB R1, 127')).toEqual([0x51, 127]);
    expect(assembleInstruction('SOB R1, -128')).toEqual([0x51, 128]);
    for (const number of [128, -129]) {
      expect(() => assembleInstruction(`SOB R1, ${number}`)).toThrow(
        `Line 1: SOB offset out of range -128..127: ${number}`,
      );
    }
  });

  it('a number that does not fit is an error', () => {
    const errors: Array<[source: string, message: string]> = [
      ['MOV #65536, R1', 'value out of range -32768..65535: 65536'],
      ['MOV #-32769, R1', 'value out of range -32768..65535: -32769'],
      ['MOV R1, 65536', 'value out of range -32768..65535: 65536'],
      ['CLR 0x10000(R1)', 'value out of range -32768..65535: 65536'],
      ['CLR (65536(R1))', 'value out of range -32768..65535: 65536'],
      ['JMP 65536', 'value out of range -32768..65535: 65536'],
      ['65536', 'value out of range -32768..65535: 65536'],
      ['-32769', 'value out of range -32768..65535: -32769'],
      ['3000000000', 'value out of range -32768..65535: 3000000000'],
      ['@65536', 'address out of range 0..65535: 65536'],
      ['@-1', 'address out of range 0..65535: -1'],
      ['BR 256', 'branch offset out of range -128..255: 256'],
      ['BNE -129', 'branch offset out of range -128..255: -129'],
      ['SOB R1, 40000', 'SOB offset out of range -128..127: 40000'],
    ];
    for (const [source, problem] of errors) {
      expect(() => assembleProgram(`NOP\n${source}`), source).toThrow(
        new AssemblerError(2, problem),
      );
    }
  });

  it('the largest and the smallest numbers fit', () => {
    const programs: Array<[source: string, bytes: number[]]> = [
      ['65535 -32768', [0xff, 0xff, 0x80, 0x00]],
      ['MOV #65535, R1', [0x93, 0xc1, 0xff, 0xff]],
      ['BR 255 BR -128', [0x30, 0xff, 0x30, 0x80]],
    ];
    for (const [source, bytes] of programs) {
      expect([...assembleProgram(source).bytes.slice(0, bytes.length)], source).toEqual(bytes);
    }
    expect(assembleProgram('@65535 7').bytes[65535]).toBe(7);
  });

  it('AssembleProgram fails with duplicate label', () => {
    expect(() => assembleProgram(':L1\n:L1')).toThrow('Line 2: duplicate label: L1');
  });

  it('records per-byte source-line mapping and instruction addresses', () => {
    const program = `BR 10
HLT
@5
42`;
    const result = assembleProgram(program);
    expect(result.addrToLine.get(0)).toBe(1);
    expect(result.addrToLine.get(1)).toBe(1);
    expect(result.addrToLine.get(2)).toBe(2);
    expect(result.addrToLine.get(5)).toBe(4);
    expect(result.instrAddrs).toEqual([0, 2]);
  });
});
