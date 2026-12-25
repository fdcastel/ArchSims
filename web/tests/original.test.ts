import { readFileSync } from 'node:fs';
import { describe, expect, it } from 'vitest';
import * as cesarAssembler from '@/assemblers/cesar';
import * as ramsesAssembler from '@/assemblers/ramses';
import {
  ahmesDisassembleInstruction,
  ahmesStep,
  createAhmesCpu,
  type AhmesCpu,
} from '@/core/ahmes';
import {
  cesarDisassembleInstruction,
  cesarStep,
  createCesarCpu,
  type CesarCpu,
} from '@/core/cesar';
import { readMemFile, writeMemFile } from '@/core/memfile';
import type { Memory } from '@/core/memory';
import {
  createNeanderCpu,
  neanderDisassembleInstruction,
  neanderStep,
  type NeanderCpu,
} from '@/core/neander';
import {
  createRamsesCpu,
  ramsesDisassembleInstruction,
  ramsesStep,
  type RamsesCpu,
} from '@/core/ramses';
import { createRamsesEmulator, ramsesEmulatorStep, type RamsesEmulator } from './ramses-emulator';

// Replays what the original simulators did, as recorded in oracle/vectors.
// oracle/README.md describes the records, and where ArchSims differs on purpose.

const vectors = (file: string): URL => new URL(`../../oracle/vectors/${file}`, import.meta.url);
const linesOf = (file: string): string[] =>
  readFileSync(vectors(file), 'utf8').split('\n').slice(1).filter(Boolean);

const hex = (value: number, digits: number): string =>
  value.toString(16).toUpperCase().padStart(digits, '0');

const FLAGS = { N: 'negative', Z: 'zero', V: 'overflow', C: 'carry', B: 'borrow' };

interface Cpu {
  registers: { flags: { halted: boolean } };
  memory: Memory;
}

interface Machine<C extends Cpu> {
  create(): C;
  step(cpu: C): void;
  /** The program counter is the last register. */
  getRegisters(cpu: C): number[];
  setRegisters(cpu: C, values: number[]): void;
  /** Left out for the Ramses emulator, which only has to compute the same. */
  disassemble?(bytes: number[]): { text: string; size: number };
}

/** On Cesar, the original computes V from an inverted sign in ASR and ASL. */
function correctOverflow(flags: string): string {
  const overflow = flags.includes('N') !== flags.includes('C');
  const letters = [...'NZVC'].filter((f) => (f === 'V' ? overflow : flags.includes(f)));
  return letters.join('') || '-';
}

/** The text ArchSims shows on purpose where the original shows less, or something else. */
function expectedText(theirs: string, ours: string): string {
  if (!/^[A-Z]{2}/.test(theirs)) return /^(NOP$|\?)/.test(ours) ? ours : 'NOP or ?'; // undefined opcode
  return theirs
    .replace('JZ?', 'JZ')
    .replace(/^(J\w+) (\d+) ?#(\d*)$/, '$1 #$2$3') // Ramses "JMP 12#2"
    .replace(/^(JMP|JSR R\d,) R\d$/, '$1 ?'); // illegal jump on Cesar
}

/** Runs one recorded case. Returns our outcome and the original's, in the recorded form. */
function replay<C extends Cpu>(
  machine: Machine<C>,
  line: string,
): { ours: string; theirs: string } {
  const [input, output] = line.split(' > ') as [string, string];
  const [, registers, flags, memory] = input.split(' ') as [string, string, string, string];
  const [endRegisters, endFlags, changes, accesses, steps, size, ...words] = output.split(' ');

  const cpu = machine.create();
  const { data } = cpu.memory;
  const digits = data.length > 256 ? 4 : 2;
  for (const block of memory.split(';')) {
    const [address, bytes = ''] = block.split('=');
    const start = parseInt(address!, 16);
    bytes.match(/../g)?.forEach((b, i) => (data[(start + i) % data.length] = parseInt(b, 16)));
  }
  const start = registers.split(',').map((r) => parseInt(r, 16));
  machine.setRegisters(cpu, start);
  const cpuFlags = cpu.registers.flags as unknown as Record<string, boolean>;
  for (const [letter, name] of Object.entries(FLAGS)) {
    if (name in cpuFlags) cpuFlags[name] = flags.includes(letter);
  }

  const before = data.slice();
  const code = Array.from({ length: 6 }, (_, i) => data[(start.at(-1)! + i) % data.length]!);
  for (let i = 0; i < Number(steps); i++) machine.step(cpu);

  const letters = Object.entries(FLAGS).flatMap(([letter, name]) => (cpuFlags[name] ? letter : []));
  let written = '';
  data.forEach((b, i) => {
    if (b !== before[i]) written += `${hex(i, digits)}=${hex(b, 2)};`;
  });
  const ours = [
    machine
      .getRegisters(cpu)
      .map((r) => hex(r, digits))
      .join(','),
    letters.join('') + (cpuFlags.halted ? 'H' : '') || '-',
    written || '-',
  ];
  const shiftsOnCesar = digits === 4 && (code[0] === 0x88 || code[0] === 0x89);
  const theirs = [endRegisters, shiftsOnCesar ? correctOverflow(endFlags!) : endFlags, changes];

  if (machine.disassemble) {
    const shown = machine.disassemble(code);
    const text = shown.text.replace(/ +/g, ' ');
    ours.push(String(cpu.memory.readCount + cpu.memory.writeCount));
    theirs.push(accesses);
    if (size !== '0') {
      ours.push(String(shown.size), text);
      theirs.push(size, expectedText(words.filter(Boolean).join(' '), text));
    }
  }
  return { ours: ours.join(' '), theirs: theirs.join(' ') };
}

/** One test for each `# title` in the file. */
function replayAll<C extends Cpu>(file: string, machine: Machine<C>): void {
  const sections = new Map<string, string[]>();
  let cases: string[] = [];
  for (const line of linesOf(file)) {
    if (line.startsWith('# ')) sections.set(line.slice(2), (cases = []));
    else cases.push(line);
  }
  it.each([...sections])('%s', (_, recorded) => {
    const wrong = recorded.flatMap((line) => {
      const { ours, theirs } = replay(machine, line);
      return ours === theirs ? [] : [{ line, ours, theirs }];
    });
    expect({ wrong: wrong.length, first: wrong.slice(0, 3) }).toEqual({ wrong: 0, first: [] });
  });
}

const accumulatorMachine = {
  getRegisters: ({
    registers: r,
  }: {
    registers: { accumulator: number; programCounter: number };
  }) => [r.accumulator, r.programCounter],
  setRegisters: (
    { registers: r }: { registers: { accumulator: number; programCounter: number } },
    values: number[],
  ) => {
    [r.accumulator, r.programCounter] = values as [number, number];
  },
};

const ramses = {
  getRegisters: ({ registers: r }: RamsesCpu) => [r.ra, r.rb, r.rx, r.hidden, r.programCounter],
  setRegisters: ({ registers: r }: RamsesCpu, values: number[]) => {
    [r.ra, r.rb, r.rx, r.hidden, r.programCounter] = values as [
      number,
      number,
      number,
      number,
      number,
    ];
  },
};

describe('Neander, as the original', () => {
  replayAll<NeanderCpu>('neander.txt', {
    ...accumulatorMachine,
    create: createNeanderCpu,
    step: neanderStep,
    disassemble: neanderDisassembleInstruction,
  });
});

describe('Ahmes, as the original', () => {
  replayAll<AhmesCpu>('ahmes.txt', {
    ...accumulatorMachine,
    create: createAhmesCpu,
    step: ahmesStep,
    disassemble: ahmesDisassembleInstruction,
  });
});

describe('Ramses, as the original', () => {
  replayAll<RamsesCpu>('ramses.txt', {
    ...ramses,
    create: createRamsesCpu,
    step: ramsesStep,
    disassemble: ramsesDisassembleInstruction,
  });
});

describe('Ramses emulator on Cesar, as the original', () => {
  replayAll<RamsesEmulator>('ramses.txt', {
    ...ramses,
    create: createRamsesEmulator,
    step: ramsesEmulatorStep,
  });
});

describe('Cesar, as the original', () => {
  replayAll<CesarCpu>('cesar.txt', {
    create: createCesarCpu,
    step: cesarStep,
    getRegisters: (cpu: CesarCpu) => Array.from(cpu.registers.r),
    setRegisters: (cpu: CesarCpu, values) => values.forEach((v, i) => (cpu.registers.r[i] = v)),
    disassemble: cesarDisassembleInstruction,
  });
});

describe('Assemblers, as the original', () => {
  const check = (file: string, assemble: (source: string) => ArrayLike<number>): void => {
    const wrong = linesOf(file).flatMap((line) => {
      const [source, theirs] = line.split(' > ') as [string, string];
      let ours = 'ERROR';
      try {
        ours = Array.from(assemble(source), (b) => hex(b, 2)).join('');
      } catch {
        // Our messages are different: only the refusal is compared.
      }
      return ours === theirs ? [] : [{ source, ours, theirs }];
    });
    expect({ wrong: wrong.length, first: wrong.slice(0, 10) }).toEqual({ wrong: 0, first: [] });
  };

  it('Ramses', () => check('ramses-assembler.txt', ramsesAssembler.assembleInstruction));

  it('Cesar', () =>
    check('cesar-assembler.txt', (line) => {
      const address = parseInt(line.slice(0, 4), 16);
      const target = / A(\d+)$/.exec(line);
      const source = line.slice(5).replace(/ A\d+$/, ' :Target');
      const program = cesarAssembler.assembleProgram(
        `${target ? `@${target[1]} :Target` : ''} @${address} ${source}`,
      );
      // The bytes on the instruction's line are the ones it wrote.
      return [...program.addrToLine.keys()].map((a) => program.bytes[a]!);
    }));
});

describe('Memory files, as the original', () => {
  const file = (name: string): Uint8Array => new Uint8Array(readFileSync(vectors(name)));
  const bytes = Uint8Array.from({ length: 256 }, (_, i) => i * 7 + 3);
  const words = Uint8Array.from({ length: 65536 }, (_, i) => i * 7 + (i >> 8));

  it.each(['neander', 'ahmes', 'ramses'] as const)('%s', (name) => {
    expect(readMemFile(name, file(`${name}.mem`))).toEqual(bytes);
    expect(writeMemFile(name, bytes)).toEqual(file(`${name}.mem`));
  });

  it('cesar, which leaves the last cell out of the file', () => {
    const saved = file('cesar.mem');
    const withoutLast = words.slice();
    withoutLast[0xffff] = 0;
    expect(readMemFile('cesar', saved)).toEqual(withoutLast);
    // Ours adds that cell at the end. The original reads its own size and stops there.
    expect(writeMemFile('cesar', words).slice(0, saved.length)).toEqual(saved);
  });
});
