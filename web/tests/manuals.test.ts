import { existsSync, readFileSync } from 'node:fs';
import { describe, expect, it } from 'vitest';
import { assembleProgram as assembleCesar } from '@/assemblers/cesar';
import { assembleProgram as assembleRamses } from '@/assemblers/ramses';
import { ahmesDisassembleInstruction, ahmesStep, createAhmesCpu } from '@/core/ahmes';
import { CesarKeyboardMemoryAddress, cesarStep, createCesarCpu } from '@/core/cesar';
import { createNeanderCpu, neanderDisassembleInstruction, neanderStep } from '@/core/neander';
import { createRamsesCpu, ramsesStep } from '@/core/ramses';

// The manuals in doc/ are also pages of the site, at /manuals/<name>. A link
// that is relative to doc/ works on GitHub, but leads nowhere on the site.
const root = new URL('../../', import.meta.url);
const REPOSITORY = 'https://github.com/fdcastel/ArchSims/';

describe.each(['Neander', 'Ahmes', 'Ramses', 'Cesar'])('the manual of %s', (name) => {
  const text = readFileSync(new URL(`doc/${name}.md`, root), 'utf8');
  const targets = [...text.matchAll(/\]\(([^)\s]+)\)/g)].map((match) => match[1]!);

  it('links with whole addresses, which work on GitHub and on the site', () => {
    expect(targets.length).toBeGreaterThan(0);
    expect(targets.filter((target) => !/^(https:\/\/|#)/.test(target))).toEqual([]);
  });

  it('links to files that exist', () => {
    const files = targets
      .filter((target) => target.startsWith(REPOSITORY))
      .map((target) => /^(?:blob|tree)\/master\/([^#]+)/.exec(target.slice(REPOSITORY.length)))
      .flatMap((match) => (match ? [match[1]!] : []));
    expect(files.length).toBeGreaterThan(0);
    expect(files.filter((file) => !existsSync(new URL(file, root)))).toEqual([]);
  });
});

// Neander and Ahmes have no assembler: their manuals give each example as a
// table of bytes. These tests read the tables from the manuals and run them.
interface ByteExample {
  memory: Map<number, number>;
  /** Rows that give a byte to an address that already has one: data on top of the code. */
  overlaps: string[];
  rows: { address: number; bytes: number[]; source: string }[];
}

function byteExamples(manual: string): Map<string, ByteExample> {
  const text = readFileSync(new URL(`doc/${manual}.md`, root), 'utf8');
  const examples = new Map<string, ByteExample>();
  for (const section of text.split(/^### /m).slice(1)) {
    const table = /```\n(Address +Bytes[^\n]*)\n([^]*?)```/.exec(section);
    if (!table) continue;
    const header = table[1]!;
    const example: ByteExample = { memory: new Map(), overlaps: [], rows: [] };
    for (const line of table[2]!.split('\n')) {
      const row = /^ *(0x[0-9A-F]+|\d+) +((?:0x[0-9A-F]{2} ?)+)/.exec(line);
      if (!row) continue;
      const address = Number(row[1]);
      const bytes = row[2]!.trim().split(' ').map(Number);
      const source = line.slice(header.indexOf('Source'), header.indexOf('Comment')).trim();
      example.rows.push({ address, bytes, source });
      bytes.forEach((byte, index) => {
        if (example.memory.has(address + index)) example.overlaps.push(line.trim());
        example.memory.set(address + index, byte);
      });
    }
    examples.set(section.slice(0, section.indexOf(' ')), example);
  }
  return examples;
}

/** `LDA 0x10` and `LDA 16` are the same instruction. */
function sameInstruction(source: string, disassembled: string): boolean {
  const [mnemonic, operand] = source.split(/ +/);
  const [expectedMnemonic, expectedOperand] = disassembled.split(' ');
  return (
    mnemonic === expectedMnemonic &&
    (operand === undefined ? undefined : Number(operand)) ===
      (expectedOperand === undefined ? undefined : Number(expectedOperand))
  );
}

function runExample<Cpu extends { memory: { data: Uint8Array } }>(
  example: ByteExample,
  cpu: Cpu,
  step: (cpu: Cpu) => void,
  halted: (cpu: Cpu) => boolean,
  values: Record<number, number> = {},
): Cpu {
  for (const [address, byte] of example.memory) cpu.memory.data[address] = byte;
  for (const [address, byte] of Object.entries(values)) cpu.memory.data[Number(address)] = byte;
  for (let steps = 0; !halted(cpu); steps++) {
    expect(steps).toBeLessThan(1000);
    step(cpu);
  }
  return cpu;
}

describe('the examples of the Neander manual', () => {
  const examples = byteExamples('Neander');
  const run = (name: string) =>
    runExample(examples.get(name)!, createNeanderCpu(), neanderStep, (cpu) => {
      return cpu.registers.flags.halted;
    });

  it('give each instruction with its bytes', () => {
    expect([...examples.keys()]).toEqual(['7.1', '7.2']);
    for (const { overlaps, rows } of examples.values()) {
      expect(overlaps).toEqual([]);
      for (const { bytes, source } of rows.filter((row) => row.source !== '')) {
        expect(sameInstruction(source, neanderDisassembleInstruction(bytes).text), source).toBe(
          true,
        );
      }
    }
  });

  it('7.1 adds 7 and 5', () => {
    const cpu = run('7.1');
    expect(cpu.memory.data[0x12]).toBe(0x0c);
    expect(cpu.registers.accumulator).toBe(0x0c);
    expect(cpu.registers.programCounter).toBe(7);
    expect(cpu.registers.flags).toEqual({ halted: true, negative: false, zero: false });
  });

  it('7.2 counts down from 10 to 0', () => {
    const cpu = run('7.2');
    expect(cpu.memory.data[0x10]).toBe(0);
    expect(cpu.registers.programCounter).toBe(11);
  });
});

describe('the examples of the Ahmes manual', () => {
  const examples = byteExamples('Ahmes');
  const run = (name: string, values: Record<number, number>) =>
    runExample(
      examples.get(name)!,
      createAhmesCpu(),
      ahmesStep,
      (cpu) => cpu.registers.flags.halted,
      values,
    );

  it('give each instruction with its bytes', () => {
    expect([...examples.keys()]).toEqual(['6.1', '6.2']);
    for (const { overlaps, rows } of examples.values()) {
      expect(overlaps).toEqual([]);
      for (const { bytes, source } of rows.filter((row) => row.source !== '')) {
        expect(sameInstruction(source, ahmesDisassembleInstruction(bytes).text), source).toBe(true);
      }
    }
  });

  it.each([
    [500, 600, 1100],
    [0x01ff, 0x0001, 0x0200],
    [0xffff, 0x0001, 0x0000],
  ])('6.1 adds the 16-bit numbers %i and %i', (a, b, sum) => {
    const cpu = run('6.1', { 0xe0: a >> 8, 0xe1: a & 0xff, 0xe2: b >> 8, 0xe3: b & 0xff });
    expect((cpu.memory.data[0xe4]! << 8) | cpu.memory.data[0xe5]!).toBe(sum);
  });

  it('6.2 divides -16 by two, as the manual gives it', () => {
    expect(run('6.2', {}).memory.data[0x80]).toBe(0xf8);
  });

  it.each([
    [0x10, 0x08],
    [0x7f, 0x3f],
    [0x00, 0x00],
    [0x81, 0xc0],
    [0xff, 0xff],
  ])('6.2 divides the byte %i by two and keeps the sign', (value, half) => {
    expect(run('6.2', { 0x80: value }).memory.data[0x80]).toBe(half);
  });
});

// Ramses and Cesar have an assembler: their manuals give the examples as source.
function sourceExample(manual: string, section: string, fence = '```\n'): string {
  const text = readFileSync(new URL(`doc/${manual}.md`, root), 'utf8');
  const start = text.indexOf(`### ${section} `);
  expect(start).toBeGreaterThan(-1);
  const from = text.indexOf(fence, start) + fence.length;
  return text.slice(from, text.indexOf('```', from));
}

const sample = (name: string): string => readFileSync(new URL(`Samples/${name}`, root), 'utf8');
const words = (source: string): string[] => source.split(/\s+/).filter(Boolean);

describe('the example of the Ramses manual', () => {
  const source = sourceExample('Ramses', '6.4');

  it('is the program in Samples/', () => {
    expect(words(source)).toEqual(words(sample('BitShift.Ramses.txt')));
  });

  it('shifts the bit out of the three registers and stops', () => {
    const cpu = createRamsesCpu();
    cpu.memory.data.set(assembleRamses(source).bytes);
    let steps = 0;
    for (; !cpu.registers.flags.halted; steps++) {
      expect(steps).toBeLessThan(1000);
      ramsesStep(cpu);
    }
    expect(steps).toBe(73);
    expect(cpu.registers).toMatchObject({ ra: 0, rb: 0, rx: 0, programCounter: 22 });
  });
});

describe('the examples of the Cesar manual', () => {
  it('6.3 is the program in Samples/', () => {
    expect(words(sourceExample('Cesar', '6.3'))).toEqual(words(sample('BitShift.Cesar.txt')));
  });

  it('6.3 ends as the manual says: a NOP at 32773, then the HLT at 32774', () => {
    const cpu = createCesarCpu();
    cpu.memory.data.set(assembleCesar(sourceExample('Cesar', '6.3')).bytes);
    const path: number[] = [];
    for (let steps = 0; !cpu.registers.flags.halted; steps++) {
      expect(steps).toBeLessThan(1000);
      path.push(cpu.registers.r[7]!);
      cesarStep(cpu);
    }
    expect(path.slice(-3)).toEqual([8, 32773, 32774]);
    expect([...cpu.registers.r]).toEqual([0, 0, 0, 0, 0, 0, 0, 32775]);
  });

  it('2.4 reads a key and gets ready for the next one', () => {
    const cpu = createCesarCpu();
    cpu.memory.data.set(assembleCesar(sourceExample('Cesar', '2.4', '```asm\n')).bytes);
    cpu.memory.data[CesarKeyboardMemoryAddress] = 0x80;
    cpu.memory.data[CesarKeyboardMemoryAddress + 1] = 0x41;
    for (let i = 0; i < 5; i++) cesarStep(cpu);
    expect(cpu.registers.r[1]).toBe(0x41);
    expect(cpu.memory.data[CesarKeyboardMemoryAddress]).toBe(0);
  });
});
