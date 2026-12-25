import { describe, expect, it } from 'vitest';
import { readMemFile, writeMemFile } from '@/core/memfile';

// original.test.ts reads and compares files saved by the original simulators.

const header = (signature: string): number[] =>
  [0x03, ...signature].map((c) => (typeof c === 'number' ? c : c.charCodeAt(0)));
const machines = ['neander', 'ahmes', 'ramses'] as const;
const bytes = Uint8Array.from({ length: 256 }, (_, i) => i * 7);

describe('memfile', () => {
  it('starts with the signature of the machine', () => {
    const start = (file: Uint8Array): number[] => [...file.subarray(0, 4)];
    expect(start(writeMemFile('neander', bytes))).toEqual(header('NDR'));
    expect(start(writeMemFile('ahmes', bytes))).toEqual(header('AHM'));
    expect(start(writeMemFile('ramses', bytes))).toEqual(header('RMS'));
    expect(start(writeMemFile('cesar', new Uint8Array(65536)))).toEqual(header('C16'));
  });

  it('puts a zero after each byte, except on Cesar', () => {
    const file = writeMemFile('ramses', bytes);
    expect(file.length).toBe(4 + 512);
    expect([...file.subarray(4, 10)]).toEqual([0, 0, 7, 0, 14, 0]);

    const words = Uint8Array.from({ length: 65536 }, (_, i) => i ^ (i >>> 8));
    const cesar = writeMemFile('cesar', words);
    expect(cesar.length).toBe(4 + 65536);
    expect(cesar.subarray(4)).toEqual(words);
  });

  it.each(machines)('reads back what it writes: %s', (name) => {
    expect(readMemFile(name, writeMemFile(name, bytes))).toEqual(bytes);
  });

  it('reads back what it writes: cesar', () => {
    const words = Uint8Array.from({ length: 65536 }, (_, i) => i ^ (i >>> 8));
    expect(readMemFile('cesar', writeMemFile('cesar', words))).toEqual(words);
  });

  it.each([
    ['neander', 'NDR'],
    ['ahmes', 'NDR'],
    ['ramses', 'RMS'],
  ] as const)('reads the files that ArchSims saved before, without the zeros: %s', (name, sig) => {
    expect(readMemFile(name, Uint8Array.from([...header(sig), ...bytes]))).toEqual(bytes);
  });

  it('loads a Neander program on Ahmes and Ramses, but not the other way round', () => {
    const file = writeMemFile('neander', bytes);
    expect(readMemFile('ahmes', file)).toEqual(bytes);
    expect(readMemFile('ramses', file)).toEqual(bytes);
    expect(() => readMemFile('neander', writeMemFile('ahmes', bytes))).toThrowError(/"NDR"/);
    expect(() => readMemFile('ahmes', writeMemFile('ramses', bytes))).toThrowError(/"AHM"/);
    expect(() => readMemFile('cesar', file)).toThrowError(/"C16"/);
  });

  it('refuses a file that is not a memory image, or is cut short', () => {
    const file = writeMemFile('ramses', bytes);
    expect(() => readMemFile('ramses', file.subarray(0, 400))).toThrowError(/expected 516 bytes/);
    expect(() => readMemFile('ramses', new Uint8Array(0))).toThrowError(/Not a .mem file/);
    file[0] = 0x05;
    expect(() => readMemFile('ramses', file)).toThrowError(/Not a .mem file/);
    const cesar = writeMemFile('cesar', new Uint8Array(65536));
    expect(() => readMemFile('cesar', cesar.subarray(0, 1000))).toThrowError(/65539 bytes/);
  });

  it('refuses to write a memory of the wrong size', () => {
    expect(() => writeMemFile('ramses', new Uint8Array(255))).toThrowError(/expected 256 bytes/);
    expect(() => writeMemFile('cesar', new Uint8Array(256))).toThrowError(/expected 65536 bytes/);
  });
});
