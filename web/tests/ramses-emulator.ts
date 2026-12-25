import { readFileSync } from 'node:fs';
import { assembleProgram } from '@/assemblers/cesar';
import { cesarStep, createCesarCpu, type CesarCpu } from '@/core/cesar';
import type { Memory } from '@/core/memory';
import type { RamsesCpu, RamsesRegisters } from '@/core/ramses';

/**
 * A Ramses emulator written in Cesar assembly, run on the Cesar core. It looks
 * like a RamsesCpu, so the Ramses tests can drive it. Shared with the F# suite.
 */
const SOURCE = new URL(
  '../../fs/ArchSims.Emulators.Tests/RamsesEmulator.Cesar.txt',
  import.meta.url,
);

// The emulator keeps each value in the low byte of a word.
const ADDRESS = {
  ra: 257,
  rb: 259,
  rx: 261,
  programCounter: 263,
  opCode: 265,
  operandAddress: 267,
  halted: 269,
  negative: 271,
  zero: 273,
  carry: 275,
  hidden: 277,
};
const PROC_STEP = 300;
const PROC_RESET = 500;

export interface RamsesEmulator extends RamsesCpu {
  host: CesarCpu;
}

let image: Uint8Array | null = null;

export function createRamsesEmulator(): RamsesEmulator {
  image ??= assembleProgram(readFileSync(SOURCE, 'utf8')).bytes;
  const host = createCesarCpu();
  host.memory.data.set(image);

  const { data } = host.memory;
  const bytes = <K extends keyof typeof ADDRESS>(...names: K[]): Record<K, number> => {
    const view = {} as Record<K, number>;
    for (const name of names) {
      Object.defineProperty(view, name, {
        enumerable: true,
        get: () => data[ADDRESS[name]],
        set: (value: number) => (data[ADDRESS[name]] = value),
      });
    }
    return view;
  };
  const flags = {} as RamsesRegisters['flags'];
  for (const name of ['halted', 'negative', 'zero', 'carry'] as const) {
    Object.defineProperty(flags, name, {
      enumerable: true,
      get: () => data[ADDRESS[name]] === 1,
      set: (value: boolean) => (data[ADDRESS[name]] = value ? 1 : 0),
    });
  }

  const registers = Object.assign(bytes('ra', 'rb', 'rx', 'hidden', 'programCounter'), {
    instructionRegister: bytes('opCode', 'operandAddress'),
    flags,
  });
  // The guest's 256 bytes are the first page of the host's memory.
  const memory: Memory = { ...host.memory, data: data.subarray(0, 256) };

  const cpu = { host, registers, memory };
  ramsesEmulatorReset(cpu);
  return cpu;
}

function call(host: CesarCpu, procedure: number): void {
  host.registers.r[7] = procedure;
  do cesarStep(host);
  while (!host.registers.flags.halted);
}

export const ramsesEmulatorStep = (cpu: RamsesEmulator): void => call(cpu.host, PROC_STEP);
export const ramsesEmulatorReset = (cpu: RamsesEmulator): void => call(cpu.host, PROC_RESET);
