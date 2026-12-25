import { flushSync } from 'svelte';
import { afterEach, describe, expect, it, vi } from 'vitest';
import {
  createNeanderCpu,
  neanderDisassembleInstruction,
  NeanderInstruction as I,
  neanderRegistersReset,
  neanderStep,
} from '@/core/neander';
import {
  cesarDisassembleInstruction,
  cesarRegistersReset,
  cesarStep,
  createCesarCpu,
} from '@/core/cesar';
import { SAMPLES_BY_MACHINE } from '@/samples';
import { createMachine } from '@/ui/panels/machine.svelte';

// Opens with the "Sum of memory" sample: 00 LDA 80, 02 ADD 81, 04 ADD 82,
// 06 ADD 83, 08 STA 84, 0A HLT.
const neander = () =>
  createMachine({
    name: 'neander',
    cpu: createNeanderCpu(),
    step: neanderStep,
    resetRegisters: neanderRegistersReset,
    programCounter: (r) => r.programCounter,
    disassemble: neanderDisassembleInstruction,
  });
const cesar = () =>
  createMachine({
    name: 'cesar',
    cpu: createCesarCpu(),
    step: cesarStep,
    resetRegisters: cesarRegistersReset,
    programCounter: (r) => r.r[7] ?? 0,
    disassemble: cesarDisassembleInstruction,
  });

let machine: { pause(): void } | null = null;
const start = <M extends { pause(): void }>(create: () => M): M => {
  const created = create();
  machine = created;
  return created;
};
afterEach(() => machine?.pause());

describe('machine', () => {
  it('opens with the first sample loaded and nothing executed', () => {
    const m = start(neander);
    expect(m.program?.id).toBe('neander-sum');
    expect(m.view).toMatchObject({ pc: 0, steps: 0, reads: 0, writes: 0, instruction: null });
    expect(m.view.bytes[0x83]).toBe(0x10);
  });

  it('reports the data address each instruction touched, not its own bytes', () => {
    const m = start(neander);
    m.step(); // LDA 80
    expect(m.view).toMatchObject({ lastRead: 0x80, lastWrite: null });
    for (let i = 0; i < 4; i++) m.step(); // ..STA 84
    expect(m.view).toMatchObject({ lastRead: null, lastWrite: 0x84 });
    m.step(); // HLT
    expect(m.view).toMatchObject({ lastRead: null, lastWrite: null, halted: true });
  });

  it('tells which flags the last instruction changed', () => {
    const m = start(neander);
    const changed = () =>
      (['negative', 'zero', 'halted'] as const).filter((f) => m.flag(f).changed);
    m.load([I.Not, I.Not, I.Nop, I.Not, I.Hlt]);
    expect(changed()).toEqual([]);
    m.step(); // AC = FF
    expect(changed()).toEqual(['negative', 'zero']);
    m.step(); // AC = 00
    expect(changed()).toEqual(['negative', 'zero']);
    m.step(); // NOP
    expect(changed()).toEqual([]);
    m.step();
    m.step(); // HLT
    expect(changed()).toEqual(['halted']);
    m.reset(); // not the work of an instruction
    expect(changed()).toEqual([]);
  });

  it('lists the bytes marked as data as data, and decodes again after them', () => {
    const m = start(neander);
    const texts = () => m.disassembly(0, 5).map((item) => item.text);
    m.load([I.Jmp, 3, I.Lda, I.Not, I.Hlt]);
    expect(texts()).toEqual(['JMP 3', 'LDA 96', 'HLT']); // LDA takes the NOT for its operand
    m.markData(2, 2, true);
    expect(texts()).toEqual(['JMP 3', 'DATA 32', 'NOT', 'HLT']);
    m.markData(4, 2, true); // in any order
    expect(texts()).toEqual(['JMP 3', 'DATA 32', 'DATA 96', 'DATA 240']);
    m.markData(3, 4, false);
    expect(texts()).toEqual(['JMP 3', 'DATA 32', 'NOT', 'HLT']);

    m.step();
    expect(m.view.pc, 'the CPU does not care').toBe(3);
    m.reset();
    expect([...m.data]).toEqual([2]);
    m.load([I.Hlt]);
    expect([...m.data]).toEqual([]);
  });

  it('keeps the address of a taken jump', () => {
    const m = start(neander);
    m.load([I.Jmp, 0x40]);
    m.step();
    expect(m.view.pc).toBe(0x40);
    expect(m.view.instruction).toMatchObject({ address: 0, size: 2, text: 'JMP 64' });
  });

  it('includes a Cesar immediate in the instruction and reports a word by its first byte', () => {
    const m = start(cesar);
    m.load([0x93, 0xd9, 0x12, 0x34, 0x01, 0x00]); // MOV #0x1234, 256(R1)
    m.step();
    expect(m.view.instruction).toMatchObject({ address: 0, size: 6 });
    expect(m.view.pc).toBe(6);
    expect(m.view).toMatchObject({ lastRead: null, lastWrite: 0x100 });
    expect([...m.view.bytes.slice(0x100, 0x102)]).toEqual([0x12, 0x34]);
  });

  it('notifies readers after every command', () => {
    const m = start(neander);
    const seen: number[] = [];
    const stop = $effect.root(() => {
      $effect(() => {
        seen.push(m.view.steps);
      });
    });
    flushSync();
    m.step();
    flushSync();
    m.reset();
    flushSync();
    stop();
    expect(seen).toEqual([0, 1, 0]);
  });

  for (const speed of [100, 0]) {
    it(`stops by itself on HLT at speed ${speed}`, async () => {
      const m = start(neander);
      m.setSpeed(speed);
      m.run();
      expect(m.running).toBe(true);
      await vi.waitFor(() => expect(m.running).toBe(false));
      expect(m.view).toMatchObject({ halted: true, steps: 6 });
    });
  }

  it('stops at a breakpoint and runs on from it', async () => {
    const m = start(neander);
    m.setSpeed(0);
    m.toggleBreakpoint(4);
    m.run();
    await vi.waitFor(() => expect(m.running).toBe(false));
    expect(m.view).toMatchObject({ pc: 4, halted: false });
    m.run();
    await vi.waitFor(() => expect(m.running).toBe(false));
    expect(m.view.halted).toBe(true);
  });

  it('pauses an endless loop, and changes speed without stopping it', async () => {
    const m = start(neander);
    m.load([I.Jmp, 0x00]);
    m.setSpeed(100);
    m.run();
    await vi.waitFor(() => expect(m.view.steps).toBeGreaterThan(1));
    m.setSpeed(0);
    expect(m.running).toBe(true);
    await vi.waitFor(() => expect(m.view.steps).toBeGreaterThan(2000));
    m.pause();
    const { steps } = m.view;
    await new Promise((resolve) => setTimeout(resolve, 50));
    expect(m.view.steps).toBe(steps);
  });

  it('ignores STEP while running or halted', async () => {
    const m = start(neander);
    m.load([I.Hlt]);
    m.step();
    m.step();
    m.run();
    expect(m.running).toBe(false);
    expect(m.view.steps).toBe(1);
  });

  it('STEP BACK shows again what was there before each instruction', () => {
    const m = start(neander);
    const flags = () => (['negative', 'zero', 'halted'] as const).map((f) => m.flag(f));
    const shown = () => ({ ...m.view, flags: flags(), items: m.disassembly(0, 16) });
    const before: object[] = [];
    while (!m.view.halted) {
      before.push(shown());
      m.step();
    }
    expect(before).toHaveLength(6);
    expect(m.view.bytes[0x84]).toBe(0x1e);
    while (before.length) {
      expect(m.canStepBack).toBe(true);
      m.stepBack();
      expect(shown()).toEqual(before.pop());
    }
    expect(m.view.bytes[0x84]).toBe(0);
    expect(m.canStepBack).toBe(false);
    m.stepBack(); // does nothing
    expect(m.view.steps).toBe(0);
  });

  it('STEP BACK after a RUN goes back 10,000 instructions, and not while it runs', async () => {
    const m = start(neander);
    m.load([I.Lda, 0x80, I.Add, 0x81, I.Sta, 0x80, I.Jmp, 0], null);
    m.edit(0x81, 1); // counts up in 80
    m.setSpeed(0);
    m.run();
    await vi.waitFor(() => expect(m.view.steps).toBeGreaterThan(12_000));
    m.stepBack();
    expect(m.running).toBe(true);
    m.pause();
    const { steps } = m.view;
    while (m.canStepBack) m.stepBack();
    expect(m.view.steps).toBe(steps - 10_000);
    expect(m.view.bytes[0x80]).toBe(Math.floor((m.view.steps + 1) / 4) & 0xff);
  });

  it('STEP BACK also takes back a key that came after the instruction', () => {
    const m = start(cesar);
    m.load([0x81, 0x00, 0x00]); // NOT R0 ; NOP
    m.poke(0xffdb, 0x41);
    expect(m.canStepBack, 'no instruction yet').toBe(false);
    m.step();
    m.poke(0xffdb, 0x42);
    m.poke(0xffda, 0x80);
    m.stepBack();
    expect(m.view.pc).toBe(0);
    expect([...m.view.bytes.slice(0xffda, 0xffdc)]).toEqual([0, 0x41]);
    expect(m.view.registers.r[0]).toBe(0);
  });

  it('there is nothing to step back to after a RESET, a load or a change by hand', () => {
    const m = start(neander);
    for (const change of [m.reset, () => m.load([I.Not, I.Not]), () => m.edit(0x90, 1)]) {
      m.step();
      expect(m.canStepBack).toBe(true);
      change();
      expect(m.canStepBack).toBe(false);
      const { pc } = m.view;
      m.stepBack();
      expect(m.view.pc).toBe(pc);
    }
  });

  it('RESET clears registers and counters but keeps memory and breakpoints', () => {
    const m = start(neander);
    m.toggleBreakpoint(8);
    for (let i = 0; i < 6; i++) m.step();
    m.reset();
    expect(m.view).toMatchObject({ pc: 0, steps: 0, reads: 0, halted: false, instruction: null });
    expect(m.view.registers.accumulator).toBe(0);
    expect(m.view.bytes[0x84]).toBe(0x1e);
    expect(m.breakpoints.has(8)).toBe(true);
    expect(m.program?.id).toBe('neander-sum');
  });

  it('loading an image forgets the sample; loading a sample replaces all memory', () => {
    const m = start(neander);
    m.load(new Uint8Array(256).fill(7));
    expect(m.program).toBeNull();
    expect(m.view.bytes[255]).toBe(7);
    m.loadSample(SAMPLES_BY_MACHINE.neander[0]!);
    expect(m.program?.id).toBe('neander-sum');
    expect(m.view.bytes[255]).toBe(0);
  });

  it('labels the disassembly from the loaded sample only', () => {
    const m = start(cesar);
    expect(m.disassembly(0, 96).some((item) => item.label)).toBe(true);
    m.load([0xf0]);
    expect(m.disassembly(0, 2)).toEqual([
      { addr: 0, text: 'HLT', size: 1, bytes: [0xf0], label: undefined, data: false },
      { addr: 1, text: 'NOP', size: 1, bytes: [0], label: undefined, data: false },
    ]);
  });

  it('poke writes one byte and shows it as the last write', () => {
    const m = start(cesar);
    m.poke(0xffda, 0x41);
    expect(m.view.bytes[0xffda]).toBe(0x41);
    expect(m.view).toMatchObject({ lastWrite: 0xffda, writes: 1 });
  });
});
