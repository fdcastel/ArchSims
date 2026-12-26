import { SvelteSet } from 'svelte/reactivity';
import { LONGEST_INSTRUCTION, programFromSource } from '../../assemblers/program';
import type { AssembledProgram } from '../../assemblers/ramses';
import { createDebugger, debuggerStep } from '../../core/debugger';
import { memoryResetCounters, memoryWriteByte, type Memory } from '../../core/memory';
import { SAMPLES_BY_MACHINE, defaultSampleFor, type Sample } from '../../samples';
import { DEFAULT_SPEED, speedFromHash, speedToHash } from '../../stores/speed';
import { createTweaksStore, type Machine as MachineName } from '../../stores/tweaks';
import { createByteProgram } from './byte-program.svelte';
import { createEditor } from './editor.svelte';
import { createHistory } from './history';
import type { DisasmItem } from './types';

const STEPS_PER_FRAME = 2000;
/** How far STEP BACK goes. */
const HISTORY_LENGTH = 10_000;

/** The id of the student's own program, next to the ids of the samples. */
export const MY_PROGRAM = 'mine';

interface Cpu {
  registers: { flags: { halted: boolean } };
  memory: Memory;
}

/** What a front panel needs to know about one CPU. */
export interface MachineSpec<C extends Cpu> {
  name: MachineName;
  cpu: C;
  step(cpu: C): void;
  resetRegisters(registers: C['registers']): void;
  programCounter(registers: C['registers']): number;
  disassemble(bytes: ArrayLike<number>): { text: string; size: number };
  /** Only the machines that have an assembler get a program editor. */
  assemble?(source: string): AssembledProgram;
}

export interface ExecutedInstruction {
  address: number;
  size: number;
  text: string;
}

/**
 * The state and commands behind a front panel, shared by the four machines.
 *
 * The CPU core changes its registers and memory in place, which Svelte cannot
 * see. Every command here ends by bumping `version`, and `view` is rebuilt from
 * the CPU when that happens, so panels must read the CPU only through `view`.
 */
export function createMachine<C extends Cpu>(spec: MachineSpec<C>) {
  const { name, cpu } = spec;
  const { memory } = cpu;

  let version = $state(0);
  let running = $state(false);
  let speed = $state(DEFAULT_SPEED); // one of SPEEDS
  let program = $state.raw<Sample | null>(null); // null: memory did not come from a sample
  const breakpoints = new SvelteSet<number>();
  // Addresses marked as data. The CPU does not care; the panels show them differently.
  const data = new SvelteSet<number>();
  // Memory as it was loaded, with the changes by hand but not those of the program.
  let image = memory.data.slice();

  let instruction: ExecutedInstruction | null = null;
  let flagsBefore: Record<string, boolean> | null = null; // before that instruction
  let cancelTimer: (() => void) | null = null;

  const history = createHistory<{
    steps: number;
    instruction: ExecutedInstruction | null;
    flagsBefore: Record<string, boolean> | null;
  }>(cpu, HISTORY_LENGTH);
  /** Changes the CPU or its memory in a way that STEP BACK can undo. */
  const record = (change: () => void): void =>
    history.record({ steps: debug.instructionCount, instruction, flagsBefore }, change);

  const programCounter = (): number => spec.programCounter(cpu.registers);

  const debug = createDebugger(programCounter, () => {
    const address = programCounter();
    const bytes = Array.from(
      { length: LONGEST_INSTRUCTION },
      (_, i) => memory.data[(address + i) % memory.data.length] ?? 0,
    );
    record(() => {
      instruction = { address, ...spec.disassemble(bytes) };
      memory.lastRead = null;
      memory.lastWrite = null;
      flagsBefore = { ...cpu.registers.flags };
      spec.step(cpu);
    });
    return cpu.registers.flags.halted;
  });
  debug.breakpoints = breakpoints;

  const view = $derived.by(() => {
    void version;
    const { lastRead, lastWrite } = memory;
    const readFromInstruction =
      lastRead !== null &&
      instruction !== null &&
      lastRead >= instruction.address &&
      lastRead < instruction.address + instruction.size;
    return {
      registers: structuredClone(cpu.registers) as C['registers'],
      bytes: memory.data.slice(),
      pc: programCounter(),
      halted: cpu.registers.flags.halted,
      steps: debug.instructionCount,
      reads: memory.readCount,
      writes: memory.writeCount,
      /** The instruction executed last, or null before the first one. */
      instruction,
      /** Data address the last instruction read, if it did not write. */
      lastRead: lastWrite !== null || readFromInstruction ? null : lastRead,
      lastWrite,
    };
  });

  /** A flag, and whether the last instruction changed it. */
  function flag(flagName: Extract<keyof C['registers']['flags'], string>): {
    on: boolean;
    changed: boolean;
  } {
    const on = (view.registers.flags as Record<string, boolean>)[flagName]!;
    return { on, changed: flagsBefore !== null && flagsBefore[flagName] !== on };
  }

  const labelAt = $derived.by(() => {
    const labels = new Map<number, string>();
    for (const [label, address] of program?.labels ?? []) {
      if (!labels.has(address)) labels.set(address, label);
    }
    return labels;
  });

  function execute(count: number): void {
    for (let i = 0; i < count; i += 1) {
      debuggerStep(debug);
      if (debug.lastStop !== 'none') {
        pause();
        break;
      }
    }
    version += 1;
  }

  function step(): void {
    if (!running && !cpu.registers.flags.halted) execute(1);
  }

  const canStepBack = $derived.by(() => {
    void version;
    return !running && debug.instructionCount > 0 && history.size > 0;
  });

  /** Undoes the last instruction, and the keys pressed after it. */
  function stepBack(): void {
    if (!canStepBack) return;
    const { instructionCount } = debug;
    while (history.size > 0 && debug.instructionCount === instructionCount) {
      ({ steps: debug.instructionCount, instruction, flagsBefore } = history.undo());
    }
    version += 1;
  }

  function run(): void {
    if (cpu.registers.flags.halted) return;
    pause();
    running = true;
    if (speed > 0) {
      const timer = setInterval(() => execute(1), 1000 / speed);
      cancelTimer = () => clearInterval(timer);
    } else {
      let frame = 0;
      const nextFrame = (): void => {
        frame = requestAnimationFrame(nextFrame);
        execute(STEPS_PER_FRAME);
      };
      frame = requestAnimationFrame(nextFrame);
      cancelTimer = () => cancelAnimationFrame(frame);
    }
  }

  function pause(): void {
    cancelTimer?.();
    cancelTimer = null;
    running = false;
  }

  function setSpeed(value: number): void {
    speed = value;
    if (running) run();
  }

  /** Back to the start of the program. Memory stays as the program left it. */
  function reset(): void {
    pause();
    spec.resetRegisters(cpu.registers);
    memoryResetCounters(memory);
    debug.instructionCount = 0;
    instruction = null;
    flagsBefore = null;
    history.clear();
    version += 1;
  }

  function load(bytes: ArrayLike<number>, sample: Sample | null = null): void {
    own.close();
    memory.data.fill(0);
    memory.data.set(bytes);
    image = memory.data.slice();
    program = sample;
    data.clear();
    for (const address of sample?.data ?? []) data.add(address);
    reset();
    if (sample?.id === 'shared') setSpeed(speedFromHash(location.hash));
  }

  const loadSample = (sample: Sample): void => load(sample.bytes, sample);

  /** An empty memory, to write a program by hand. */
  function clear(): void {
    breakpoints.clear();
    load([]);
  }

  const ownProgram = (id: 'mine' | 'shared', bytes: Uint8Array) => ({
    id,
    name: id === MY_PROGRAM ? 'My program' : 'Shared program',
    description: '',
    machine: name,
    bytes,
  });

  function loadSource(sourceText: string, id: 'mine' | 'shared'): void {
    const assembled = programFromSource(sourceText, spec.assemble!, spec.disassemble);
    breakpoints.clear(); // The addresses may have changed.
    load(assembled.bytes, { ...ownProgram(id, assembled.bytes), ...assembled });
  }

  const editor = spec.assemble
    ? createEditor({ name, source: () => program?.sourceText, open: loadSource, pause })
    : null;

  const byteProgram = editor
    ? null
    : createByteProgram({
        name,
        size: memory.data.length,
        image: () => ({ bytes: image, data }),
        isMine: () => program?.id === MY_PROGRAM,
        makeMine: () => {
          program = ownProgram(MY_PROGRAM, image);
        },
        open: (saved, id) => {
          breakpoints.clear();
          load(saved.bytes, { ...ownProgram(id, saved.bytes), data: [...saved.data] });
        },
      });

  /** What keeps and shares the student's own program: every machine has one of the two. */
  const own = (editor ?? byteProgram)!;

  /** A link that opens the program in memory, at the speed chosen now. */
  const link = async (): Promise<string> => (await own.link()) + speedToHash(speed);

  /** Writes a byte the way a device would, such as the Cesar keyboard. */
  function poke(address: number, value: number): void {
    record(() => {
      memory.lastRead = null;
      memoryWriteByte(memory, address, value);
    });
    version += 1;
  }

  /** Changes a byte by hand. The program did not do it, so it does not count as a write. */
  function edit(address: number, value: number): void {
    if (byteProgram && !byteProgram.edit()) return;
    pause();
    memory.data[address] = value;
    image[address] = value;
    byteProgram?.save();
    history.clear();
    version += 1;
  }

  function toggleBreakpoint(address: number): void {
    if (!breakpoints.delete(address)) breakpoints.add(address);
  }

  /** Marks the bytes between two addresses, in any order, as data or as code. */
  function markData(from: number, to: number, isData: boolean): void {
    for (let addr = Math.min(from, to); addr <= Math.max(from, to); addr += 1) {
      if (isData) data.add(addr);
      else data.delete(addr);
    }
    if (program?.id === MY_PROGRAM) byteProgram?.save();
  }

  function disassembly(from: number, to: number): DisasmItem[] {
    const { bytes } = view;
    const items: DisasmItem[] = [];
    for (let addr = from; addr < Math.min(to, bytes.length);) {
      const isData = data.has(addr);
      const { text, size } = isData
        ? { text: `DATA ${bytes[addr]}`, size: 1 }
        : spec.disassemble(bytes.subarray(addr, addr + LONGEST_INSTRUCTION));
      if (size === 0) break;
      items.push({
        addr,
        text,
        size,
        bytes: Array.from(bytes.subarray(addr, addr + size)),
        label: labelAt.get(addr),
        data: isData,
      });
      addr += size;
    }
    return items;
  }

  loadSample(defaultSampleFor(name));

  return {
    name,
    samples: SAMPLES_BY_MACHINE[name],
    tweaks: createTweaksStore(name),
    breakpoints: breakpoints as ReadonlySet<number>,
    data: data as ReadonlySet<number>,
    editor,
    byteProgram,
    own,
    link,
    get view() {
      return view;
    },
    flag,
    get running() {
      return running;
    },
    get speed() {
      return speed;
    },
    get program() {
      return program;
    },
    step,
    stepBack,
    get canStepBack() {
      return canStepBack;
    },
    run,
    pause,
    setSpeed,
    reset,
    load,
    clear,
    loadSample,
    poke,
    edit,
    toggleBreakpoint,
    markData,
    disassembly,
  };
}

export type Machine<C extends Cpu = Cpu> = ReturnType<typeof createMachine<C>>;
