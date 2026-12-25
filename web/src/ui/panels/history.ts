import type { Memory } from '../../core/memory';

interface Cpu {
  registers: object;
  memory: Memory;
}

/**
 * Copies plain objects, arrays and typed arrays. `structuredClone` is too slow:
 * at MAX speed there are 2,000 copies in each frame.
 */
function copy<T>(value: T): T {
  if (typeof value !== 'object' || value === null) return value;
  if (ArrayBuffer.isView(value)) return (value as unknown as Uint8Array).slice() as T;
  if (Array.isArray(value)) return value.map(copy) as T;
  const result = {} as T;
  for (const key in value) result[key] = copy(value[key]);
  return result;
}

/**
 * Remembers what the last changes to a CPU replaced, to undo them. `Kept` is
 * what the caller wants back with each one.
 *
 * An instruction writes one byte or one word, and the memory tells only where.
 * The old bytes come from a second copy of the memory.
 */
export function createHistory<Kept>(cpu: Cpu, limit: number) {
  const { memory } = cpu;
  const { length } = memory.data;
  let before = memory.data.slice();
  let entries: ReturnType<typeof snapshot>[] = []; // a ring: number n is at n % limit
  let first = 0;
  let next = 0;

  const snapshot = (kept: Kept) => ({
    kept,
    registers: copy(cpu.registers),
    memory: { ...memory },
    written: [] as { address: number; old: number }[],
  });

  function clear(): void {
    before = memory.data.slice();
    entries = [];
    first = next = 0;
  }

  /** Runs `change`, which must leave in `memory.lastWrite` where it wrote, or null. */
  function record(kept: Kept, change: () => void): void {
    const entry = snapshot(kept);
    change();
    if (memory.lastWrite !== null) {
      for (const address of [memory.lastWrite, (memory.lastWrite + 1) % length]) {
        entry.written.push({ address, old: before[address]! });
        before[address] = memory.data[address]!;
      }
    }
    entries[next % limit] = entry;
    next += 1;
    first = Math.max(first, next - limit);
  }

  /** Undoes the last change. There must be one. */
  function undo(): Kept {
    next -= 1;
    const { kept, registers, memory: counters, written } = entries[next % limit]!;
    cpu.registers = registers;
    Object.assign(memory, counters); // `data` is the same array
    for (const { address, old } of written) before[address] = memory.data[address] = old;
    return kept;
  }

  return {
    clear,
    record,
    undo,
    get size() {
      return next - first;
    },
  };
}
