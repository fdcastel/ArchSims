import type { Machine } from './tweaks';

/** The student's own program: one per machine, kept in the browser. */
export const programStorageKey = (machine: Machine): string => `${machine}.program`;

/** The saved source text, or '' when there is none. */
export function readProgram(machine: Machine): string {
  try {
    return localStorage.getItem(programStorageKey(machine)) ?? '';
  } catch {
    return ''; // storage disabled
  }
}

export function writeProgram(machine: Machine, source: string): void {
  try {
    if (source) localStorage.setItem(programStorageKey(machine), source);
    else localStorage.removeItem(programStorageKey(machine));
  } catch {
    // storage disabled or full: the program lasts until the page closes
  }
}
