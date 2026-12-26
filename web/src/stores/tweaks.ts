import { writable, type Writable } from 'svelte/store';

const PALETTES = ['amber', 'green'] as const;
const BASES = ['hex', 'dec'] as const;

export type Palette = (typeof PALETTES)[number];
export type Base = (typeof BASES)[number];

export interface Tweaks {
  palette: Palette;
  base: Base;
  showAnnotations: boolean;
}

export const MACHINE_ORDER = ['neander', 'ahmes', 'ramses', 'cesar'] as const;
export type Machine = (typeof MACHINE_ORDER)[number];

export const TWEAKS_DEFAULTS: Tweaks = {
  palette: 'green',
  base: 'hex',
  showAnnotations: true,
};

export const tweaksStorageKey = (machine: Machine): string => `${machine}.tweaks`;

function readFromStorage(machine: Machine): Tweaks | null {
  if (typeof localStorage === 'undefined') return null;
  try {
    const raw = localStorage.getItem(tweaksStorageKey(machine));
    if (!raw) return null;
    const stored = JSON.parse(raw) as Partial<Record<keyof Tweaks, unknown>>;
    // A value saved by an older version may no longer exist (the `paper` palette).
    return {
      palette: PALETTES.find((p) => p === stored.palette) ?? TWEAKS_DEFAULTS.palette,
      base: BASES.find((b) => b === stored.base) ?? TWEAKS_DEFAULTS.base,
      showAnnotations:
        typeof stored.showAnnotations === 'boolean'
          ? stored.showAnnotations
          : TWEAKS_DEFAULTS.showAnnotations,
    };
  } catch {
    return null;
  }
}

function writeToStorage(machine: Machine, value: Tweaks): void {
  if (typeof localStorage === 'undefined') return;
  try {
    localStorage.setItem(tweaksStorageKey(machine), JSON.stringify(value));
  } catch {
    // storage disabled / quota exceeded — silently drop the persist
  }
}

export interface TweaksStore extends Writable<Tweaks> {
  patch(partial: Partial<Tweaks>): void;
  reset(): void;
}

export function createTweaksStore(machine: Machine): TweaksStore {
  const initial = readFromStorage(machine) ?? { ...TWEAKS_DEFAULTS };
  const inner = writable<Tweaks>(initial);

  inner.subscribe((value) => writeToStorage(machine, value));

  return {
    subscribe: inner.subscribe,
    set: inner.set,
    update: inner.update,
    patch(partial) {
      inner.update((cur) => ({ ...cur, ...partial }));
    },
    reset() {
      inner.set({ ...TWEAKS_DEFAULTS });
    },
  };
}
