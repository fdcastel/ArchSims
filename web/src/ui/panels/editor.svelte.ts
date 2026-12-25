import { AssemblerError } from '../../assemblers/error';
import { readProgram, writeProgram } from '../../stores/program';
import type { Machine as MachineName } from '../../stores/tweaks';

interface Host {
  name: MachineName;
  /** The source text of the program in memory, if it has one. */
  source(): string | undefined;
  /** Assembles a program and loads it. Throws an AssemblerError. */
  open(source: string): void;
  pause(): void;
}

/**
 * The state and commands of the program editor in the SOURCE panel.
 *
 * Each machine keeps one program of the student, "My program". It is saved on
 * every change, so what it holds may not assemble yet.
 */
export function createEditor(host: Host) {
  let text = $state.raw<string | null>(null); // null: not editing
  let error = $state.raw<AssemblerError | null>(null);
  let saved = $state.raw('');
  let original = '';
  let savedBefore = '';

  function save(source: string): void {
    saved = source;
    writeProgram(host.name, source);
  }

  function start(source: string): void {
    if (saved && saved !== source && !confirm('This will replace "My program". Continue?')) return;
    host.pause();
    original = source;
    savedBefore = saved;
    text = source;
    error = null;
  }

  function change(source: string): void {
    text = source;
    error = null;
    save(source);
  }

  function close(): void {
    text = null;
    error = null;
  }

  function cancel(): void {
    if (text !== original) {
      if (!confirm('Discard your changes?')) return;
      save(savedBefore);
    }
    close();
  }

  /** Loads the program and closes the editor. On an error, memory stays as it was. */
  function assemble(): void {
    if (text === null) return;
    const source = text;
    try {
      host.open(source);
      save(source);
    } catch (e) {
      if (!(e instanceof AssemblerError)) throw e;
      error = e;
    }
  }

  /** Loads "My program", or shows it in the editor when it does not assemble. */
  function openSaved(): void {
    host.pause();
    original = savedBefore = text = saved;
    assemble();
  }

  /** Brings back the program of the last visit. The server has no storage, so not before mount. */
  function restore(): void {
    saved = readProgram(host.name);
    if (saved) openSaved();
  }

  return {
    get text() {
      return text;
    },
    get error() {
      return error;
    },
    get saved() {
      return saved;
    },
    edit: () => start(host.source() ?? ''),
    startNew: () => start(''),
    change,
    cancel,
    assemble,
    openSaved,
    restore,
    close,
  };
}

export type Editor = ReturnType<typeof createEditor>;
