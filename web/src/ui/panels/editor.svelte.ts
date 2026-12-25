import { AssemblerError } from '../../assemblers/error';
import { programFromHash, programToHash } from '../../stores/link';
import { readProgram, writeProgram } from '../../stores/program';
import type { Machine as MachineName } from '../../stores/tweaks';

interface Host {
  name: MachineName;
  /** The source text of the program in memory, if it has one. */
  source(): string | undefined;
  /** Assembles a program and loads it. Throws an AssemblerError. */
  open(source: string, from: 'mine' | 'shared'): void;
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
  let linkProblem = $state.raw('');
  let original = '';
  let savedBefore = '';

  function save(source: string): void {
    saved = source;
    writeProgram(host.name, source);
  }

  function start(source: string): void {
    if (saved && saved !== source && !confirm('This will replace "My program". Continue?')) return;
    // From here on it is the student's program, also after a reload.
    if (location.hash) history.replaceState(null, '', location.pathname);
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
    linkProblem = '';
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
      host.open(source, 'mine');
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
    void openLink();
  }

  /** A link that opens this page with the program in memory. */
  async function link(): Promise<string> {
    return location.origin + location.pathname + (await programToHash(host.source() ?? ''));
  }

  /** Loads the program in the address of the page, if there is one. "My program" stays saved. */
  async function openLink(): Promise<void> {
    let source: string | null;
    try {
      source = await programFromHash(location.hash);
    } catch {
      linkProblem = 'This link is damaged. Copy it again.';
      return;
    }
    if (source === null) return;
    try {
      host.open(source, 'shared');
    } catch (e) {
      if (!(e instanceof AssemblerError)) throw e;
      linkProblem = `The program in this link has an error. ${e.message}`;
    }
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
    /** Why the link that opened the page did not work, or ''. */
    get linkProblem() {
      return linkProblem;
    },
    edit: () => start(host.source() ?? ''),
    startNew: () => start(''),
    change,
    cancel,
    assemble,
    openSaved,
    restore,
    link,
    openLink,
    close,
  };
}

export type Editor = ReturnType<typeof createEditor>;
