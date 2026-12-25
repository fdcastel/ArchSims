import { AssemblerError } from '../../assemblers/error';

interface Host {
  /** The source text of the program in memory, if it has one. */
  source(): string | undefined;
  /** Assembles a program and loads it. Throws an AssemblerError. */
  open(source: string): void;
  pause(): void;
}

/** The state and commands of the program editor in the SOURCE panel. */
export function createEditor(host: Host) {
  let text = $state.raw<string | null>(null); // null: not editing
  let error = $state.raw<AssemblerError | null>(null);
  let original = '';

  function start(source: string): void {
    host.pause();
    original = source;
    text = source;
    error = null;
  }

  function change(source: string): void {
    text = source;
    error = null;
  }

  function close(): void {
    text = null;
    error = null;
  }

  function cancel(): void {
    if (text === original || confirm('Discard your changes?')) close();
  }

  /** Loads the program and closes the editor. On an error, memory stays as it was. */
  function assemble(): void {
    if (text === null) return;
    try {
      host.open(text);
    } catch (e) {
      if (!(e instanceof AssemblerError)) throw e;
      error = e;
    }
  }

  return {
    get text() {
      return text;
    },
    get error() {
      return error;
    },
    edit: () => start(host.source() ?? ''),
    startNew: () => start(''),
    change,
    cancel,
    assemble,
    close,
  };
}

export type Editor = ReturnType<typeof createEditor>;
