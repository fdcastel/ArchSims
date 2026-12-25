import { fromBase64Url, toBase64Url } from '../../stores/base64url';
import { packImage, unpackImage, type MemoryImage } from '../../stores/image';
import { imageFromHash, imageToHash } from '../../stores/link';
import { readProgram, writeProgram } from '../../stores/program';
import type { Machine as MachineName } from '../../stores/tweaks';

interface Host {
  name: MachineName;
  size: number;
  /** The program as loaded and edited, without what running it changed in memory. */
  image(): MemoryImage;
  /** Whether the program in memory is "My program". */
  isMine(): boolean;
  /** Makes the program in memory "My program", without a reset. */
  makeMine(): void;
  open(image: MemoryImage, from: 'mine' | 'shared'): void;
}

/**
 * "My program" on the machines without an assembler, where the student writes
 * the bytes in memory by hand. It is saved on every change.
 */
export function createByteProgram(host: Host) {
  let saved = $state.raw('');
  let linkProblem = $state.raw('');

  const current = (): string => toBase64Url(packImage(host.image()));

  function save(): void {
    saved = current();
    writeProgram(host.name, saved);
  }

  /** Call before a change. False when the student wants to keep the saved program. */
  function edit(): boolean {
    if (host.isMine()) return true;
    if (saved && saved !== current() && !confirm('This will replace "My program". Continue?')) {
      return false;
    }
    // From here on it is the student's program, also after a reload.
    if (location.hash) history.replaceState(null, '', location.pathname);
    linkProblem = '';
    host.makeMine();
    return true;
  }

  const openSaved = (): void => host.open(unpackImage(fromBase64Url(saved), host.size), 'mine');

  /** Brings back the program of the last visit. The server has no storage, so not before mount. */
  function restore(): void {
    saved = readProgram(host.name);
    try {
      if (saved) openSaved();
    } catch {
      saved = ''; // not something that this page wrote
    }
    void openLink();
  }

  /** A link that opens this page with the program in memory. */
  async function link(): Promise<string> {
    return location.origin + location.pathname + (await imageToHash(packImage(host.image())));
  }

  /** Loads the program in the address of the page, if there is one. "My program" stays saved. */
  async function openLink(): Promise<void> {
    try {
      const packed = await imageFromHash(location.hash);
      if (packed) host.open(unpackImage(packed, host.size), 'shared');
    } catch {
      linkProblem = 'This link is damaged. Copy it again.';
    }
  }

  return {
    get saved() {
      return saved;
    },
    /** Why the link that opened the page did not work, or ''. */
    get linkProblem() {
      return linkProblem;
    },
    edit,
    save,
    openSaved,
    restore,
    link,
    openLink,
    close: () => {
      linkProblem = '';
    },
  };
}
