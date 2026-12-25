/** A program in machine code: every byte of memory, and which addresses are data. */
export interface MemoryImage {
  bytes: Uint8Array;
  data: Iterable<number>;
}

/** The bytes, followed by one bit for each of them that tells if it is data. */
export function packImage({ bytes, data }: MemoryImage): Uint8Array<ArrayBuffer> {
  const packed = new Uint8Array(bytes.length + bytes.length / 8);
  packed.set(bytes);
  for (const address of data) packed[bytes.length + (address >> 3)]! |= 1 << (address & 7);
  return packed;
}

/** Throws when it is not an image of a memory with `size` bytes. */
export function unpackImage(packed: Uint8Array, size: number): MemoryImage {
  if (packed.length !== size + size / 8) throw new Error('This is not an image of this memory.');
  const bytes = packed.slice(0, size);
  const data = Array.from(bytes.keys()).filter(
    (address) => packed[size + (address >> 3)]! & (1 << (address & 7)),
  );
  return { bytes, data };
}
