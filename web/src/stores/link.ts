import { fromBase64Url, toBase64Url } from './base64url';

const SOURCE = '#p=';
const IMAGE = '#m=';

async function pipe(bytes: Uint8Array<ArrayBuffer>, through: GenericTransformStream) {
  const stream = new Blob([bytes]).stream().pipeThrough(through);
  return new Uint8Array(await new Response(stream).arrayBuffer());
}

async function toHash(prefix: string, bytes: Uint8Array<ArrayBuffer>): Promise<string> {
  return prefix + toBase64Url(await pipe(bytes, new CompressionStream('deflate-raw')));
}

async function fromHash(prefix: string, hash: string): Promise<Uint8Array | null> {
  if (!hash.startsWith(prefix)) return null;
  const packed = fromBase64Url(hash.slice(prefix.length).split('&')[0]!); // settings may follow
  return pipe(packed, new DecompressionStream('deflate-raw'));
}

/**
 * The fragment of a link that holds a program. Browsers never send the fragment
 * to the server, so the program stays between the people who share the link.
 */
export const programToHash = (source: string): Promise<string> =>
  toHash(SOURCE, new TextEncoder().encode(source));

/** The program in a fragment, or null if it has none. Throws when it is damaged. */
export async function programFromHash(hash: string): Promise<string | null> {
  const text = await fromHash(SOURCE, hash);
  return text && new TextDecoder('utf-8', { fatal: true }).decode(text);
}

/** The same for the packed memory image of a machine without an assembler. */
export const imageToHash = (packed: Uint8Array<ArrayBuffer>): Promise<string> =>
  toHash(IMAGE, packed);

export const imageFromHash = (hash: string): Promise<Uint8Array | null> => fromHash(IMAGE, hash);
