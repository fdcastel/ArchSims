const PREFIX = '#p=';

async function pipe(bytes: Uint8Array<ArrayBuffer>, through: GenericTransformStream) {
  const stream = new Blob([bytes]).stream().pipeThrough(through);
  return new Uint8Array(await new Response(stream).arrayBuffer());
}

/**
 * The fragment of a link that holds a program. Browsers never send the fragment
 * to the server, so the program stays between the people who share the link.
 */
export async function programToHash(source: string): Promise<string> {
  const text = new TextEncoder().encode(source);
  const packed = await pipe(text, new CompressionStream('deflate-raw'));
  const base64 = btoa(Array.from(packed, (byte) => String.fromCharCode(byte)).join(''));
  return PREFIX + base64.replaceAll('+', '-').replaceAll('/', '_').replace(/=+$/, '');
}

/** The program in a fragment, or null if it has none. Throws when it is damaged. */
export async function programFromHash(hash: string): Promise<string | null> {
  if (!hash.startsWith(PREFIX)) return null;
  const base64 = hash.slice(PREFIX.length).replaceAll('-', '+').replaceAll('_', '/');
  const packed = Uint8Array.from(atob(base64), (c) => c.charCodeAt(0));
  const text = await pipe(packed, new DecompressionStream('deflate-raw'));
  return new TextDecoder('utf-8', { fatal: true }).decode(text);
}
