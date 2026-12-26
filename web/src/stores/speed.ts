/** The speeds of RUN, in instructions per second. 0 means as fast as possible. */
export const SPEEDS = [1, 10, 100, 0];
export const DEFAULT_SPEED = 10;

const nameOf = (speed: number): string => (speed === 0 ? 'max' : String(speed));

/** What a link to a program ends with, so that it opens at this speed. */
export const speedToHash = (speed: number): string =>
  speed === DEFAULT_SPEED ? '' : `&speed=${nameOf(speed)}`;

/** The speed in the fragment of a link. The default when it has none that exists. */
export function speedFromHash(hash: string): number {
  const name = new URLSearchParams(hash.slice(1)).get('speed');
  return SPEEDS.find((speed) => nameOf(speed) === name) ?? DEFAULT_SPEED;
}
