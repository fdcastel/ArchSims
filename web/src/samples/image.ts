/** A memory of 256 bytes: the code from address 0, and the data where `data` says. */
export function memoryImage(code: number[], data: Record<number, number>) {
  const bytes = new Uint8Array(256);
  bytes.set(code);
  for (const [address, value] of Object.entries(data)) bytes[Number(address)] = value;
  return { bytes, data: Object.keys(data).map(Number) };
}
