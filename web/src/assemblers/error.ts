/** An error in the source text. The message starts with the line, counted from 1. */
export class AssemblerError extends Error {
  constructor(
    readonly line: number,
    problem: string,
  ) {
    super(`Line ${line}: ${problem}`);
    this.name = 'AssemblerError';
  }
}
