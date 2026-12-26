# The oracle: what the original simulators do

ArchSims should behave as the original simulators in [legacy/](../legacy/) do. This folder makes that testable: `generate.mjs` compiles the original CPU and assembler code, runs it on thousands of cases, and records the results in `vectors/`. The F# and TypeScript tests replay every case.

The original procedures are used unchanged. `harness/` holds only the small programs around them.

## Recording again

Needed only after changing `generate.mjs` or `harness/`. Install [Free Pascal](https://www.freepascal.org/) 3.2 and Node, then:

```
node oracle/generate.mjs
```

Set `FPC` to the compiler's path if `fpc` is not in the `PATH`. The cases are the same on every run, and CI checks that the recorded files match.

## Record format

One case per line. Numbers are hexadecimal, except the last counts. `-` means empty.

```
steps registers flags memory > registers flags changes accesses steps size text
```

- **steps**: the most instructions to run, and then how many ran. A run ends early at `HLT`.
- **registers**: Neander and Ahmes `AC,PC`; Ramses `A,B,X,hidden,PC`; Cesar `R0,…,R7`.
- **flags**: the letters of the flags that are set. `H` in the result means that the program halted.
- **memory**: `address=bytes;` for each block. Everything else is zero.
- **changes**: `address=byte;` for each cell that ended different.
- **accesses**: memory reads plus writes, as the original counted them.
- **size** and **text**: the length in bytes and the disassembly of the first instruction. A size of 0 means not recorded: the Cesar disassembler looks 8 bytes ahead, past the end of memory.

In `*-assembler.txt` each line is `source > bytes`, or `ERROR`. Cesar sources start with their address, and `A300` there means "the address 300", as a label does in ArchSims. The `.mem` files were saved by the original code; cell *i* holds `i * 7 + 3` (Cesar: `i * 7 + (i >> 8)`), modulo 256.

## Where ArchSims differs on purpose

- **Cesar `ASR` and `ASL`**: the original computes the overflow flag from an inverted sign. ArchSims uses V = N xor C, as `ROR` and `ROL` do.
- **Undefined opcodes** run the same, but ArchSims shows them as `NOP` or `?` where the original shows nothing.
- **Illegal `JMP R1` and `JSR R1, R2`** do nothing in both; ArchSims shows the operand as `?`.
- **Cesar branches with a number outside -128..255**, as `BR 256`, are an error in ArchSims. The original does not check them.
- **Ramses jumps with `#`** run the same, but the original puts the `#` at a fixed column, and shows `JMP #122` as `JMP 12#2`.
- **Ahmes `A8` to `AF`** are `JZ` in both; the original shows `JZ?`.
- **Cesar `.mem` files**: the original saves 65535 of the 65536 bytes, and so loses the last position of the display. ArchSims saves all of them, and the web version loads both.
