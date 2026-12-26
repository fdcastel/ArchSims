# Cesar — Architecture Manual

## 1. Overview

Cesar is the most complex of the UFRGS teaching machines: a 16-bit computer with eight registers, eight addressing modes, a two-operand instruction set, status flags with overflow, a call/return mechanism backed by a real stack, and memory-mapped keyboard/display areas. Its design is a pared-down PDP-11 — enough detail to teach "real" assembly without the weight of a production ISA.

Highlights:

- 16-bit word; 64 KiB (65 536 bytes) of byte-addressable memory; **big-endian** word storage.
- Eight general-purpose 16-bit registers `R0`..`R7`; `R7` **is** the Program Counter; `R6` is the Stack Pointer by convention (used by `JSR`/`RTS`).
- Eight addressing modes, uniform across instructions (including against `R7`, which gives you "immediate" and "absolute" for free).
- Flags `N`, `Z`, `V`, `C` plus a `Halted` bit.
- Memory-mapped I/O: the top 38 bytes of memory (0xFFDA..0xFFFF) are accessed at **byte** granularity; the keyboard is mapped at 0xFFDA..0xFFDB, the display starts at 0xFFDC.

Source of truth: [fs/ArchSims.Core/Cesar.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Core/Cesar.fs), [fs/ArchSims.Core/Memory.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Core/Memory.fs), [fs/ArchSims.Assemblers/CesarAssembler.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Assemblers/CesarAssembler.fs). The web version runs their TypeScript ports, [web/src/core/cesar.ts](https://github.com/fdcastel/ArchSims/blob/master/web/src/core/cesar.ts) and [web/src/assemblers/cesar.ts](https://github.com/fdcastel/ArchSims/blob/master/web/src/assemblers/cesar.ts).

## 2. Programmer's Model

### 2.1 Registers

| Register | Width   | Conventional role                    |
| -------- | ------- | ------------------------------------ |
| `R0`..`R5` | 16 bits | General-purpose                    |
| `R6`     | 16 bits | Stack Pointer (used by `JSR`/`RTS`)  |
| `R7`     | 16 bits | Program Counter                      |

`R7` is the PC *literally* — it is read and written through the normal register mechanism, and every addressing-mode combination that acts on `R7` has a programmer-visible meaning (see §4.2).

All registers are zero after reset. The 16-bit word is stored in memory **big-endian** (`MemoryReadWordBigEndian` / `MemoryWriteWordBigEndian` in [Memory.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Core/Memory.fs)).

### 2.2 Flags

| Flag       | Bit mask | Meaning                                              |
| ---------- | -------- | ---------------------------------------------------- |
| `Negative` | 0b1000   | Result's top bit (result > 0x7FFF)                   |
| `Zero`     | 0b0100   | Result = 0                                           |
| `Overflow` | 0b0010   | Signed arithmetic overflow                           |
| `Carry`    | 0b0001   | Unsigned arithmetic overflow (for `SUB`/`CMP`/`DEC`/`NEG`, borrow; `SBC` is the exception, see §3.6) |

Also: `Halted` — set by `HLT`, cleared by every subsequent instruction (see §5.5). The initial state has `Z = true`, all others `false`.

`CCC` and `SCC` expose the flags directly by letting the programmer choose which bits to clear or set — the low four bits of the opcode select flags by the same mask shown above.

### 2.3 Instruction Register (IR)

Unlike Ramses, the Cesar IR stores the *entire* encoded instruction, including any extra bytes consumed during decoding of addressing modes against `R7` (immediate operands, absolute addresses, indexing offsets). It is a `byte array` of length 1..6. One exception: for an immediate operand (`(R7)+`) the two extra bytes hold the **address** of the immediate word, not its value.

It also stores the decoded `SourceOperand` and `TargetOperand` as an `Operand` union:

- `NoOp` — not present,
- `Reg r` — the value lives in register `r`,
- `Addr a` — the value lives at memory address `a`.

This is programmer-visible via the CLI and should be surfaced in any UI: it captures "what this instruction is actually going to touch" in a single structure.

### 2.4 Memory layout

```
0x0000  ┌───────────────────────────┐
        │                           │
        │   Program + data + stack  │   Word-addressable (big-endian)
        │                           │
0xFFD9  ├───────────────────────────┤
0xFFDA  │  Keyboard (byte mapped)   │   2 bytes
0xFFDC  │  Display  (byte mapped)   │   36 bytes (0xFFDC..0xFFFF)
0xFFFF  └───────────────────────────┘
```

Addresses < 0xFFDA: reads and writes are 16-bit word operations (the low address byte and the next byte together form one word; the stack and the operand words of an instruction are always words, and one at 0xFFFF continues at 0x0000). Addresses ≥ 0xFFDA: reads and writes degrade to 8-bit byte operations — Cesar zero-extends on read and truncates on write (`readValueFromOperand` and `writeValueToOperand` in [Cesar.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Core/Cesar.fs)).

UI implication: the display area is 36 bytes of ASCII; drawing them as a fixed 36-character strip (or 6×6 / 4×9 grid) gives you a working "screen" that Cesar programs can print to with a single `MOV`.

The web version shows the 95 printable characters of ASCII: the space (32) and the codes 33 to 126. These are the digits, the uppercase and the lowercase letters, and:

```
! " # $ % & ' ( ) * + , - . / : ; < = > ? @ [ \ ] ^ _ ` { | } ~
```

Any other value appears as a dot (`·`): the control codes (0 to 31, and 127), and everything from 128 up, so there are no accented letters. Control codes do nothing else: writing 10 does not start a new line. Each position is an address, and the program chooses where each character goes.

The ASCII box of the KEYBOARD panel sends any of these characters. For a key without a character, such as Enter (`0D`), use the HEX box.

The two keyboard bytes work as in the original simulator:

- `0xFFDA` (65498) is the status. Bit 7 is set when a key is waiting.
- `0xFFDB` (65499) is the code of the key.

The program waits for bit 7, reads the key, and clears the status to accept the next one. A key typed while bit 7 is set is refused: the original beeps, the web panel shows `BUSY`. The original also ignores keys while the program is stopped. The web panel accepts them, so that you can step through a program that reads the keyboard.

```asm
:wait
    MOV 65498, R0       ; status
    AND #128, R0        ; is a key waiting?
    BEQ :wait
    MOV 65499, R1       ; the key
    CLR 65498           ; ready for the next key
```

`R6` (stack pointer) is initialized to 0 after reset, which means the first `JSR` decrements it to 0xFFFE and pushes the link register over the last two bytes of the display area. Real programs normally start with `MOV #something, R6` to set the stack.

## 3. Instruction Set

Instructions are grouped by the high nibble of the first opcode byte. Within a group, the low nibble (for the one-operand and branch groups) or the lower byte (for two-operand instructions) select sub-operations or operands.

| High nibble | Group                   | Mnemonics                                                   |
| ----------- | ----------------------- | ----------------------------------------------------------- |
| `0x0`       | NOP                     | `NOP`                                                       |
| `0x1`       | Clear flags             | `CCC [NZVC]`                                                |
| `0x2`       | Set flags               | `SCC [NZVC]`                                                |
| `0x3`       | Conditional branches    | `BR`, `BNE`, `BEQ`, `BPL`, `BMI`, `BVC`, `BVS`, `BCC`, `BCS`, `BGE`, `BLT`, `BGT`, `BLE`, `BHI`, `BLS` |
| `0x4`       | Jump                    | `JMP`                                                       |
| `0x5`       | Subtract-and-branch     | `SOB`                                                       |
| `0x6`       | Subroutine call         | `JSR`                                                       |
| `0x7`       | Subroutine return       | `RTS`                                                       |
| `0x8`       | One-operand ALU         | `CLR`, `NOT`, `INC`, `DEC`, `NEG`, `TST`, `ROR`, `ROL`, `ASR`, `ASL`, `ADC`, `SBC` |
| `0x9`       | `MOV`                   | `MOV src, dst`                                              |
| `0xA`..`0xE`| Two-operand ALU         | `ADD`, `SUB`, `CMP`, `AND`, `OR`                            |
| `0xF`       | Halt                    | `HLT`                                                       |

### 3.1 Encoding

- **No-operand** (`NOP`, `RTS`, `HLT`): one byte. `RTS` embeds a register number in its low three bits (the link register, which holds the return address).
- **Flag ops** (`CCC`, `SCC`): one byte; the low four bits are a flag mask.
- **Branches**: two bytes. Byte 0 = opcode, byte 1 = 8-bit signed displacement relative to the address *after* the branch.
- **`SOB`**: two bytes. Low three bits of byte 0 select the register; byte 1 = 8-bit signed displacement, which is **subtracted**: a positive one branches backward. From the next instruction, `SOB` reaches 127 bytes back and 128 ahead, and the assembler refuses a label or a number beyond that.
- **One-operand** (`JMP`, `JSR`, `CLR` group): two bytes plus 0..2 extra bytes of immediate/absolute data, depending on the target's addressing mode. `JSR` also has the link register in the low three bits of byte 0. Layout:

    ```
    byte 0: i i i i i i i i   (opcode)
    byte 1: 0 0 m m m r r r   (target mode, target register)
    ```

- **Two-operand** (`MOV`, `ADD`, `SUB`, `CMP`, `AND`, `OR`): two bytes plus up to 4 extra bytes:

    ```
    byte 0: i i i i M M M R   (opcode + source mode + top bit of source register)
    byte 1: R R m m m r r r   (rest of source register, target mode, target register)
    ```

    `EncodeInstructionOneOperand` and `EncodeInstructionTwoOperand` in [Cesar.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Core/Cesar.fs) are the canonical encoders; use them rather than reconstructing the layout by hand.

### 3.2 Branch semantics

All 14 conditional branches (`BNE`..`BLS`) plus the unconditional `BR` use a **signed 8-bit displacement**, giving a range of −128..+127 bytes from the *next* instruction. The assembler enforces this range for labels: `Line N: label out of reach of the branch: Loop`, where `N` is the line of the branch.

Condition decoding (`Execute` in [Cesar.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Core/Cesar.fs)):

| Mnemonic | Condition                   | Meaning (source-level)           |
| -------- | --------------------------- | -------------------------------- |
| `BR`     | always                      | unconditional                    |
| `BNE`/`BEQ` | `Z` clear / set           | not equal / equal                |
| `BPL`/`BMI` | `N` clear / set           | positive / minus                 |
| `BVC`/`BVS` | `V` clear / set           | signed overflow clear / set      |
| `BCC`/`BCS` | `C` clear / set           | unsigned: no carry / carry       |
| `BGE`/`BLT` | `N = V` / `N ≠ V`         | signed ≥ / <                     |
| `BGT`/`BLE` | `(N = V) ∧ ¬Z` / `(N ≠ V) ∨ Z` | signed > / ≤                |
| `BHI`/`BLS` | `¬C ∧ ¬Z` / `C ∨ Z`       | unsigned > / ≤                   |

### 3.3 `JMP`

`JMP` takes a one-operand target but forbids pure-register mode (`mode = 0`) — jumping "into" a register has no meaning. The assembler refuses it, and so does the original. As raw bytes it does nothing, and the disassembler prints `JMP ?`. The same goes for `JSR`.

### 3.4 `SOB` (Subtract One and Branch if non-zero)

Single-instruction countdown loop. Byte 1 is a **signed** displacement **subtracted** from the next-instruction address, so a positive number branches backward: `SOB R1, 7` goes 7 bytes back, where `BR 7` goes 7 ahead. Stops branching when the register reaches zero. On the PDP-11 the offset is unsigned, and `SOB` only branches backward.

### 3.5 `JSR` / `RTS`

`JSR r, target`:

1. `R6 ← R6 − 2` (decrement stack pointer)
2. `MEM[R6] ← r` (push the "link" register; usually `R7` for PC-linking)
3. `r ← R7` (save return address in the link register)
4. `R7 ← effective-address(target)` (jump)

`RTS r`:

1. `R7 ← r` (restore PC from link register)
2. `r ← MEM[R6]` (pop the saved link)
3. `R6 ← R6 + 2`

The idiom is `JSR R7, :Sub` paired with `RTS R7` — the link register doubles as the return path, so the stack frame is just the saved return address. Any other register can serve as link if the programmer wants to preserve it across the call.

### 3.6 One-operand ALU group (opcodes 0x80..0x8B)

| Mnemonic | Effect                                    | Flag rules (beyond N/Z) |
| -------- | ----------------------------------------- | ----------------------- |
| `CLR`    | `dst ← 0` (without reading it first)      | `C=0`, `V=0`            |
| `NOT`    | `dst ← ~dst`                              | `C=1`, `V=0`            |
| `INC`    | `dst ← dst + 1`                           | `C` on wrap-around, `V` on signed overflow |
| `DEC`    | `dst ← dst − 1`                           | `C=1` iff borrow (dst was 0), `V` on signed overflow |
| `NEG`    | `dst ← −dst`                              | `C=1` unless dst was 0, `V` for 0x8000 |
| `TST`    | reads `dst`, writes nothing               | `C=0`, `V=0`            |
| `ROR`/`ROL` | 17-bit rotate through `C`              | `V ← C XOR N` (post-op) |
| `ASR`/`ASL` | Arithmetic shift right/left            | `C` ← bit shifted out; `V ← C XOR N` (post-op), as in `ROR`/`ROL` |
| `ADC`    | `dst ← dst + C`                           | standard add            |
| `SBC`    | `dst ← dst − C`                           | `C=0` iff borrow (C was 1 and dst was 0), the opposite of `SUB`/`DEC`; `V` on signed overflow |

**Difference from the original simulator.** The original by Weber and Dal Castel sets `V ← NOT (C XOR N)` in `ASR` and `ASL`: it tests the sign the wrong way round, in [Cesar16.pas](https://github.com/fdcastel/ArchSims/blob/master/legacy/Cesar16/Cesar16.pas) (`Asr` and `Asl`). There, `ASL` of 1 reports an overflow and `ASL` of 0x4000 does not, so `BLT` is taken after a positive result. ArchSims corrects this on purpose. Everything else in the table is as in the original, including `C` for `SBC`, which also matches the PDP-11. (Decided 2026-12-25 in [issue #1](https://github.com/fdcastel/ArchSims/issues/1).)

The original simulator is the reference for Cesar ([legacy/](https://github.com/fdcastel/ArchSims/tree/master/legacy/), and the results recorded from it in [oracle/](https://github.com/fdcastel/ArchSims/tree/master/oracle/)). Where it looks wrong, the PDP-11 is the best guide, because Weber based Cesar on it. That is a strong hint, not a rule: `INC` and `DEC` leave `C` alone on the PDP-11, but update it on Cesar. (Recorded 2026-12-25; the comparison with the PDP-11/40 handbook is in [issue #1](https://github.com/fdcastel/ArchSims/issues/1#issuecomment-8062253211).)

Note: `CLR` and `TST` are carefully special-cased — `CLR` does not read the operand first, `TST` does not write the result back. UIs should reflect that: `CLR` reads 0 memory words for the operand, `TST` reads but doesn't mark the cell as "written".

### 3.7 Two-operand ALU group (`MOV`, `ADD`, `SUB`, `CMP`, `AND`, `OR`)

All read both operands (except `MOV`, which does not read the target), compute a result, and write it back to the target (except `CMP`, which does not write). They all update `N` and `Z`; `ADD`/`SUB`/`CMP` also update `V` and `C` via the shared `aluAdd` helper; `MOV`/`AND`/`OR` explicitly zero `V`. `SUB` computes `dst − src`, while `CMP` computes `src − dst`. Both invert carry after the add-of-complement trick so that `C=1` corresponds to a borrow.

## 4. Addressing Modes

Eight modes, uniformly available for both source and target operands. Encoded in a 3-bit field; the full 6-bit `mmm rrr` selector is used per operand.

| # | Mode                  | Bits  | Assembly   | Effective-operand semantics (for reg `Rr`)       | Extra bytes in IR (when `Rr = R7`) |
| - | --------------------- | ----- | ---------- | ------------------------------------------------ | ---------------------------------- |
| 0 | Register              | `000` | `R0`       | Operand **is** `Rr`                              | 0                                  |
| 1 | Register post-increment | `001` | `(R0)+`  | `Addr ← Rr; Rr ← Rr + 2`                         | +2 (immediate when `Rr = R7`)      |
| 2 | Register pre-decrement  | `010` | `-(R0)`  | `Rr ← Rr − 2; Addr ← Rr`                         | 0                                  |
| 3 | Indexed               | `011` | `N(R0)`    | Read word `N` from PC-stream; `Addr ← Rr + N`    | +2 always                          |
| 4 | Register indirect     | `100` | `(R0)`     | `Addr ← Rr`                                      | 0                                  |
| 5 | Register post-increment indirect | `101` | `((R0)+)` | `Addr ← MEM[Rr]; Rr ← Rr + 2`          | +2 (absolute when `Rr = R7`)       |
| 6 | Register pre-decrement indirect  | `110` | `(-(R0))` | `Rr ← Rr − 2; Addr ← MEM[Rr]`           | 0                                  |
| 7 | Indexed indirect      | `111` | `(N(R0))`  | Read word `N` from PC-stream; `Addr ← MEM[Rr + N]` | +2 always                        |

### 4.1 Three useful aliases

From [Cesar.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Core/Cesar.fs):

- `Indirect` = `RegisterIndirect` alone — "go through this register as a pointer".
- `Immediate` = `RegPostInc` + `R7` — the next word in the instruction stream is the literal value.
- `Direct` (absolute) = `RegPostIncIndirect` + `R7` — the next word is the address of the value.

These three are the reason Cesar doesn't need dedicated immediate/absolute encoding: combining `R7` with the right addressing mode recycles the same orthogonal machinery.

### 4.2 R7 interactions — read carefully

- `R7` is incremented by `Fetch` before the operand is decoded. Post-increment on `R7` therefore reads the word *after* the opcode bytes and advances `R7` past it — this is immediate mode.
- `RegPreDec` on `R7` moves the PC **backward**, which is almost never useful except for writing self-tests. The disassembler still prints `-(R7)` and the CPU executes it faithfully — the address ends up inside the instruction itself ([CesarTests.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Core.Tests/CesarTests.fs), `AddressModes with R7 works as expected`).
- `Indexed` on `R7` is a convenient way to build PC-relative data references without labels.
- `RegPostIncIndirect` on `R7` = absolute addressing. The next word is the address.

The test named above enumerates every combination; consult it before writing a UI that tries to "pretty-print" `R7` modes.

### 4.3 Assembly surface

The parser (`pOperand` in [CesarAssembler.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Assemblers/CesarAssembler.fs)) accepts:

| Surface syntax | Mode                                |
| -------------- | ----------------------------------- |
| `R0`           | Register                            |
| `(R0)+`        | Post-increment                      |
| `-(R0)`        | Pre-decrement                       |
| `N(R0)`        | Indexed                             |
| `(R0)`         | Register indirect                   |
| `((R0)+)`      | Post-increment indirect             |
| `(-(R0))`      | Pre-decrement indirect              |
| `(N(R0))`      | Indexed indirect                    |
| `#N`           | Immediate (compiled as `(R7)+`)     |
| `N`            | Direct/absolute (compiled as `((R7)+)`) |
| `:Label`       | Direct/absolute via label           |
| `#:Label`      | Immediate: the address of the label |

The disassembler shows the compiled form: `MOV #10, R0` reads back as `MOV (R7)+, R0`.

## 5. Execution Cycle

### 5.1 Fetch

`Fetch`:

1. Read byte at `R7`, store as first byte of the IR, increment `R7`.
2. Classify the instruction from the high nibble.
3. If it takes operand bytes, read the second byte, append to IR, decode addressing-mode fields.
4. For two-operand instructions, decode and evaluate the **source** operand first (which may consume extra PC-stream bytes for `R7`-relative modes).
5. Decode and evaluate the **target** operand.
6. Append any extra PC-stream bytes consumed (for immediates, the address of the word; see §2.3) to the IR so that the disassembler and UI can render the full instruction.

Operand evaluation at fetch time is an important choice: side effects like `R7 ← R7 + 2` happen **during** fetch, not execute. This matters if a UI wants to show "before fetch / after fetch / after execute" states distinctly.

### 5.2 Execute

`Execute` dispatches on the high nibble and, within a sub-group, on the low nibble. Writes go to either a register (via `_r.[i]`) or memory (via `MemoryWriteWordBigEndian` / `MemoryWriteByte` depending on whether the address is below or at/above 0xFFDA).

### 5.3 ALU

All arithmetic goes through `aluAdd a b carryIn`:

- computes a 17-bit sum, sets `C` if it overflows,
- computes signed overflow `V` using the usual "same signs in, different sign out" rule,
- returns the 16-bit result.

`SUB` feeds `~source` and `CMP` feeds `~target` through `aluAdd` with carry in set, and then both invert the carry so `C=1` means a borrow.

### 5.4 Stack and subroutines

`R6` is the stack pointer. `JSR`/`RTS` push/pop one word at a time. No other instruction implicitly touches `R6` — a UI does not need to draw a "stack view" at all unless the program uses `JSR`. When it does, highlighting `R6` and the words immediately above it in the memory map is the cheapest way to visualize the stack.

### 5.5 Halt semantics

`HLT` sets `_flags.Halted`. The bit is **cleared** by the next instruction executed (the last line of `Execute`). Translation: halted state is valid only *between* step calls. The debugger checks `Halted` after each step and stops the run loop when set. UIs should reflect `Halted` as the state after the step, not as a permanent CPU state — a user who presses "Step" after `HLT` will see the halt flag drop on the next cycle.

## 6. Assembly Language

Parser: [CesarAssembler.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Assemblers/CesarAssembler.fs). Same general shape as the Ramses assembler. The editor of the web version uses the TypeScript port, which gives the same bytes.

### 6.1 Directives

| Syntax    | Meaning                                                        |
| --------- | -------------------------------------------------------------- |
| `@N`      | Set cursor to address `N` (0..65535)                           |
| `:Label`  | Define a label at the current cursor                           |
| `N`       | Emit a data constant: 1 byte if `0..255`, otherwise a 16-bit word |

Word constants are stored **big-endian** to match memory.

### 6.2 Instruction syntax cheatsheet

```
NOP | HLT
CCC [flags] | SCC [flags]              flags ::= [N][Z][V][C]
BR N | BR :Label                       (15 branch mnemonics, same shape)
JMP op
SOB Rn, N | SOB Rn, :Label
JSR Rn, op
RTS Rn
CLR op | NOT op | INC op | DEC op | NEG op | TST op
ROR op | ROL op | ASR op | ASL op | ADC op | SBC op
MOV src, dst
ADD src, dst | SUB src, dst | CMP src, dst
AND src, dst | OR  src, dst
```

Parsing is case-insensitive for mnemonics and register names; labels and comments follow the same rules as Ramses. As an operand, `:Label` is the word at the label and `#:Label` is its address: `MOV #:List, R1` makes `R1` point to the list.

Numbers are decimal, or have a prefix: `0x1F` (hexadecimal), `0o17` (octal), `0b101` (binary). Negative numbers are accepted in operands and data constants (but not in `@N`): `MOV #-1, R0` loads `0xFFFF`, and the constant `-1` is the word `0xFFFF`. In a branch, a number is the displacement byte itself, not an address: `BNE -4` and `BNE 252` are the same.

A number that does not fit is an error, for example `Line 2: value out of range -32768..65535: 65536`. The limits are −32768..65535 for a word, 0..65535 in `@N`, −128..255 in a branch and −128..127 in `SOB`. **Difference from the original simulator:** it does not check the number of a branch. (Decided 2026-12-26.)

### 6.3 Example — `BitShift.Cesar.txt`

```
:Start
    MOV #32768, R0
:Loop
    ROR R0
    BNE -4           ; 252 / :Loop
    
    ROR R1           ; Advances carry to next register / Finishes execution when in R7
    INC 4            ; Next register (self-modifying code)
    INC 8
    
    BR :Loop
@32774
    HLT              ; End of program
```

This program shifts a 1-bit through every register in turn by self-modifying the `ROR` instruction's operand byte. The last shift lands in `R7`: the PC goes to 32773, where an empty byte runs as `NOP`, and then to the `HLT` at 32774. Illustrates three Cesar-specific ideas at once: byte-level self-modifying code, `R7` as an ordinary register, and using `BR`'s signed displacement negatively (`-4`) as a shorthand for a backward jump.

## 7. Running a Program

CLI: [fs/ArchSims.CmdLine/CesarCmdLine.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.CmdLine/CesarCmdLine.fs). Same command shape as Ramses:

```
dotnet run --project fs/ArchSims.CmdLine -- Samples/BitShift.Cesar.txt -Cpu Cesar -Mode Interactive -Output Hexadecimal -Speed 500
```

Decimal output line, after the first instruction:

```
R0:32768 R1:    0 R2:    0 R3:    0 R4:    0 R5:    0 R6:    0 PC:    4 IR: [MOV (R7)+, R0               ] N---
```

Binary mode prints two lines per step (4 registers each) plus the IR line.

Save mode writes a `.mem` file of the original simulator: `0x03 'C' '1' '6'`, then the memory. The original saves only 65535 of the 65536 bytes, so it loses the last display position. ArchSims saves all of them, and the original can still load the file.

## 8. UI Design Suggestions

Each item ends with what the web version does.

1. **Register view.** Eight 16-bit registers fit in a single column. Label `R6` as "SP" and `R7` as "PC" (or display both names). Show each value in hex and decimal. Highlight the one that just changed; highlight `R6` and `R7` whenever `JSR`/`RTS`/branch/jump fires. *Web: eight tiles, each in hex, decimal and signed decimal; `R6` and `R7` also say SP and PC. A tile is lit when the last instruction used its register; `R7` is always lit.*
2. **Flag lamps plus shortcuts.** Four flags (N, Z, V, C) and `Halted`. Consider adding two one-click buttons next to them that assemble `CCC NZVC` / `SCC NZVC` and step — a didactic way to show `CCC`/`SCC` in isolation. *Web: the lamps, yes; the buttons, no.*
3. **Memory view — three zones.** The 64 KiB address space benefits from a zoomable hex dump where:
    - program area (default focus) is shown as disassembled instructions alongside bytes,
    - the stack (memory around `R6`) is shown as a separate "stack" panel sliding upward from 0xFFD9,
    - the 36-byte display area (0xFFDC..0xFFFF) is a dedicated strip rendered as ASCII. The keyboard area (0xFFDA..0xFFDB) gets an input box that sends one key.

    *Web: the memory grid shows one page of 256 bytes. It follows the PC, and the PAGE buttons choose another page. The DISASSEMBLY list shows 96 bytes around the PC. STACK, DISPLAY and KEYBOARD are panels of their own.*
4. **Display as a first-class widget.** Programs "print" by writing bytes to 0xFFDC and up with `MOV`. A text-mode display showing those 36 bytes live, updating on every memory write in that range, is the single most motivating UI element — it is the difference between "calculator simulator" and "computer". *Web: yes.*
5. **Disassembly gutter.** `DisassembleInstruction` returns `(text, size)` pairs. Render the program area as a three-column view: address, raw bytes, disassembly. Highlight the instruction currently in the IR (capture `R7` before the step; `R7` minus the IR size is wrong after a taken branch or jump). *Web: yes.*
6. **Addressing-mode explainer.** Eight modes are the main conceptual hurdle. On hover over an operand, animate the effective-address derivation: show `(R3)+` decomposing into "read R3", "fetch MEM[R3]", "R3 ← R3 + 2". The `Operand` union (`NoOp` / `Reg` / `Addr`) already carries the answer — just display it. *Web: no animation. The IR panel gives the mode of each operand, and its register or effective address.*
7. **Two-operand arrows.** For `MOV src, dst` and friends, draw a ghost arrow from source operand's resolved location to target. `CMP` is a useful special case: arrow stops at the ALU and nothing flows to the target — makes "CMP doesn't write" obvious. *Web: other arrows: from the instruction to the address of each operand, in the colour of the operand. Annotations must be on.*
8. **Stack visualization.** Trigger only when `R6` is first written (or non-zero). Render the stack as an upward-growing column of words starting at `R6`. Distinct arrows for `JSR` (decrement + push) vs `RTS` (pop + increment) are clearer than a generic animation. *Web: the STACK panel shows eight words from `R6` up, once the program has used the stack. No arrows.*
9. **`SOB` loop counter.** A short visualization — decrement the target register on each `SOB` execution, show how many iterations remain. Cesar programs use this constantly. *Web: yes, on the tile of the register, while the next instruction is inside the loop.*
10. **Branch range hints.** When the user types an assembly line like `BNE :Label`, the assembler may fail with `label out of reach of the branch`. A UI could preview the computed displacement in real time and color the mnemonic red when the target is out of the −128..+127 window. *Web: no preview. The editor shows the error and marks its line when you press ASSEMBLE.*
11. **Self-modifying code.** `BitShift.Cesar` relies on self-modifying bytes. A "last write" overlay on the program area is invaluable when the UI is stepped slowly — the user watches a new `ROR` operand byte get written and then re-executed. *Web: yes, the WRITE colour.*
12. **Memory access granularity indicator.** Word vs byte access is invisible in the code but important above 0xFFD9. Marking the transition line in the memory view (e.g., a different background color for 0xFFDA..0xFFFF) prevents confusion when a `MOV` writes a single byte instead of the expected word. *Web: yes, the MMIO colour.*
13. **Step-through fidelity.** Fetch has side effects (register increments, PC advance, operand pre-evaluation). If the UI offers a "sub-step" view, the natural stages are: (a) read opcode byte(s), (b) decode source operand, (c) decode target operand, (d) execute, (e) update flags. Each maps directly to lines in `Fetch`/`Execute`. *Web: no. STEP runs one whole instruction.*
14. **Breakpoints.** `DebuggerSetBreakpoint address` works on the fetched `R7` value, so UI "click a disassembly line to break" maps cleanly. Keep the same API as Ramses for visual and code consistency. *Web: yes: click a line of the DISASSEMBLY list or of the SOURCE panel.*
15. **Speed.** Because Cesar can run larger programs, a logarithmic speed slider (1, 10, 100, 1000, 10000 ops/s, unlimited) works better than linear. At "unlimited" the CLI's 1000-step ceiling becomes a bottleneck — consider tuning `DebuggerRun` or exposing the step limit. *Web: 1 Hz, 10 Hz, 100 Hz and MAX. RUN has no limit of steps.*

The web version also has STEP BACK, which undoes the last instructions (up to 10,000), SHARE, which gives a link to your program at the speed you chose, and sample programs in the SERVICE panel.
