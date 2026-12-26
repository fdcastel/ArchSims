# Ramses — Architecture Manual

## 1. Overview

Ramses is an 8-bit didactic computer, the third in the family of hypothetical machines used in UFRGS computer architecture courses (Neander → Ahmes → Ramses → Cesar). It keeps Neander's byte-sized word and 256-byte address space but adds:

- three general-purpose registers instead of a single accumulator,
- four addressing modes,
- subtraction, jump-on-carry, subroutine call, negate, shift-right instructions,
- a `Carry` flag.

Everything in Ramses is still 8-bit: the word size, each register, the Program Counter, and memory addresses. This keeps programs small and makes register/memory state easy to show on a single screen — a useful constraint for UI design.

Source of truth for this document: [fs/ArchSims.Core/Ramses.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Core/Ramses.fs), [fs/ArchSims.Core/Memory.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Core/Memory.fs), [fs/ArchSims.Assemblers/RamsesAssembler.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Assemblers/RamsesAssembler.fs). The web version runs their TypeScript ports, [web/src/core/ramses.ts](https://github.com/fdcastel/ArchSims/blob/master/web/src/core/ramses.ts) and [web/src/assemblers/ramses.ts](https://github.com/fdcastel/ArchSims/blob/master/web/src/assemblers/ramses.ts).

## 2. Programmer's Model

### 2.1 Registers

| Register | Width  | Encoding (bits 3..2) | Role                                                  |
| -------- | ------ | -------------------- | ----------------------------------------------------- |
| `RA`     | 8 bits | `00`                 | General-purpose                                       |
| `RB`     | 8 bits | `01`                 | General-purpose                                       |
| `RX`     | 8 bits | `10`                 | General-purpose; also used as index in `Indexed` mode |
| `?`      | 8 bits | `11`                 | Hidden register (see below)                           |
| `PC`     | 8 bits | —                    | Program Counter                                       |

Code `11` selects a fourth register, which the original simulator has but never shows. It loads, stores and calculates like the others, and the disassembler shows it as `?` (`LDR ? 78`). It has no name in the assembler, so only programs written as raw bytes can use it. `PC` is not a general register: only jumps change it.

The assembler accepts these names: `A`, `B`, `X` (case-insensitive).

### 2.2 Instruction Register (IR)

A two-byte structure holding:

- `OpCode` — the instruction byte just fetched (with register and addressing-mode fields already embedded),
- `OperandAddress` — the effective 8-bit address computed during fetch (0 for no-operand instructions).

The IR is programmer-visible in the CLI output and should be visible in the UI — it is the best single explanation of "what just executed": after a step, it holds the instruction that ran.

### 2.3 Flags

| Flag       | Set by                                                              | After reset      |
| ---------- | ------------------------------------------------------------------- | ---------------- |
| `Negative` | result bit 7 = 1 (i.e. result > 0x7F)                               | false            |
| `Zero`     | result = 0                                                          | **true**         |
| `Carry`    | `ADD`: result > 0xFF; `SUB`: no borrow; `NEG`: operand was 0; `SHR`: LSB | false            |
| `Halted`   | `HLT` just executed                                                 | false            |

Note: `Zero` is `true` in the initial state because the accumulator-like value 0 *is* zero. UIs should reflect this — flag lamps start `-Z-`, not all off.

`N` and `Z` are updated by every register-writing instruction (`LDR`, `ADD`, `OR`, `AND`, `NOT`, `SUB`, `NEG`, `SHR`). `C` is touched only by `ADD`, `SUB`, `NEG`, `SHR`. `STR`, `JMP`, `Jxx`, `JSR`, `NOP`, `HLT` leave the flags alone.

### 2.4 Memory

- Flat, byte-addressable, 256 bytes (addresses 0x00..0xFF).
- No memory-mapped I/O and no stack; subroutines use a self-linking convention (see `JSR`).
- `PC` wraps naturally at 0xFF → 0x00.

The core instruments reads and writes via `MemoryReadByte`/`MemoryWriteByte`, keeping `ReadCount`/`WriteCount`, the totals since the last reset. The CLI never prints them; the web version shows them as READS and WRITES.

## 3. Instruction Encoding

Each instruction occupies one or two bytes. The first byte ("OpCode") packs three fields:

```
bit  7 6 5 4   3 2   1 0
     I I I I   R R   M M
     |         |     |
     |         |     +-- Address mode
     |         +-------- Register
     +------------------ Instruction
```

Masks (see `Ramses.fs`):

- `InstructionMask = 0b11110000` (0xF0)
- `RegisterMask    = 0b00001100` (0x0C)
- `AddressModeMask = 0b00000011` (0x03)

Instructions that take no register (`NOP`, `JMP`, `Jxx`, `JSR`, `HLT`) simply ignore the R field. Instructions without an operand (`NOP`, `NOT`, `NEG`, `SHR`, `HLT`) occupy one byte and ignore the M field.

### 3.1 Instruction Table

| Mnemonic | OpCode (hi nibble) | Bytes | Operand | Writes | Affects flags | Notes |
| -------- | ------------------ | ----- | ------- | ------ | ------------- | ----- |
| `NOP`    | `0000` (0x00)      | 1     | —       | —      | —             | No-op |
| `STR r`  | `0001` (0x10)      | 2     | yes     | MEM    | —             | `MEM[addr] ← r` |
| `LDR r`  | `0010` (0x20)      | 2     | yes     | r      | N, Z          | `r ← MEM[addr]` |
| `ADD r`  | `0011` (0x30)      | 2     | yes     | r      | N, Z, C       | `r ← r + MEM[addr]` |
| `OR  r`  | `0100` (0x40)      | 2     | yes     | r      | N, Z          | `r ← r OR MEM[addr]` |
| `AND r`  | `0101` (0x50)      | 2     | yes     | r      | N, Z          | `r ← r AND MEM[addr]` |
| `NOT r`  | `0110` (0x60)      | 1     | —       | r      | N, Z          | `r ← NOT r` |
| `SUB r`  | `0111` (0x70)      | 2     | yes     | r      | N, Z, C       | `r ← r − MEM[addr]`; `C=1` when there is **no** borrow |
| `JMP`    | `1000` (0x80)      | 2     | yes     | PC     | —             | Unconditional |
| `JN`     | `1001` (0x90)      | 2     | yes     | PC     | —             | If `N=1` |
| `JZ`     | `1010` (0xA0)      | 2     | yes     | PC     | —             | If `Z=1` |
| `JC`     | `1011` (0xB0)      | 2     | yes     | PC     | —             | If `C=1` |
| `JSR`    | `1100` (0xC0)      | 2     | yes     | MEM, PC| —             | Subroutine call (see below) |
| `NEG r`  | `1101` (0xD0)      | 1     | —       | r      | N, Z, C       | `r ← −r` (two's complement); `C=1` iff original r = 0 |
| `SHR r`  | `1110` (0xE0)      | 1     | —       | r      | N, Z, C       | Logical right shift; `C` ← former LSB |
| `HLT`    | `1111` (0xF0)      | 1     | —       | —      | Halted        | Stops the CPU |

### 3.2 Notes on individual instructions

- **`SUB`** adds the two's complement of the operand (`r + 256 − operand`), and `C` is the carry out of that addition. So `C=1` means that there was **no** borrow (`r ≥ operand`), and `C=0` that there was one. This is what the original simulator does, and the opposite of Cesar and of Ahmes' `B` flag.
- **`JSR addr`** stores the current `PC` at `MEM[addr]` and sets `PC ← addr + 1`. Subroutines return by executing a `JMP` through that stored byte (usually `JMP :Label,I` at the end of the subroutine). There is no hardware stack.
- **`JMP #imm`** is syntactically legal but semantically degenerate: immediate mode for branch instructions reads the next byte as the target, so `JMP #5` is equivalent to `JMP 5`. The Fetch code checks `instruction >= Instruction.Jmp` for this special case.
- **`NEG`** is implemented as `~r + 1`; its carry rule is "set when the operand was zero" — the only case where `0 − r` does **not** borrow, so it follows the `SUB` convention.

## 4. Addressing Modes

Four modes, encoded in the two low bits of the OpCode:

| Mode        | Bits | Assembly suffix | Effective address                            | Memory reads of `LDR` |
| ----------- | ---- | --------------- | -------------------------------------------- | --------------------- |
| Direct      | `00` | `N`             | `N`                                          | 3                     |
| Indirect    | `01` | `N,I`           | `MEM[N]`                                     | 4                     |
| Immediate   | `10` | `#N`            | the address of the operand byte, which holds `N` | 2                 |
| Indexed     | `11` | `N,X`           | `(N + RX) mod 256`                           | 3                     |

Important subtleties, visible in `Fetch` ([Ramses.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Core/Ramses.fs)):

- **Immediate + branch**: when the instruction opcode is `>= JMP` (0x80), immediate mode is treated as direct — the operand byte *is* the jump address. There is no "jump to literal" vs "jump to addr" distinction in practice.
- **Indirect is single-level**: `MEM[operand-byte]` is the final address; no further dereferencing.
- **Indexed** wraps modulo 256 because `RX + operand` is computed in 8 bits.

**UI tip** — when disassembling, show the effective address next to the mnemonic. The disassembler already produces e.g. `LDR A 123` vs `LDR A 123,I` vs `LDR A #123` vs `LDR A 123,X`. Supplementing that with `→ eff. addr = 146` during single-step makes indexed/indirect semantics tangible.

## 5. Execution Cycle

`Step cpu` performs `Fetch` then `Execute`. No interrupts, no cycle counting — one instruction per step.

**Fetch**:

1. Read byte at `PC`, store in `IR.OpCode`, increment `PC`.
2. If the instruction has an operand, compute the effective address according to the mode and store it in `IR.OperandAddress`. This may consume one more byte from `PC`.

**Execute**:

1. Decode register and instruction from `IR.OpCode`.
2. Perform the operation, update the target register/memory and the flags as per the instruction table.
3. Set `Halted` iff the instruction was `HLT`.

There are no invalid opcodes: each of the 16 values of the high nibble is an instruction. The CLI's `RunningForever` stop reason after 1000 instructions ([fs/ArchSims.Core/Debugger.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Core/Debugger.fs)) guards against infinite loops.

## 6. Assembly Language

Parser: FParsec-based, defined in [RamsesAssembler.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Assemblers/RamsesAssembler.fs). The editor of the web version uses the TypeScript port, which gives the same bytes.

### 6.1 Lexical rules

- Case-insensitive mnemonics and register names.
- Labels start with `:` and follow with one letter then letters/digits: `:Start`, `:Loop1`. They are case-sensitive: `:Loop` and `:loop` are two labels.
- Numbers are decimal, or have a prefix: `0x1F` (hexadecimal), `0o17` (octal), `0b101` (binary). They go from 0 to 255; there are no negative numbers.
- Comments start with `;` and run to end of line.
- Whitespace and comments separate tokens freely.

### 6.2 Directives / pseudo-ops

| Syntax        | Meaning                                               |
| ------------- | ----------------------------------------------------- |
| `@N`          | Set assembly cursor to address `N` (0..255)           |
| `:Label`      | Define a label at the current cursor                  |
| `N`           | A bare unsigned byte is emitted as a data constant    |

### 6.3 Instruction syntax

```
NOP | HLT
NOT r | NEG r | SHR r                        r ∈ {A, B, X}
JMP op | JN op | JZ op | JC op | JSR op
STR r op | LDR r op | ADD r op
OR  r op | AND r op | SUB r op
```

There is no comma between the register and the operand: `LDR A, 10` is an error.

Operand `op` is one of:

| Form     | Mode      | Example       |
| -------- | --------- | ------------- |
| `N`      | Direct    | `LDR A 10`    |
| `N,I`    | Indirect  | `LDR A 10,I`  |
| `#N`     | Immediate | `LDR A #10`   |
| `N,X`    | Indexed   | `LDR A 10,X`  |
| `:Label` | Direct    | `JMP :Loop`   |
| `:Label,I`, `:Label,X`, `#:Label` | as above, with the label's address as `N` |

Forward label references are resolved in a single deferred pass. A duplicate or undefined label is an error, and the message gives the line (`Line 4: duplicate label: L1`, `Line 2: undefined label: L1`). With several unresolved labels, the message is about the one used first.

### 6.4 Example — `BitShift.Ramses.txt`

```
:StartRA
    LDR A #128
:RepeatRA
    SHR A
    JZ :StartRB
    JMP :RepeatRA
:StartRB
    LDR B #128
:RepeatRB
    SHR B
    JZ :StartRX
    JMP :RepeatRB
:StartRX
    LDR X #128
:RepeatRX
    SHR X
    JZ :Finish
    JMP :RepeatRX

:Finish
    HLT
```

Loads 0x80 into each register in turn and shifts right until zero — a visually obvious progression that makes a good first-launch demo for any UI.

## 7. Running a Program

CLI entry point: [fs/ArchSims.CmdLine/Main.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.CmdLine/Main.fs) dispatches to [RamsesCmdLine.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.CmdLine/RamsesCmdLine.fs).

```
dotnet run --project fs/ArchSims.CmdLine -- Samples/BitShift.Ramses.txt -Cpu Ramses -Mode Interactive -Output Decimal -Speed 10
```

Output line format (decimal), here after the first instruction, `LDR A #128`:

```
Ra:128 Rb:  0 Rx:  0 PC:  2 IR: [LDR A #1    ] N--
```

- Three flag slots in fixed order: `N Z C` (each either the letter or `-`).
- `IR` column shows the instruction that just ran, with its effective address in the place of the operand byte. So the line above says `#1`, the address of the byte that holds 128.
- Binary output prints each register as eight 0/1 digits (`Ra:10000000`), useful for teaching bit operations.

Save mode writes a `.mem` file of the original simulator: `0x03 'R' 'M' 'S'`, then each of the 256 bytes of memory followed by a zero (516 bytes in all). The original Ramses, and the web version, also load the `NDR` files of Neander.

## 8. UI Design Suggestions

A few recommendations that follow directly from the architecture. Each item ends with what the web version does.

1. **Fit on one screen.** 256 bytes fit comfortably in a 16×16 hex grid. Highlight the current `PC`, last read, last written (three distinct colors). *Web: yes. The F# core only counts the accesses, so the TypeScript core also keeps the address of the last read and of the last write.*
2. **Register panel.** Show `RA`, `RB`, `RX`, `PC` as four small tiles. Render each value in three bases simultaneously (hex, decimal, binary) — the architecture is small enough that showing all three costs nothing. *Web: yes.*
3. **Flag lamps.** Three flags plus `Halted`. Model them as LEDs. Remember `Z` starts lit. *Web: yes. A ring marks a lamp that the last instruction changed.*
4. **Instruction register view.** The IR holds both the opcode byte and the effective address. Decode it visually: split the opcode byte into `IIII / RR / MM` fields, color each bit-group, and show the mnemonic + effective operand underneath. This single widget explains the encoding to a student in a way a table cannot. *Web: yes, with the operand byte and the effective address under the bits.*
5. **Disassembly column.** `DisassembleInstructions` (in `Ramses.fs`) already walks a byte list and returns `(text, size)` pairs. Use it to render an "assembly view" alongside the hex grid and mark which bytes belong to the instruction currently in the IR. *Web: yes: the DISASSEMBLY list, and the IR colour in the memory grid.*
6. **Step vs Run.** The debugger API (`DebuggerStep`, `DebuggerRun`, `DebuggerSetBreakpoint`, `DebuggerClearBreakpoint`) matches a typical UI triad of Step / Run / Break. The `RunningForever` sentinel after N steps gives you a natural "slow mode" progress indicator. *Web: STEP, RUN and BREAK; a click on a line of the DISASSEMBLY list sets a breakpoint. RUN has no limit of steps.*
7. **Addressing-mode explainer.** When the user hovers an instruction with `,I`, `#`, or `,X`, draw an arrow from the instruction's operand byte to the effective memory cell. This is the single hardest concept in the Neander → Ramses step and a visual arrow teaches it in seconds. *Web: no hover. After each step, an arrow in the memory grid goes from the operand byte of the instruction that ran to the effective address, with the name of the mode. Annotations must be on.*
8. **Assemble-on-the-fly.** `AssembleInstruction` accepts a single line and returns the bytes. A UI could expose this as "type a mnemonic, see its bytes appear" — a great exploration tool for the encoding table. *Web: not line by line. The SOURCE panel has an editor: press EDIT, change the program, press ASSEMBLE (Ctrl+Enter). An error gives the line.*
9. **No stack means no call tree.** `JSR` self-modifies memory. Visualizing it as an arrow that writes a return byte *into the called routine* (rather than "pushes") is honest and instructive. *Web: yes, a red arrow named RETURN.*
10. **Speed control.** The CLI exposes `Speed` as instructions-per-second; keep that for parity and expose 1, 10, 100, 1000 presets plus a "as fast as possible" toggle. *Web: 1 Hz, 10 Hz, 100 Hz and MAX.*

The web version also has STEP BACK, which undoes the last instructions (up to 10,000), SHARE, which gives a link to your program at the speed you chose, and sample programs in the SERVICE panel.
