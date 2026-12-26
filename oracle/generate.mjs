// Runs the original simulators (../legacy) and records what they do in vectors/.
//
//   node oracle/generate.mjs
//
// Needs Free Pascal. Set FPC to the compiler (default: fpc) and FPC_FLAGS to
// extra options if it is not configured. See README.md for the record format.
import { execFileSync } from 'node:child_process';
import { copyFileSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';

const here = dirname(fileURLToPath(import.meta.url));
const legacy = join(here, '..', 'legacy');
const vectors = join(here, 'vectors');

// --- Build ---------------------------------------------------------------

/** Cuts procedures out of an original unit. latin1 keeps every byte as it is. */
function cut(unit, names, dir) {
  const source = readFileSync(join(legacy, unit), 'latin1').replaceAll('\r\n', '\n');
  const body = source.slice(source.indexOf('\nimplementation\n'));
  for (const name of names) {
    const found = new RegExp(`\\n(procedure|function) +${name}\\b[\\s\\S]*?\\nend;\\n`).exec(body);
    if (!found) throw new Error(`${name} not found in ${unit}`);
    writeFileSync(join(dir, `${name}.inc`), found[0], 'latin1');
  }
  const vars = /\nvar\n[\s\S]*?\n\n/.exec(source);
  writeFileSync(join(dir, 'vars.inc'), vars[0], 'latin1');
}

const RAMSES = 'Formata Valor Montar HexToInt Mnemonico ProximoPasso SalvarMemoria';
const CESAR =
  'Formata Valor Modo Entrada HexToInt Mnemonico DesmontaEndereco Operando Soma ProximoPasso SalvarMemoria';

function build(machine) {
  const dir = join(here, 'build', machine);
  mkdirSync(dir, { recursive: true });
  if (machine === 'Ramses') cut('Ramses/Ramses.pas', RAMSES.split(' '), dir);
  else if (machine === 'Cesar') cut('Cesar16/Cesar16.pas', CESAR.split(' '), dir);
  else copyFileSync(join(legacy, machine, `${machine}.pas`), join(dir, `${machine}.pas`));
  for (const file of ['common.inc', `Oracle${machine}.pas`]) {
    copyFileSync(join(here, 'harness', file), join(dir, file));
  }
  const flags = (process.env.FPC_FLAGS ?? '').split(' ').filter(Boolean);
  // Range and overflow checks off, as in the original project options.
  const args = [...flags, '-Mdelphi', '-Cr-', '-Co-', '-O1', '-v0e', `Oracle${machine}.pas`];
  execFileSync(process.env.FPC ?? 'fpc', args, { cwd: dir, stdio: 'inherit' });
  return join(dir, `Oracle${machine}${process.platform === 'win32' ? '.exe' : ''}`);
}

const ask = (program, lines, args = []) => {
  const input = lines.join('\n') + '\n';
  const out = execFileSync(program, args, { input, maxBuffer: 1 << 28 }).toString('latin1');
  const answers = out.replaceAll('\r', '').trimEnd().split('\n');
  if (answers.length !== lines.length) {
    throw new Error(`${program}: ${lines.length} cases, ${answers.length} answers`);
  }
  return answers;
};

// --- Cases ---------------------------------------------------------------

let seed = 19980403; // fixed, so the same cases come out every time
const random = (limit) => {
  seed ^= seed << 13;
  seed ^= seed >>> 17;
  seed ^= seed << 5;
  return (seed >>> 0) % limit;
};
const pick = (list) => list[random(list.length)];
const range = (n) => Array.from({ length: n }, (_, i) => i);
const h2 = (n) => (n & 0xff).toString(16).toUpperCase().padStart(2, '0');
const h4 = (n) => (n & 0xffff).toString(16).toUpperCase().padStart(4, '0');
const word = (n) => [(n >>> 8) & 0xff, n & 0xff];
const subsets = (letters) =>
  range(1 << letters.length).map((bits) => [...letters].filter((_, i) => bits & (1 << i)).join(''));

/** Collects cases under section titles. `cells` is a list of [address, ...bytes]. */
function collector(hex, size) {
  const items = [];
  return {
    items,
    section: (title) => items.push({ title }),
    add(regs, flags, cells, steps = 1) {
      const memory = cells.map(([at, ...bytes]) => `${hex(at % size)}=${bytes.map(h2).join('')};`);
      items.push({ line: `${h2(steps)} ${regs.map(hex).join(',')} ${flags || '-'} ${memory.join('') || '-'}` });
    },
  };
}

const EDGES8 = [0x00, 0x01, 0x0f, 0x55, 0x7f, 0x80, 0x81, 0xaa, 0xfe, 0xff];
const EDGES16 = [0x0000, 0x0001, 0x1234, 0x5555, 0x7fff, 0x8000, 0x8001, 0xaaaa, 0xfffe, 0xffff];
const followsAc = (ac) => (ac === 0 ? 'Z' : ac > 127 ? 'N' : '');

function accumulatorCases(hasAhmesFlags) {
  const c = collector(h2, 256);
  const add = (ac, pc, flags, cells, steps) => c.add([ac, pc], followsAc(ac) + flags, cells, steps);
  const extra = hasAhmesFlags ? subsets('VCB') : [''];

  c.section('Every opcode byte, with every value of the flags');
  for (const op of range(256))
    for (const ac of hasAhmesFlags ? [pick([0x00, 0x05, 0x81])] : [0x00, 0x05, 0x81])
      for (const flags of extra) add(ac, 0x10, flags, [[0x10, op, 0x40], [0x40, 0xc3]]);

  c.section('Conditional jumps: every flag combination, taken and not taken');
  for (const op of [0x90, 0x94, 0x98, 0x9c, 0xa0, 0xa4, 0xb0, 0xb4, 0xb8, 0xbc])
    for (const ac of [0x00, 0x05, 0x81]) for (const flags of extra) add(ac, 0x10, flags, [[0x10, op, 0x40]]);

  c.section('Arithmetic and logic: pairs of edge values');
  for (const op of [0x30, 0x40, 0x50, 0x70])
    for (const a of EDGES8) for (const b of EDGES8) add(a, 0x10, '', [[0x10, op, 0x40], [0x40, b]]);

  c.section('NOT, shifts and rotates: edge values, carry clear and set');
  for (const op of [0x60, 0xe0, 0xe1, 0xe2, 0xe3])
    for (const a of EDGES8) for (const flags of hasAhmesFlags ? ['', 'C'] : ['']) add(a, 0x10, flags, [[0x10, op]]);

  c.section('The program counter and the operand address wrap at the end of memory');
  for (const op of [0x00, 0x10, 0x20, 0x30, 0x40, 0x50, 0x60, 0x70, 0x80, 0xf0]) {
    add(0x33, 0xfe, '', [[0xfe, op, 0x40], [0x40, 0x11]]);
    add(0x33, 0xff, '', [[0xff, op], [0x00, 0x40], [0x40, 0x11]]);
  }

  c.section('The operand is part of the instruction itself');
  for (const op of [0x10, 0x20, 0x30])
    for (const at of [0x10, 0x11]) add(0x77, 0x10, '', [[0x10, op, at]]);

  c.section('Program: multiply 6 by 7 with a loop');
  // 00 LDA 80; ADD 81; STA 80; LDA 82; ADD 83; STA 82; JZ 10; JMP 00; HLT
  const loop = [0x20, 0x80, 0x30, 0x81, 0x10, 0x80, 0x20, 0x82, 0x30, 0x83, 0x10, 0x82, 0xa0, 0x10, 0x80, 0x00, 0xf0];
  add(0x00, 0x00, '', [[0x00, ...loop], [0x80, 0x00, 0x06, 0x07, 0xff]], 200);

  c.section('Random programs, documented opcodes');
  const known = [0x00, 0x10, 0x20, 0x30, 0x40, 0x50, 0x60, 0x80, 0x90, 0xa0];
  if (hasAhmesFlags) known.push(0x70, 0x94, 0x98, 0x9c, 0xa4, 0xb0, 0xb4, 0xb8, 0xbc, 0xe0, 0xe1, 0xe2, 0xe3);
  for (const _ of range(300))
    add(random(256), 0, '', [[0, ...range(64).map((i) => (i % 2 ? random(256) : pick(known)))]], 24);
  c.section('Random programs, any byte');
  for (const _ of range(300)) add(random(256), random(256), '', [[0, ...range(256).map(() => random(256))]], 24);
  return c.items;
}

function ramsesCases() {
  const c = collector(h2, 256);
  const NZC = subsets('NZC');
  // Registers: A, B, X, the hidden register 3, PC.
  const regs = [0x21, 0x92, 0x05, 0x6b, 0x10];

  c.section('Every opcode byte: all registers and address modes, with every value of the flags');
  for (const op of range(256))
    for (const flags of NZC) c.add(regs, flags, [[0x10, op, 0x40], [0x40, 0x80], [0x45, 0x99], [0x80, 0x37]]);

  c.section('Arithmetic and logic: pairs of edge values');
  for (const op of [0x32, 0x42, 0x52, 0x72])
    for (const a of EDGES8) for (const b of EDGES8) c.add([a, 0, 0, 0, 0x10], '', [[0x10, op, b]]);

  c.section('NOT, NEG and SHR: edge values, on every register');
  for (const op of [0x60, 0xd0, 0xe0])
    for (const r of range(4))
      for (const a of EDGES8) c.add([0, 1, 2, 3].map((i) => (i === r ? a : 0x11)).concat(0x10), '', [[0x10, op | (r << 2)]]);

  c.section('Indexed addresses and indirect pointers wrap');
  for (const op of [0x13, 0x23, 0x33, 0x83, 0xc3, 0x11, 0x21, 0x81, 0xc1])
    for (const x of [0xc0, 0xff]) c.add([0x21, 0x92, x, 0x6b, 0x10], '', [[0x10, op, 0x41], [0x41, 0xff], [0x01, 0x77], [0x40, 0x78]]);

  c.section('The program counter wraps at the end of memory');
  // An instruction with its operand past address FF is left out: the original
  // read outside its memory array there.
  for (const op of [0x00, 0x60, 0xd4, 0xe8, 0xf0]) c.add([1, 2, 3, 4, 0xff], '', [[0xff, op]]);
  for (const op of [0x12, 0x22, 0x32, 0x80, 0xc0, 0x20]) c.add([1, 2, 3, 4, 0xfe], '', [[0xfe, op, 0x40], [0x40, 0x11]]);

  c.section('Subroutine: JSR stores the return address, JMP n,I returns');
  // 00 LDR A #3; JSR 20; JSR 20; HLT      20 (return); ADD A #5; JMP 20,I
  c.add([0, 0, 0, 0, 0], 'Z', [[0x00, 0x22, 0x03, 0xc0, 0x20, 0xc0, 0x20, 0xf0], [0x20, 0x00, 0x32, 0x05, 0x81, 0x20]], 50);

  c.section('Program: sum a table with an index register, counting with SUB and JZ');
  // 00 LDR A #0; LDR X #4; SUB X #1; ADD A 80,X; STR A 90; NOT X; NOT X; JZ 10; JMP 04; HLT
  const sum = [0x22, 0x00, 0x2a, 0x04, 0x7a, 0x01, 0x33, 0x80, 0x10, 0x90, 0x68, 0x68, 0xa0, 0x10, 0x80, 0x04, 0xf0];
  c.add([9, 9, 9, 9, 0], '', [[0x00, ...sum], [0x80, 0x10, 0x20, 0x30, 0x40]], 200);

  c.section('Random programs');
  for (const _ of range(600)) {
    const bytes = range(256).map(() => random(256));
    bytes[255] = 0xf0; // stop before the end of memory; see above
    c.add([random(256), random(256), random(256), random(256), random(200)], pick(NZC), [[0, ...bytes]], 16);
  }
  return c.items;
}

function cesarCases() {
  const c = collector(h4, 65536);
  const NZVC = subsets('NZVC');
  const PC = 0x1000;
  // R1 and R2 point at data, and that data points at more data. R6 is the stack.
  const regs = (over = {}) => {
    const r = [0x0003, 0x2000, 0x3000, 0x0004, 0x8765, 0x4000, 0x5000, PC];
    for (const [i, v] of Object.entries(over)) r[i] = v;
    return r;
  };
  const DATA = [
    [0x1ffe, 0x60, 0x00, 0x60, 0x10, 0x12, 0x34, 0x60, 0x20],
    [0x2ffe, 0x70, 0x00, 0x70, 0x10, 0xab, 0xcd, 0x70, 0x20],
    [0x4ffe, 0x60, 0x40, 0x60, 0x50, 0x21, 0x43, 0x60, 0x60],
    [0x6000, 0x80, 0x01], [0x6010, 0x00, 0x02], [0x6020, 0xff, 0xff], [0x6040, 0x7f, 0xff], [0x6050, 0x00, 0x00],
    [0x7000, 0x40, 0x00], [0x7010, 0x00, 0x05], [0x7020, 0x80, 0x00],
  ];
  const one = (op, mode, reg) => [op, (mode << 3) | reg];
  const two = (op, sm, sr, tm, tr) => [op | (sm << 1) | (sr >> 2), ((sr & 3) << 6) | (tm << 3) | tr];
  const modes = range(8);
  const run = (r, flags, code, more = DATA, steps = 1) => c.add(r, flags, [[r[7], ...code], ...more], steps);

  c.section('NOP and HLT groups: every opcode byte');
  for (const op of [...range(16), ...range(16).map((i) => 0xf0 + i)]) run(regs(), pick(NZVC), [op], []);
  c.section('CCC and SCC: every mask, all flags clear and all set');
  for (const op of range(32).map((i) => 0x10 + i)) for (const flags of ['', 'NZVC']) run(regs(), flags, [op], []);

  c.section('Branches: every opcode with every combination of flags');
  for (const op of range(16).map((i) => 0x30 + i)) for (const flags of NZVC) run(regs(), flags, [op, 0x05], []);
  c.section('Branches: offsets are signed, and the program counter wraps');
  for (const offset of [0x00, 0x7f, 0x80, 0xfe, 0xff])
    for (const pc of [PC, 0x0000, 0xfff0]) run(regs({ 7: pc }), '', [0x30, offset], []);

  c.section('SOB: every register, counting to zero and past it, with signed offsets');
  for (const op of range(16).map((i) => 0x50 + i))
    for (const value of [0x0001, 0x0002, 0x0000, 0x8000])
      for (const offset of [0x05, 0x7f, 0x80, 0xfb]) run((op & 7) === 7 ? regs() : regs({ [op & 7]: value }), 'NC', [op, offset], []);

  c.section('JMP: every mode and register');
  for (const m of modes) for (const r of range(8)) run(regs(), '', [...one(0x40, m, r), 0x00, 0x10, 0x20, 0x30]);
  c.section('JSR: every link register, every mode, on a plain register, R6 and R7');
  for (const link of range(8))
    for (const m of modes) for (const r of [1, 6, 7]) run(regs(), 'V', [...one(0x60 | link, m, r), 0x00, 0x10, 0x20, 0x30]);
  c.section('RTS: every register');
  for (const op of range(16).map((i) => 0x70 + i)) run(regs(), 'Z', [op]);

  c.section('One operand: edge values, carry clear and set');
  for (const op of range(16).map((i) => 0x80 + i))
    for (const value of EDGES16) for (const flags of ['', 'C', 'NZVC']) run(regs({ 0: value }), flags, one(op, 0, 0), []);
  c.section('One operand: every mode, on a plain register, R6 and R7');
  for (const op of range(16).map((i) => 0x80 + i))
    for (const m of modes) for (const r of [1, 6, 7]) run(regs(), pick(NZVC), [...one(op, m, r), 0x00, 0x04, 0x20, 0x30]);

  const TWO = [0x90, 0xa0, 0xb0, 0xc0, 0xd0, 0xe0];
  c.section('Two operands: pairs of edge values');
  for (const op of TWO)
    for (const a of EDGES16) for (const b of EDGES16) run(regs({ 0: a, 3: b }), pick(['', 'VC']), two(op, 0, 0, 0, 3), []);
  c.section('Two operands: every pair of modes, different registers');
  for (const op of TWO)
    for (const sm of modes) for (const tm of modes) run(regs(), pick(NZVC), [...two(op, sm, 1, tm, 2), 0x00, 0x02, 0x00, 0x04]);
  c.section('Two operands: every pair of modes, the same register, so the order of evaluation shows');
  for (const op of [0x90, 0xb0])
    for (const sm of modes) for (const tm of modes) run(regs(), '', [...two(op, sm, 1, tm, 1), 0x00, 0x02, 0x00, 0x04]);
  c.section('Two operands: every pair of modes on R7, immediate and direct among them');
  for (const op of [0x90, 0xa0])
    for (const sm of modes) for (const tm of modes) run(regs(), '', [...two(op, sm, 7, tm, 7), 0x20, 0x00, 0x30, 0x00]);
  c.section('Two operands: every register as source and as target');
  for (const s of range(8)) for (const t of range(8)) run(regs(), '', two(0xa0, 0, s, 0, t), []);

  c.section('The byte-wide area starts at FFDA: keyboard and display');
  const IO = [[0xffd6, 0x11, 0x22, 0x33, 0x44, 0x55, 0x66, 0x77, 0x88], [0xfffe, 0x99, 0xaa], [0x0000, 0xbb]];
  const EDGE_ADDRESSES = [0xffd8, 0xffd9, 0xffda, 0xffdb, 0xffdc, 0xfffe, 0xffff];
  for (const at of EDGE_ADDRESSES) {
    for (const op of range(12).map((i) => 0x80 + i)) run(regs(), 'C', [...one(op, 5, 7), ...word(at)], IO);
    for (const op of TWO) {
      run(regs({ 0: 0x1234 }), '', [...two(op, 0, 0, 5, 7), ...word(at)], IO);
      run(regs({ 0: 0x1234 }), '', [...two(op, 5, 7, 0, 0), ...word(at)], IO);
    }
  }

  c.section('Words that wrap from FFFF to 0000: pointers, stack and instructions');
  const WRAP = [[0xfffd, 0x71, 0x72, 0x20], [0x0000, 0x40, 0x73], [0x2040, 0x5a, 0xa5]];
  for (const m of [5, 6, 7])
    for (const op of [0x82, 0x89]) run(regs({ 1: m === 6 ? 0x0001 : m === 7 ? 0xfffb : 0xffff }), '', [...one(op, m, 1), 0x00, 0x04], WRAP);
  for (const m of [5, 6]) run(regs({ 1: m === 6 ? 0x0001 : 0xffff }), '', two(0x90, m, 1, 0, 0), WRAP);
  for (const sp of [0x0000, 0x0001, 0x0002]) run(regs({ 6: sp }), '', [0x65, 0x21], []);
  for (const sp of [0xfffe, 0xffff]) run(regs({ 6: sp }), '', [0x75], WRAP);
  for (const pc of [0xfffa, 0xfffb, 0xfffc, 0xfffd, 0xfffe, 0xffff]) {
    run(regs({ 7: pc }), '', [...two(0x90, 1, 7, 5, 7), 0x12, 0x34, 0x20, 0x00], []);
    run(regs({ 7: pc }), '', [...one(0x82, 3, 1), 0x00, 0x04], []);
    run(regs({ 7: pc }), '', [0x00], []);
  }

  c.section('Program: copy a string to the display with SOB');
  // 0000 MOV #0100,R1; MOV #FFDC,R2; MOV #5,R0; 000C MOV (R1),R3; ... writes one byte per cell
  // 000C MOV (R1)+,(R2); INC R2; DEC R1; SOB R0,000C; HLT
  const copy = [
    ...two(0x90, 1, 7, 0, 1), 0x01, 0x00, ...two(0x90, 1, 7, 0, 2), 0xff, 0xdc, ...two(0x90, 1, 7, 0, 0), 0x00, 0x05,
    ...two(0x90, 1, 1, 4, 2), ...one(0x82, 0, 2), ...one(0x83, 0, 1), 0x50, 0x08, 0xf0,
  ];
  c.add(range(8).map(() => 0), 'Z', [[0, ...copy], [0x0100, ...'\0HELLO'].map((x) => (typeof x === 'string' ? x.charCodeAt(0) : x))], 100);

  c.section('Program: recursive sum of 1..5, with JSR and RTS');
  // 0000 MOV #8000,R6; MOV #5,R0; CLR R1; JSR R5,0010; HLT
  // 0010 ADD R0,R1; DEC R0; BEQ +4; JSR R5,0010; RTS R5
  const main = [...two(0x90, 1, 7, 0, 6), 0x80, 0x00, ...two(0x90, 1, 7, 0, 0), 0x00, 0x05, ...one(0x80, 0, 1), 0x65, 0x2f, 0x00, 0x10, 0xf0];
  const recurse = [...two(0xa0, 0, 0, 0, 1), ...one(0x83, 0, 0), 0x32, 0x04, 0x65, 0x2f, 0x00, 0x10, 0x75];
  c.add(range(8).map(() => 0), 'Z', [[0, ...main], [0x0010, ...recurse]], 200);

  c.section('Random programs');
  const opcodes = range(256).filter((op) => op < 0xf0);
  for (const _ of range(600)) {
    const code = range(80).map((i) => (i % 2 ? random(256) : pick(opcodes)));
    const values = range(7).map(() => (random(3) ? random(65536) : pick(EDGES16)));
    c.add([...values, pick([0x0000, 0x1000, 0xffe0])], pick(NZVC), [[0x1000, ...code], [0x0000, ...code.slice(0, 40)], [0xffe0, ...code.slice(40, 72)]], 12);
  }
  return c.items;
}

// --- Assembler sources ---------------------------------------------------

function ramsesSources() {
  const lines = ['NOP', 'HLT', 'nop', 'XYZ', 'LDR', 'LDR A', 'LDR A 256', 'NOT', 'NOT Q', 'LDR PC 10'];
  const operands = ['0', '10', '255', '#0', '#10', '#255', '10,I', '10,X', '255,I', '255,X'];
  for (const r of 'ABX') {
    for (const i of ['NOT', 'NEG', 'SHR']) lines.push(`${i} ${r}`);
    for (const i of ['STR', 'LDR', 'ADD', 'OR', 'AND', 'SUB']) for (const o of operands) lines.push(`${i} ${r} ${o}`);
  }
  for (const i of ['JMP', 'JN', 'JZ', 'JC', 'JSR']) for (const o of operands) lines.push(`${i} ${o}`);
  return lines;
}

function cesarSources() {
  const at = (address, text) => `${h4(address)} ${text}`;
  const lines = [at(0, 'NOP'), at(0, 'HLT'), at(0, 'XYZ'), at(0, 'MOV R1'), at(0, 'INC R8'), at(0, 'JMP R1'), at(0, 'JSR R1, R2')];
  const operands = (r) => [`R${r}`, `(R${r})+`, `-(R${r})`, `5(R${r})`, `(R${r})`, `((R${r})+)`, `(-(R${r}))`, `(300(R${r}))`, '#0', '#300', '#65535', '#-1', '7', '300', '65535'];
  for (const f of subsets('NZVC').filter(Boolean)) lines.push(at(0, `CCC ${f}`), at(0, `SCC ${f}`));
  const branches = 'BR BNE BEQ BPL BMI BVC BVS BCC BCS BGE BLT BGT BLE BHI BLS'.split(' ');
  for (const b of branches) for (const o of [0, 5, 127, 128, 255, -1, -128]) lines.push(at(0, `${b} ${o}`));
  for (const o of [0, 5, 127, -1, -128, 128, 200, 255, -129]) lines.push(at(0, `SOB R${random(8)}, ${o}`));
  // `A` marks an absolute target, as a label does in ArchSims.
  for (const target of [0x1f82, 0x1ffe, 0x2000, 0x2002, 0x2010, 0x2081]) lines.push(at(0x2000, `BR A${target}`));
  for (const target of [0x1f83, 0x1ffe, 0x2000, 0x2002]) lines.push(at(0x2000, `SOB R1, A${target}`));
  for (const r of range(8)) lines.push(at(0, `RTS R${r}`));
  for (const o of operands(3).slice(1)) lines.push(at(0, `JMP ${o}`), at(0, `JSR R5, ${o}`));
  for (const i of 'CLR NOT INC DEC NEG TST ROR ROL ASR ASL ADC SBC'.split(' ')) for (const o of operands(random(8))) lines.push(at(0, `${i} ${o}`));
  for (const i of ['MOV', 'ADD', 'SUB', 'CMP', 'AND', 'OR'])
    for (const s of operands(1)) for (const t of operands(i === 'MOV' ? 6 : 2).slice(0, i === 'MOV' ? 15 : 8)) lines.push(at(0, `${i} ${s}, ${t}`));
  // Numbers at the ends of the range of a word, and past them.
  for (const o of ['#-32768', '#-32769', '#65536', '-32768', '-32769', '65536', '65535(R1)', '65536(R1)', '(65536(R1))', '#99999']) lines.push(at(0, `CLR ${o}`));
  return lines;
}

// --- Main ----------------------------------------------------------------

const NOTE = '# Recorded from the original simulator by oracle/generate.mjs. Do not edit.\n';

function record(machine, items) {
  const program = build(machine);
  const cases = items.filter((item) => item.line);
  const answers = ask(program, cases.map((item) => item.line));
  let next = 0;
  const text = items.map((item) => (item.title ? `\n# ${item.title}\n` : `${item.line} > ${answers[next++]}\n`));
  const name = machine.toLowerCase();
  writeFileSync(join(vectors, `${name}.txt`), NOTE + text.join(''));
  execFileSync(program, ['mem', join(vectors, `${name}.mem`)]);
  console.log(`${name}: ${cases.length} cases`);
  return program;
}

function recordSources(program, machine, lines) {
  const answers = ask(program, lines, ['asm']);
  writeFileSync(join(vectors, `${machine}-assembler.txt`), NOTE + '\n' + lines.map((l, i) => `${l} > ${answers[i]}\n`).join(''));
  console.log(`${machine} assembler: ${lines.length} lines`);
}

mkdirSync(vectors, { recursive: true });
record('Neander', accumulatorCases(false));
record('Ahmes', accumulatorCases(true));
recordSources(record('Ramses', ramsesCases()), 'ramses', ramsesSources());
recordSources(record('Cesar', cesarCases()), 'cesar', cesarSources());
