<script lang="ts">
  import { assembleProgram } from '../../assemblers/cesar';
  import {
    CesarAddressMode,
    CesarAddressModeMask,
    cesarDisassembleInstruction,
    CesarInstruction,
    CesarInstructionMask,
    CesarKeyboardMemoryAddress,
    CesarRegisterMask,
    cesarRegistersReset,
    cesarStep,
    createCesarCpu,
  } from '../../core/cesar';
  import DisplayPanel from './DisplayPanel.svelte';
  import KeyboardInput from './KeyboardInput.svelte';
  import MachinePanel from './MachinePanel.svelte';
  import RegisterTile from './RegisterTile.svelte';
  import SourceView from './SourceView.svelte';
  import StackPanel from './StackPanel.svelte';
  import { fmtBin8, fmtHex2, fmtHex4 } from './format';
  import { createMachine } from './machine.svelte';
  import { operandOrigins } from './operand-origins';
  import { sobLoopRegisters } from './sob-loops';
  import type { BitGroup, FlagSpec, MemoryArrow, OperandRow } from './types';

  const machine = createMachine({
    name: 'cesar',
    cpu: createCesarCpu(),
    step: cesarStep,
    resetRegisters: cesarRegistersReset,
    programCounter: (registers) => registers.r[7] ?? 0,
    disassemble: cesarDisassembleInstruction,
    assemble: assembleProgram,
  });

  const view = $derived(machine.view);
  const regs = $derived(view.registers);
  const r = $derived(regs.r);
  const ir = $derived(regs.instructionRegister);
  const firstOp = $derived(ir.data[0] ?? 0);
  const secondOp = $derived(ir.data[1] ?? 0);
  const instruction = $derived(firstOp & CesarInstructionMask);
  const irSize = $derived(ir.data.length);
  const pc = $derived(view.pc);

  // Memory pager: follow PC unless the user chose a page.
  let chosenPage: number | null = $state(null);
  const page = $derived(chosenPage ?? pc >>> 8);
  const PAGES = [0x00, 0x01, 0x02, 0x10, 0x20, 0x40, 0x80, 0xfe, 0xff];

  // R6 starts at 0. Show the stack once the program uses it, until the next reset.
  let stackUsed = $state(false);
  $effect(() => {
    if (r[6] !== 0) stackUsed = true;
    else if (view.steps === 0) stackUsed = false;
  });

  const sourceMode = $derived((firstOp << 2) & CesarAddressModeMask);
  const sourceReg = $derived((((firstOp & 0x01) << 2) | (secondOp >>> 6)) & CesarRegisterMask);
  const targetMode = $derived(secondOp & CesarAddressModeMask);
  const targetReg = $derived(secondOp & CesarRegisterMask);
  // The keyboard, as in the original: bit 7 of the first byte says that there is
  // a key in the second byte. The program clears it to accept the next key.
  const keyboardStatus = $derived(view.bytes[CesarKeyboardMemoryAddress] ?? 0);
  function pressKey(key: number): void {
    machine.poke(CesarKeyboardMemoryAddress, keyboardStatus | 0x80);
    machine.poke(CesarKeyboardMemoryAddress + 1, key);
  }

  const targetAddress = $derived(
    ir.targetOperand.kind === 'addr' ? ir.targetOperand.address : null,
  );

  const modeName = (mode: number): string => {
    switch (mode) {
      case CesarAddressMode.Register:
        return 'REG';
      case CesarAddressMode.RegPostInc:
        return '(R)+';
      case CesarAddressMode.RegPreDec:
        return '-(R)';
      case CesarAddressMode.Indexed:
        return 'N(R)';
      case CesarAddressMode.RegisterIndirect:
        return '(R)';
      case CesarAddressMode.RegPostIncIndirect:
        return '((R)+)';
      case CesarAddressMode.RegPreDecIndirect:
        return '(-(R))';
      case CesarAddressMode.IndexedIndirect:
        return '(N(R))';
      default:
        return '?';
    }
  };

  const isSob = $derived(instruction === CesarInstruction.Sob);
  const isBranch = $derived(isSob || instruction === CesarInstruction.Br);
  // Bytes from the next instruction to the target. SOB subtracts its offset.
  const displacement = $derived(((secondOp << 24) >> 24) * (isSob ? -1 : 1));

  const isTwoOperand = $derived(
    instruction === CesarInstruction.Mov ||
      instruction === CesarInstruction.Add ||
      instruction === CesarInstruction.Sub ||
      instruction === CesarInstruction.Cmp ||
      instruction === CesarInstruction.And ||
      instruction === CesarInstruction.Or,
  );

  const groups = $derived.by<BitGroup[]>(() => {
    const groupsArr: BitGroup[] = [
      {
        label: 'I I I I',
        bits: (firstOp & 0xf0) >>> 4,
        width: 4,
        subLabel: view.instruction?.text.split(' ')[0] ?? '—',
        color: 'I',
      },
    ];
    if (isTwoOperand) {
      groupsArr.push({
        label: 'S S S',
        bits: (((firstOp & 0x0f) << 2) | (secondOp >>> 6)) & 0x3f,
        width: 6,
        subLabel: `${modeName(sourceMode)} R${sourceReg}`,
        color: 'S',
      });
      groupsArr.push({
        label: 'T T T',
        bits: secondOp & 0x3f,
        width: 6,
        subLabel: `${modeName(targetMode)} R${targetReg}`,
        color: 'T',
      });
    } else if (irSize >= 2) {
      groupsArr.push({
        label: 'sub',
        bits: firstOp & 0x0f,
        width: 4,
        subLabel: 'sub-op',
        color: 'M',
      });
      groupsArr.push(
        isBranch
          ? {
              label: 'offset',
              bits: secondOp,
              width: 8,
              subLabel: String(displacement),
              color: 'T',
            }
          : {
              label: 'T T T',
              bits: secondOp & 0x3f,
              width: 6,
              subLabel: `${modeName(targetMode)} R${targetReg}`,
              color: 'T',
            },
      );
    } else {
      groupsArr.push({
        label: '- - - -',
        bits: firstOp & 0x0f,
        width: 4,
        subLabel: '—',
        color: 'M',
      });
    }
    return groupsArr;
  });

  // From the instruction to the address of each operand, in the colours of the IR.
  const arrows = $derived.by<MemoryArrow[]>(() => {
    if (!view.instruction) return [];
    const origins = operandOrigins(view.instruction.address, firstOp, secondOp);
    const result: MemoryArrow[] = [];
    if (ir.sourceOperand.kind === 'addr') {
      const to = ir.sourceOperand.address;
      const label = modeName(sourceMode);
      result.push({ from: origins.source, to, label, color: '#4ec2b4', otherSide: true });
    }
    if (targetAddress !== null) {
      const label = modeName(targetMode);
      result.push({ from: origins.target, to: targetAddress, label, color: '#d6864e' });
    }
    return result;
  });

  const operands = $derived.by<OperandRow[]>(() => {
    const rows: OperandRow[] = [{ key: 'OPCODE', value: fmtHex2(firstOp), hint: fmtBin8(firstOp) }];
    if (irSize >= 2) {
      rows.push({ key: 'BYTE-2', value: fmtHex2(secondOp), hint: fmtBin8(secondOp) });
    }
    const src = ir.sourceOperand;
    if (src.kind === 'addr') {
      rows.push({
        key: 'SRC EFF',
        value: fmtHex4(src.address),
        hint: `→ MEM[${fmtHex4(src.address)}]`,
      });
    } else if (src.kind === 'reg') {
      rows.push({
        key: 'SRC',
        value: `R${src.register}`,
        hint: `= ${fmtHex4(r[src.register] ?? 0)}`,
      });
    }
    const tgt = ir.targetOperand;
    if (tgt.kind === 'addr') {
      rows.push({
        key: 'TGT EFF',
        value: fmtHex4(tgt.address),
        hint: `→ MEM[${fmtHex4(tgt.address)}]`,
      });
    } else if (tgt.kind === 'reg') {
      rows.push({
        key: 'TGT',
        value: `R${tgt.register}`,
        hint: `= ${fmtHex4(r[tgt.register] ?? 0)}`,
      });
    }
    return rows;
  });

  const { flag } = machine;
  const flags = $derived<FlagSpec[]>([
    { label: 'N', sub: 'neg', ...flag('negative') },
    { label: 'Z', sub: 'zero', ...flag('zero') },
    { label: 'V', sub: 'ovfl', ...flag('overflow') },
    { label: 'C', sub: 'carry', ...flag('carry') },
    { label: 'HLT', sub: 'halt', ...flag('halted'), red: true },
  ]);

  // List 96 bytes around PC, so the PC row is always in it.
  const windowStart = $derived(Math.max(0, pc - 16) & 0xfff0);

  const activeRegs = $derived.by(() => {
    const active = new Set([7]);
    for (const operand of [ir.sourceOperand, ir.targetOperand]) {
      if (operand.kind === 'reg') active.add(operand.register);
    }
    const usesStack = instruction === CesarInstruction.Jsr || instruction === CesarInstruction.Rts;
    if (usesStack) active.add(6);
    if (usesStack || isSob) active.add(firstOp & CesarRegisterMask);
    return active;
  });
  const REGISTER_HINTS: Record<number, string> = { 6: 'SP', 7: 'PC' };

  const loopRegisters = $derived(sobLoopRegisters(view.bytes, pc));
  /** The passes left in a SOB loop, with the current one: 0 - 1 is not 0, so 0 is the most. */
  const passesLeft = (value: number): number => value || 65536;
</script>

<MachinePanel
  {machine}
  title="CESAR"
  sub="16-BIT · 8 REGS · 8 ADDRESSING MODES · 64 KIB"
  serial="SN-0512 / AP-1991"
  rightColumn="22rem"
  {flags}
  flagsTitle="FLAGS · N Z V C"
  {groups}
  {operands}
  operandRows={4}
  effectiveAddress={targetAddress}
  {arrows}
  moreViews={{ stack: 'STACK', keyboard: 'KEYS' }}
  disassembly={machine.disassembly(windowStart, windowStart + 96)}
  pageStart={page * 256}
  memoryTitle={`MEMORY · ${fmtHex2(page)}xx`}
  mmioRange={{ lo: CesarKeyboardMemoryAddress, hi: 0xffff }}
>
  {#snippet registers()}
    <div class="tiles tiles-cesar">
      {#each r as value, i (i)}
        <RegisterTile
          name={`R${i}`}
          {value}
          width={16}
          active={activeRegs.has(i)}
          hint={loopRegisters.has(i)
            ? `loop · ${passesLeft(value)} left`
            : (REGISTER_HINTS[i] ?? '')}
          shortHint={loopRegisters.has(i) ? `×${passesLeft(value)}` : REGISTER_HINTS[i]}
        />
      {/each}
    </div>
  {/snippet}
  {#snippet aboveMemory()}
    <div class="mem-head-extra" data-view="memory">
      <span class="mem-page-k">PAGE</span>
      <div class="mem-page-row">
        {#each PAGES as p (p)}
          <button
            type="button"
            class={['mem-page-btn', { 'mem-page-on': chosenPage === p }]}
            onclick={() => (chosenPage = p)}
          >
            {fmtHex2(p)}xx
          </button>
        {/each}
        <button
          type="button"
          class={['mem-page-btn', { 'mem-page-on': chosenPage === null }]}
          onclick={() => (chosenPage = null)}
          title="Follow R7 (PC)"
        >
          ↦PC
        </button>
      </div>
    </div>
  {/snippet}
  {#snippet belowMemory()}
    <DisplayPanel bytes={view.bytes} lastWrite={view.lastWrite} />
    <KeyboardInput onSubmit={pressKey} busy={(keyboardStatus & 0x80) !== 0} />
  {/snippet}
  {#snippet belowDisassembly()}
    <StackPanel bytes={view.bytes} sp={r[6] ?? 0} depth={8} showEmpty={stackUsed} />
    <SourceView {machine} />
  {/snippet}
</MachinePanel>

<style>
  /* Two columns: four leave about 64px per tile, and a 4-digit hex readout
     needs about 124px. */
  .tiles-cesar {
    gap: 8px;
  }
  /* POC's Cesar-specific readout sizing: 16-bit words carry twice the digits of
     the 8-bit machines, so the XL segment steps down 42px → 26px and the tile
     chrome tightens. Needs :global() to cross into Segmented/RegisterTile. */
  .tiles-cesar :global(.seg-xl) {
    font-size: 26px;
    letter-spacing: 0.1em;
  }
  .tiles-cesar :global(.reg-tile) {
    padding: 8px 10px;
  }
  .tiles-cesar :global(.reg-head) {
    margin-bottom: 2px;
  }
  .tiles-cesar :global(.reg-value) {
    padding: 2px 0 4px;
  }
  .tiles-cesar :global(.reg-sub-key) {
    font-size: 8px;
  }
  .mem-head-extra {
    display: flex;
    align-items: center;
    gap: 10px;
    font-size: 9px;
    letter-spacing: 0.2em;
    color: var(--silk-dim);
  }
  .mem-page-k {
    color: var(--silk-etch);
    font-weight: 700;
  }
  .mem-page-row {
    display: flex;
    gap: 4px;
    flex-wrap: wrap;
  }
  .mem-page-btn {
    background: rgba(0, 0, 0, 0.3);
    border: 1px solid var(--chassis-edge);
    color: var(--silk-dim);
    font-family: inherit;
    font-size: 9px;
    letter-spacing: 0.12em;
    min-height: 24px;
    padding: 3px 6px;
    border-radius: 3px;
    cursor: pointer;
  }
  .mem-page-btn:hover {
    color: var(--silk);
  }
  .mem-page-btn.mem-page-on {
    background: var(--accent);
    color: #0a0806;
    border-color: var(--accent);
  }
</style>
