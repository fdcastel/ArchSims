<script lang="ts">
  import { tick } from 'svelte';
  import type { Editor } from './editor.svelte';

  interface Props {
    editor: Editor;
    onClose: () => void;
  }

  let { editor, onClose }: Props = $props();

  let box: HTMLDivElement | null = $state(null);
  let textarea: HTMLTextAreaElement | null = $state(null);
  const text = $derived(editor.text ?? '');
  const lines = $derived(text.split('\n'));
  const errorLine = $derived(editor.error?.line);

  export function focus(): void {
    textarea?.focus();
    textarea?.setSelectionRange(0, 0);
  }

  /** Scrolls a line into view, once the page has the current text. */
  function reveal(line: number): void {
    const row = box?.querySelectorAll<HTMLElement>('.ed-line')[line - 1];
    if (!box || !row) return;
    const lowest = row.offsetTop;
    const highest = lowest + row.offsetHeight - box.clientHeight;
    box.scrollTop = Math.min(lowest, Math.max(highest, box.scrollTop));
  }

  async function handleInput(event: Event): Promise<void> {
    const { value, selectionStart } = event.currentTarget as HTMLTextAreaElement;
    editor.change(value);
    await tick(); // the box was too short for a new line at the end
    reveal(value.slice(0, selectionStart).split('\n').length);
  }

  async function assemble(): Promise<void> {
    editor.assemble();
    await tick();
    if (errorLine === undefined) return onClose();
    if (!textarea) return;
    const start = lines.slice(0, errorLine - 1).join('\n').length + (errorLine > 1 ? 1 : 0);
    textarea.focus();
    textarea.setSelectionRange(start, start);
    reveal(errorLine);
    box!.scrollLeft = 0;
  }

  async function cancel(): Promise<void> {
    editor.cancel();
    await tick();
    if (editor.text === null) onClose();
  }

  function handleKey(event: KeyboardEvent): void {
    if (event.key !== 'Enter' || event.isComposing) return;
    if (event.ctrlKey || event.metaKey) {
      event.preventDefault();
      void assemble();
      return;
    }
    // A new line starts below the text of the line above it.
    const { value, selectionStart } = event.currentTarget as HTMLTextAreaElement;
    const line = value.slice(value.lastIndexOf('\n', selectionStart - 1) + 1, selectionStart);
    const indentation = /^[ \t]*/.exec(line)![0];
    if (!indentation) return;
    event.preventDefault();
    // Deprecated, but the only way to insert text that Ctrl+Z can undo.
    document.execCommand('insertText', false, `\n${indentation}`);
  }
</script>

<!-- The lines below the text box give it its size, the line numbers and the
     mark of the error, so the box never scrolls by itself: `.ed` does. -->
<div class="ed" bind:this={box}>
  <div class="ed-page">
    {#each lines as line, i (i)}
      <div class={['ed-line', { 'ed-error': i + 1 === errorLine }]} aria-hidden="true">
        <span class="ed-ln">{i + 1}</span><span class="ed-ghost">{line || ' '}</span>
      </div>
    {/each}
    <textarea
      bind:this={textarea}
      value={text}
      oninput={handleInput}
      onkeydown={handleKey}
      wrap="off"
      spellcheck="false"
      autocomplete="off"
      autocapitalize="off"
      aria-label="Program source"
      aria-invalid={errorLine !== undefined}
      aria-describedby="ed-message"></textarea>
  </div>
</div>
<div id="ed-message" role="alert">
  {#if editor.error}<p class="ed-message">{editor.error.message}</p>{/if}
</div>
<div class="src-buttons">
  <button type="button" class="src-btn src-btn-go" title="Ctrl+Enter" onclick={assemble}>
    ASSEMBLE
  </button>
  <button type="button" class="src-btn" onclick={cancel}>CANCEL</button>
</div>

<style>
  .ed {
    --gutter: 40px;
    height: var(--list-height);
    box-sizing: border-box;
    overflow: auto;
    margin-top: 6px;
    background: var(--readout-bg);
    border: 1px solid var(--accent);
    border-radius: 4px;
    font-size: 11px;
    line-height: 18px;
    letter-spacing: 0.04em;
  }
  .ed-page {
    position: relative;
    width: max-content;
    min-width: 100%;
    min-height: 100%;
  }
  .ed-line {
    display: flex; /* tabs count from the start of the text, as in the text box */
    white-space: pre;
    padding-right: 24px;
  }
  .ed-ln {
    flex: 0 0 var(--gutter);
    box-sizing: border-box;
    padding-right: 10px;
    text-align: right;
    color: var(--silk-dim);
  }
  .ed-ghost {
    visibility: hidden;
  }
  .ed-error {
    background: rgba(239, 68, 68, 0.25);
  }
  .ed-error .ed-ln {
    color: #ffd0d0;
    font-weight: 700;
  }
  textarea {
    position: absolute;
    inset: 0 0 0 var(--gutter);
    box-sizing: border-box;
    width: calc(100% - var(--gutter));
    height: 100%;
    margin: 0;
    padding: 0;
    border: 0;
    outline: none;
    resize: none;
    overflow: hidden;
    background: transparent;
    color: var(--silk);
    caret-color: var(--accent);
    font: inherit;
    letter-spacing: inherit;
    white-space: pre;
  }
  .ed-message {
    margin: 8px 0 0;
    padding: 4px 10px;
    font-size: 11px;
    color: #ffd0d0;
    border-left: 2px solid var(--red);
  }
  /* iOS zooms the page when a text box with smaller letters gets the focus. */
  @media (max-width: 640px) {
    .ed {
      font-size: 16px;
      line-height: 24px;
    }
  }
</style>
