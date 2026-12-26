<script lang="ts">
  interface Props {
    link: () => Promise<string>;
  }

  let { link }: Props = $props();

  let copied = $state(false);

  async function share(): Promise<void> {
    const url = await link();
    // Phones have a menu that sends the link to another app. Computers may have
    // one too, but there a copy is what people expect.
    if (matchMedia('(pointer: coarse)').matches && navigator.canShare?.({ url })) {
      try {
        return await navigator.share({ title: document.title, url });
      } catch (e) {
        if (e instanceof DOMException && e.name === 'AbortError') return; // closed the menu
      }
    }
    try {
      await navigator.clipboard.writeText(url);
      copied = true;
      setTimeout(() => (copied = false), 3000);
    } catch {
      prompt('Copy this link:', url); // the browser does not let the page copy
    }
  }
</script>

<button
  type="button"
  class="program-btn"
  title="Gives you a link that opens this program."
  onclick={share}
>
  <svg viewBox="0 0 16 16" width="11" height="11" aria-hidden="true">
    <g fill="currentColor">
      <circle cx="12.5" cy="3" r="2.3" /><circle cx="3.5" cy="8" r="2.3" />
      <circle cx="12.5" cy="13" r="2.3" />
    </g>
    <path d="M12.5 3 3.5 8l9 5" fill="none" stroke="currentColor" stroke-width="1.4" />
  </svg>
  SHARE
</button>
<span class="link-status" role="status">{copied ? 'Link copied' : ''}</span>

<style>
  .link-status {
    align-self: center;
    font-size: 10px;
    color: var(--accent);
  }
</style>
