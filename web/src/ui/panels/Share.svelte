<script lang="ts">
  interface Props {
    link: () => Promise<string>;
    class: string;
  }

  let { link, class: className }: Props = $props();

  let copied = $state(false);

  async function copy(): Promise<void> {
    const url = await link();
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
  class={className}
  title="Copies a link that opens this program."
  onclick={copy}
>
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
