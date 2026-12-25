/** Scrolls the list that a row is in, and not the page, until the row and its neighbours show. */
export function keepInView(row: HTMLElement): void {
  const list = row.parentElement!;
  const view = list.getBoundingClientRect();
  const { top, bottom, height } = row.getBoundingClientRect();
  if (top - height < view.top) list.scrollTop += top - height - view.top;
  else if (bottom + height > view.bottom) list.scrollTop += bottom + height - view.bottom;
}
