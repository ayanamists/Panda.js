/**
 * Marginalia Sidenotes Engine
 *
 * Promotes GFM `<section data-footnotes>` items into true Tufte/Bohemian
 * right-margin sidenotes on desktop (`>= 1200px`), vertically aligned with
 * their superscript references with collision avoidance. On narrower screens,
 * tapping any footnote reference toggles an inline gilded drawer right below
 * the referencing block (no jarring jump to the bottom of the page).
 */
export function initSidenotes() {
  const article = document.querySelector<HTMLElement>('.article-prose-body');
  const rail = document.getElementById('sidenotes-rail');
  if (!article || !rail) return;

  const footnoteSection = article.querySelector<HTMLElement>('section[data-footnotes], .footnotes');
  if (!footnoteSection) return;

  if (article.dataset.sidenotesBound === 'true') return;
  article.dataset.sidenotesBound = 'true';

  const refs = Array.from(article.querySelectorAll<HTMLAnchorElement>('a[data-footnote-ref]'));
  if (refs.length === 0) return;

  // Build map from footnote li id -> cleaned HTML content
  const noteContentMap = new Map<string, string>();
  footnoteSection.querySelectorAll<HTMLLIElement>('ol > li[id]').forEach((li) => {
    const clone = li.cloneNode(true) as HTMLLIElement;
    clone.querySelectorAll('a[data-footnote-backref]').forEach((el) => el.remove());
    noteContentMap.set(li.id, clone.innerHTML.trim());
  });

  if (noteContentMap.size === 0) return;

  // Clear any previous render (idempotent across view transitions)
  rail.innerHTML = '';
  article.querySelectorAll('.inline-sidenote').forEach((el) => el.remove());

  const cards: Array<{ ref: HTMLAnchorElement; card: HTMLElement; inlineBox: HTMLElement }> = [];

  refs.forEach((ref, idx) => {
    const href = ref.getAttribute('href') ?? '';
    const targetId = href.replace(/^#/, '');
    const html = noteContentMap.get(targetId);
    if (!html) return;

    const label = ref.textContent?.trim() || String(idx + 1);

    // Desktop margin card
    const card = document.createElement('aside');
    card.className = 'sidenote-card';
    card.dataset.sidenoteId = targetId;
    card.innerHTML = `<span class="sidenote-num">${label}.</span>${html}`;
    rail.appendChild(card);

    // Mobile inline drawer inserted after the closest block parent
    const blockParent = ref.closest('p, li, blockquote, td') ?? ref.parentElement;
    const inlineBox = document.createElement('div');
    inlineBox.className = 'inline-sidenote';
    inlineBox.hidden = true;
    inlineBox.innerHTML = `<span class="sidenote-num">${label}.</span>${html}`;
    if (blockParent) {
      blockParent.insertAdjacentElement('afterend', inlineBox);
    }

    const setHighlight = (on: boolean) => {
      card.classList.toggle('highlighted', on);
      ref.classList.toggle('active-ref', on);
    };

    ref.addEventListener('pointerenter', () => setHighlight(true));
    ref.addEventListener('pointerleave', () => setHighlight(false));
    card.addEventListener('pointerenter', () => setHighlight(true));
    card.addEventListener('pointerleave', () => setHighlight(false));

    ref.addEventListener('click', (event) => {
      event.preventDefault();
      if (window.innerWidth >= 1200) {
        cards.forEach((c) => {
          c.card.classList.remove('highlighted');
          c.ref.classList.remove('active-ref');
        });
        setHighlight(true);
        card.scrollIntoView({ behavior: 'smooth', block: 'nearest' });
      } else {
        inlineBox.hidden = !inlineBox.hidden;
        ref.classList.toggle('active-ref', !inlineBox.hidden);
      }
    });

    cards.push({ ref, card, inlineBox });
  });

  if (cards.length > 0) {
    footnoteSection.classList.add('sidenotes-promoted');
  }

  const layoutSidenotes = () => {
    if (window.innerWidth < 1200) return;
    const railTop = rail.getBoundingClientRect().top + window.scrollY;
    let minNextTop = 0;

    for (const { ref, card } of cards) {
      const refTop = ref.getBoundingClientRect().top + window.scrollY - railTop;
      const top = Math.max(minNextTop, refTop - 4);
      card.style.top = `${Math.round(top)}px`;
      minNextTop = top + card.offsetHeight + 14;
    }

    rail.style.minHeight = `${Math.ceil(minNextTop)}px`;
  };

  layoutSidenotes();
  if (document.fonts?.ready) {
    document.fonts.ready.then(layoutSidenotes);
  }
  const onResize = () => requestAnimationFrame(layoutSidenotes);
  window.addEventListener('resize', onResize, { passive: true });
  document.addEventListener(
    'astro:before-preparation',
    () => window.removeEventListener('resize', onResize),
    { once: true },
  );
}

if (typeof document !== 'undefined') {
  document.addEventListener('astro:page-load', initSidenotes);
  if (document.readyState !== 'loading') {
    initSidenotes();
  }
}
