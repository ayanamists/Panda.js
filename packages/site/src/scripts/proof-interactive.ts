import type { ProofState } from '../lib/proofs/schema.js';

interface ProofPayload {
  prover: string;
  version: string;
  raw: string;
  states: ProofState[];
}

function escapeHtml(text: string): string {
  return text
    .replace(/&/g, '&amp;')
    .replace(/</g, '&lt;')
    .replace(/>/g, '&gt;')
    .replace(/"/g, '&quot;');
}

function renderStateHtml(state: ProofState): string {
  const parts: string[] = [];

  if (state.tactic) {
    const lineHtml = state.line ? `<span class="pf-state-line">L${state.line}</span>` : '';
    parts.push(`<div class="pf-state-tactic">${lineHtml}<code>${escapeHtml(state.tactic)}</code></div>`);
  }

  if (state.goals.length === 0 && state.messages.length === 0) {
    parts.push('<div class="pf-goals-done">Goals accomplished ✓</div>');
  }

  for (const goal of state.goals) {
    const inner: string[] = [];
    if (goal.name) {
      inner.push(`<div class="pf-goal-case">case ${escapeHtml(goal.name)}</div>`);
    }
    for (const hyp of goal.hypotheses) {
      const val = hyp.value ? ` := <span class="pf-hyp-val">${escapeHtml(hyp.value)}</span>` : '';
      inner.push(
        `<div class="pf-hyp"><span class="pf-hyp-name">${escapeHtml(hyp.names.join(' '))}</span> : <span class="pf-hyp-type">${escapeHtml(hyp.type)}</span>${val}</div>`,
      );
    }
    inner.push(
      `<div class="pf-goal-turnstile"><span class="pf-turnstile">${escapeHtml(goal.goalPrefix ?? '⊢ ')}</span><span class="pf-goal-conclusion">${escapeHtml(goal.conclusion)}</span></div>`,
    );
    parts.push(`<div class="pf-goal">${inner.join('')}</div>`);
  }

  for (const msg of state.messages) {
    parts.push(
      `<div class="pf-msg pf-msg-${escapeHtml(msg.severity)}">${escapeHtml(msg.text)}</div>`,
    );
  }

  return parts.join('');
}

function initProofBlock(root: HTMLElement) {
  if (root.dataset.proofBound === 'true') return;
  root.dataset.proofBound = 'true';

  const dataScript = root.querySelector<HTMLScriptElement>('script.pf-data');
  if (!dataScript?.textContent) return;

  let payload: ProofPayload;
  try {
    payload = JSON.parse(dataScript.textContent) as ProofPayload;
  } catch {
    return;
  }

  const infoviewBody = root.querySelector<HTMLElement>('[data-proof-infoview-body]');
  const counterEl = root.querySelector<HTMLElement>('[data-proof-counter]');
  const prevBtn = root.querySelector<HTMLButtonElement>('[data-proof-prev]');
  const nextBtn = root.querySelector<HTMLButtonElement>('[data-proof-next]');
  const modeBtn = root.querySelector<HTMLButtonElement>('[data-proof-toggle-mode]');
  const copyBtn = root.querySelector<HTMLButtonElement>('[data-proof-copy]');
  const tooltipEl = root.querySelector<HTMLElement>('[data-proof-tooltip]');

  let activeState = 0;

  const setActiveState = (idx: number) => {
    if (payload.states.length === 0) return;
    const clamped = ((idx % payload.states.length) + payload.states.length) % payload.states.length;
    activeState = clamped;

    root.querySelectorAll<HTMLElement>('.pf-active').forEach((el) => el.classList.remove('pf-active'));
    root
      .querySelectorAll<HTMLElement>(`[data-state-id="${clamped}"]`)
      .forEach((el) => el.classList.add('pf-active'));

    if (infoviewBody) {
      infoviewBody.innerHTML = renderStateHtml(payload.states[clamped]);
    }
    if (counterEl) {
      counterEl.textContent = `${clamped + 1} / ${payload.states.length}`;
    }
  };

  if (payload.states.length > 0) {
    setActiveState(0);
  }

  const renderAllInline = () => {
    root.querySelectorAll('.pf-inline-state').forEach((el) => el.remove());
    if (root.dataset.proofMode !== 'inline') return;

    const shown = new Set<number>();
    root.querySelectorAll<HTMLElement>('.pf-line[data-state-id]').forEach((lineEl) => {
      const id = Number(lineEl.dataset.stateId);
      if (Number.isNaN(id) || shown.has(id) || !payload.states[id]) return;
      shown.add(id);
      const box = document.createElement('div');
      box.className = 'pf-inline-state';
      box.innerHTML = renderStateHtml(payload.states[id]);
      lineEl.insertAdjacentElement('afterend', box);
    });
  };

  renderAllInline();

  // Click or keyboard select any tactic token or interactive line
  root.addEventListener('click', (event) => {
    const target = event.target as HTMLElement | null;
    if (!target) return;

    const stateEl = target.closest<HTMLElement>('[data-state-id]');
    if (stateEl && root.contains(stateEl)) {
      const id = Number(stateEl.dataset.stateId);
      if (!Number.isNaN(id)) {
        setActiveState(id);
      }
    }
  });

  root.addEventListener('keydown', (event) => {
    const target = event.target as HTMLElement | null;
    if (!target) return;

    if (event.key === 'Enter' || event.key === ' ') {
      const stateEl = target.closest<HTMLElement>('[data-state-id]');
      if (stateEl && root.contains(stateEl)) {
        event.preventDefault();
        const id = Number(stateEl.dataset.stateId);
        if (!Number.isNaN(id)) setActiveState(id);
      }
    } else if (event.key === 'ArrowDown' || event.key === 'ArrowRight') {
      if (payload.states.length > 0 && target.closest('.proof-code-pane, .pf-infoview')) {
        event.preventDefault();
        setActiveState(activeState + 1);
      }
    } else if (event.key === 'ArrowUp' || event.key === 'ArrowLeft') {
      if (payload.states.length > 0 && target.closest('.proof-code-pane, .pf-infoview')) {
        event.preventDefault();
        setActiveState(activeState - 1);
      }
    }
  });

  prevBtn?.addEventListener('click', () => setActiveState(activeState - 1));
  nextBtn?.addEventListener('click', () => setActiveState(activeState + 1));

  modeBtn?.addEventListener('click', () => {
    const nextMode = root.dataset.proofMode === 'inline' ? 'interactive' : 'inline';
    root.dataset.proofMode = nextMode;
    modeBtn.setAttribute('aria-pressed', nextMode === 'inline' ? 'true' : 'false');
    modeBtn.textContent = nextMode === 'inline' ? 'Interactive' : 'Show all goals';
    renderAllInline();
  });

  copyBtn?.addEventListener('click', async () => {
    try {
      await navigator.clipboard.writeText(payload.raw);
      copyBtn.textContent = 'Copied';
      setTimeout(() => {
        copyBtn.textContent = 'Copy';
      }, 1500);
    } catch {
      copyBtn.textContent = 'Failed';
    }
  });

  // Hover type / docstring tooltip
  if (tooltipEl) {
    const showTooltip = (tok: HTMLElement) => {
      const text = tok.dataset.hover;
      if (!text) return;
      tooltipEl.textContent = text;
      tooltipEl.hidden = false;

      const rootRect = root.getBoundingClientRect();
      const tokRect = tok.getBoundingClientRect();
      const left = Math.max(8, Math.min(tokRect.left - rootRect.left, rootRect.width - 260));
      const top = tokRect.bottom - rootRect.top + 6;
      tooltipEl.style.left = `${left}px`;
      tooltipEl.style.top = `${top}px`;
    };

    const hideTooltip = () => {
      tooltipEl.hidden = true;
    };

    root.addEventListener('pointerover', (event) => {
      const tok = (event.target as HTMLElement | null)?.closest<HTMLElement>('[data-hover]');
      if (tok && root.contains(tok)) {
        showTooltip(tok);
      }
    });

    root.addEventListener('pointerout', (event) => {
      const tok = (event.target as HTMLElement | null)?.closest<HTMLElement>('[data-hover]');
      if (tok && root.contains(tok)) {
        hideTooltip();
      }
    });

    root.addEventListener('focusin', (event) => {
      const tok = (event.target as HTMLElement | null)?.closest<HTMLElement>('[data-hover]');
      if (tok && root.contains(tok)) showTooltip(tok);
    });

    root.addEventListener('focusout', hideTooltip);
  }
}

export function initAllProofBlocks() {
  document.querySelectorAll<HTMLElement>('.proof-block').forEach(initProofBlock);
}

if (typeof document !== 'undefined') {
  document.addEventListener('astro:page-load', initAllProofBlocks);
  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', initAllProofBlocks);
  } else {
    initAllProofBlocks();
  }
}
