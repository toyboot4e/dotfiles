// ==UserScript==
// @name         GitHub: save comment and keep editing
// @namespace    dotfiles
// @version      0.4.1
// @downloadURL  https://raw.githubusercontent.com/toyboot4e/dotfiles/main/browser/userscripts/github-save-keep-editing.user.js
// @updateURL    https://raw.githubusercontent.com/toyboot4e/dotfiles/main/browser/userscripts/github-save-keep-editing.user.js
// @description  Ctrl/Cmd+S saves the comment being edited, then reopens the editor at the same caret. Pins Cancel / Update comment to the bottom of the window.
// @match        https://github.com/*
// @run-at       document-idle
// @grant        none
// ==/UserScript==

(() => {
  'use strict';

  const SAVE_LABEL = /^(update comment|update|save|save changes)$/i;
  const MENU_LABEL = /actions|options|more/i;
  const ANCHOR_ID = /^(issue|issuecomment|discussion_r|discussioncomment|pullrequestreview)-\d+$/;
  // The issue body's menu button is named through aria-labelledby, so MENU_LABEL cannot match it.
  const ISSUE_MENU = '[data-testid="comment-header-hamburger"], [data-telemetry-action="issues.body.open_actions_menu"]';
  const ISSUE_ROOT = '[data-testid^="timeline-row-border-"], [data-testid="issue-viewer-issue-container"]';
  const TIMEOUT = 10000;

  const visible = (el) => !!el && el.isConnected && el.getClientRects().length > 0;
  const label = (el) => el.textContent.trim().replace(/\s+/g, ' ');
  const sleep = (ms) => new Promise((r) => setTimeout(r, ms));

  async function until(pred, timeout = TIMEOUT) {
    const end = Date.now() + timeout;
    for (;;) {
      const v = pred();
      if (v) return v;
      if (Date.now() > end) return null;
      await sleep(50);
    }
  }

  function ancestorWith(el, find) {
    for (let a = el.parentElement; a; a = a.parentElement) {
      const hit = find(a);
      if (hit) return [a, hit];
    }
    return [null, null];
  }

  const saveButtonIn = (root) =>
    [...root.querySelectorAll('button')].find((b) => visible(b) && !b.disabled && SAVE_LABEL.test(label(b)));

  // The classic UI keeps a hidden edit button in the comment; the React UI needs its kebab menu.
  // The editor's own toolbar has popup buttons too, hence `outside`.
  function editTriggerIn(root, outside) {
    const ok = (el) => !(outside && outside.contains(el));
    const classic = [...root.querySelectorAll('.js-comment-edit-button')].find(ok);
    if (classic) return classic;
    const issueMenu = [...root.querySelectorAll(ISSUE_MENU)].find((el) => ok(el) && visible(el));
    if (issueMenu || root.matches(ISSUE_ROOT)) return issueMenu;
    return [...root.querySelectorAll('[aria-haspopup]')].find(
      (b) => ok(b) && visible(b) && MENU_LABEL.test(b.getAttribute('aria-label') || ''),
    );
  }

  async function reopen(currentRoot) {
    // The React UI closes the editor at once but keeps the menu button disabled until the save request finishes.
    const trigger = await until(() => {
      const root = currentRoot();
      const el = root && editTriggerIn(root);
      return el && !el.disabled && el;
    });
    if (!trigger) return null;
    trigger.click();
    if (!trigger.classList.contains('js-comment-edit-button')) {
      const item = await until(
        () => [...document.querySelectorAll('[role="menuitem"]')].find((m) => visible(m) && /^edit$/i.test(label(m))),
        3000,
      );
      if (!item) return null;
      item.click();
    }
    return until(() => {
      const root = currentRoot();
      return root && [...root.querySelectorAll('textarea')].find(visible);
    });
  }

  // React only notices a value change through the native setter plus an input event.
  function setValue(ta, value) {
    if (ta.value === value) return;
    Object.getOwnPropertyDescriptor(HTMLTextAreaElement.prototype, 'value').set.call(ta, value);
    ta.dispatchEvent(new Event('input', { bubbles: true }));
  }

  // The comment header with the edit trigger can be hidden while editing, so it is looked up again after the save from
  // the textarea's old ancestors, deepest first.
  function rootFinder(ta) {
    // An issue has one row per comment, named after its node ID. There is no fallback to outer ancestors, which would
    // find another comment's menu and put this text in its editor.
    const row = ta.closest(ISSUE_ROOT);
    if (row) {
      const selector = `[data-testid="${CSS.escape(row.dataset.testid)}"]`;
      return () => document.querySelector(selector);
    }

    const chain = [];
    let anchor = null;
    for (let a = ta.parentElement; a; a = a.parentElement) {
      chain.push(a);
      if (!anchor && ANCHOR_ID.test(a.id)) anchor = a.id;
    }
    return () => {
      const live = anchor && document.getElementById(anchor);
      if (live && editTriggerIn(live)) return live;
      return chain.find((a) => a.isConnected && editTriggerIn(a)) || null;
    };
  }

  // Done here, not in the user style, because CSS cannot match a button by its label and the React UI hashes its class
  // names. The bar is lifted to the editor's child so that sticky has the whole editor to travel in.
  function pinActions(ta) {
    const [, save] = ancestorWith(ta, saveButtonIn);
    if (!save) return;
    let bar = save;
    while (bar.parentElement && !bar.parentElement.contains(ta)) bar = bar.parentElement;
    Object.assign(bar.style, {
      position: 'sticky',
      bottom: '0',
      zIndex: '1',
      background: 'var(--bgColor-default, var(--color-canvas-default))',
    });
  }

  document.addEventListener('focusin', (e) => {
    if (e.target instanceof HTMLTextAreaElement) pinActions(e.target);
  });

  let busy = false;

  window.addEventListener(
    'keydown',
    async (e) => {
      if (e.key.toLowerCase() !== 's' || !(e.ctrlKey || e.metaKey) || e.shiftKey || e.altKey) return;
      const ta = e.target;
      if (!(ta instanceof HTMLTextAreaElement)) return;
      e.preventDefault();
      e.stopPropagation();
      if (busy) return;
      const [, save] = ancestorWith(ta, saveButtonIn);
      if (!save) {
        console.warn('[save-keep-editing] no Update comment button around this textarea');
        return;
      }

      busy = true;
      try {
        const currentRoot = rootFinder(ta);
        const state = {
          value: ta.value,
          start: ta.selectionStart,
          end: ta.selectionEnd,
          scrollTop: ta.scrollTop,
          pageY: window.scrollY,
        };

        save.click();
        if (!(await until(() => !visible(ta)))) {
          console.warn('[save-keep-editing] the editor did not close; the save may have failed');
          return;
        }

        const next = await reopen(currentRoot);
        if (!next) {
          console.warn('[save-keep-editing] saved, but could not reopen the editor');
          return;
        }
        setValue(next, state.value);
        next.focus({ preventScroll: true });
        next.setSelectionRange(state.start, state.end);
        next.scrollTop = state.scrollTop;
        window.scrollTo({ top: state.pageY });
      } finally {
        busy = false;
      }
    },
    true,
  );
  console.debug('[save-keep-editing] loaded');
})();
