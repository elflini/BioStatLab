/* Render only explicitly marked math, including dynamically inserted Shiny UI. */
(function () {
  "use strict";
  let ready = false, busy = false;
  const queue = new Set();
  function scan(root) {
    if (!root || root.nodeType !== 1) return;
    if (root.matches('.lab-math:not([data-math-status])')) queue.add(root);
    root.querySelectorAll('.lab-math:not([data-math-status])').forEach(el => queue.add(el));
    drain();
  }
  async function drain() {
    if (!ready || busy) return;
    busy = true;
    try {
      while (queue.size) {
        const el = queue.values().next().value;
        queue.delete(el);
        if (!el.isConnected || el.dataset.mathStatus || !el.getClientRects().length) continue;
        const tex = el.textContent;
        el.dataset.mathStatus = 'pending';
        try {
          const node = await MathJax.tex2svgPromise(tex, {display: el.dataset.display === 'true'});
          if (node.querySelector('[data-mml-node="merror"]')) throw Error('Invalid TeX');
          if (el.isConnected) {
            el.replaceChildren(node);
            el.dataset.mathStatus = 'rendered';
          }
        } catch (err) {
          el.dataset.mathStatus = 'fallback';
          console.warn('BioStatLab formula:', err);
        }
      }
    } finally { busy = false; }
  }
  window.MathJax = {
    startup: { typeset: false, ready: function () {
      MathJax.startup.defaultReady();
      MathJax.startup.promise.then(function () {
        ready = true;
        scan(document.documentElement);
        drain();
      });
    } },
    svg: {fontCache: 'local'},
    tex: {packages: {'[-]': ['require','autoload','noundefined']}}
  };
  function observe() {
    const observer = new MutationObserver(records => {
      records.forEach(record => record.addedNodes.forEach(scan));
    });
    observer.observe(document.body, {childList:true, subtree:true});
    scan(document.body);
    const refresh = () => requestAnimationFrame(() => scan(document.body));
    document.addEventListener('shown.bs.tab', refresh);
    document.addEventListener('toggle', refresh, true);
    if (window.jQuery) window.jQuery(document).on('shown.bs.tab shiny:connected', refresh);
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded',observe,{once:true});
  else observe();
})();
