/* Lumen import suite - browser hooks, installed before the page's own scripts.
 * Records console errors/warnings, uncaught errors and the Shiny replies the
 * story receives (uploads / folder loads) in window.__lp. Read-only: it never
 * changes what the story does. */
(function () {
  if (window.__lp) return;
  var lp = window.__lp = { errors: [], warnings: [], msgs: [], t0: Date.now() };
  function str(a) {
    try {
      if (a instanceof Error) return a.name + ': ' + a.message;
      if (a && typeof a === 'object') return JSON.stringify(a).slice(0, 500);
      return String(a);
    } catch (e) { return String(a); }
  }
  var ce = console.error, cw = console.warn;
  console.error = function () { lp.errors.push('console.error: ' + [].map.call(arguments, str).join(' ')); return ce.apply(console, arguments); };
  console.warn = function () { lp.warnings.push('console.warn: ' + [].map.call(arguments, str).join(' ')); return cw.apply(console, arguments); };
  window.addEventListener('error', function (e) {
    if (e && e.target && e.target !== window && e.target.tagName) { lp.errors.push('resource failed: ' + (e.target.src || e.target.href || e.target.tagName)); return; }
    lp.errors.push('uncaught: ' + (e.message || str(e.error)) + (e.filename ? ' @' + String(e.filename).split('/').pop() + ':' + e.lineno : ''));
  }, true);
  window.addEventListener('unhandledrejection', function (e) { lp.errors.push('unhandled rejection: ' + str(e.reason)); });
  function wrap() {
    var L = window.LumenStory;
    if (L && !L.__lpWrapped && typeof L.onShinyMessage === 'function') {
      var orig = L.onShinyMessage;
      L.onShinyMessage = function (m) {
        lp.msgs.push({ ok: !!(m && m.ok), message: (m && m.message) || null, nonce: (m && m.nonce) || null,
          json: (m && m.json) || null, at: Date.now() - lp.t0 });
        return orig.apply(this, arguments);
      };
      L.__lpWrapped = true;
    }
  }
  var iv = setInterval(wrap, 50);
  document.addEventListener('DOMContentLoaded', wrap);
  window.addEventListener('load', function () { wrap(); setTimeout(function () { clearInterval(iv); }, 8000); });
})();
