/* Lumen import suite - browser hooks, installed before the page's own scripts.
 * Records console errors/warnings, uncaught errors and the Shiny replies the
 * story receives (uploads / folder loads, password answers) in window.__lp. Read-only: it never
 * changes what the story does. */
(function () {
  if (window.__lp) return;
  var lp = window.__lp = { errors: [], warnings: [], msgs: [], auth: [], t0: Date.now() };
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
    // password lock (Shiny): the server's answer to the password, with the study when it is right
    if (L && !L.__lpAuthWrapped && typeof L.onShinyAuth === 'function') {
      var origAuth = L.onShinyAuth;
      L.onShinyAuth = function (m) {
        lp.auth.push({ ok: !!(m && m.ok), message: (m && m.message) || null, json: (m && m.json) || null, at: Date.now() - lp.t0 });
        return origAuth.apply(this, arguments);
      };
      L.__lpAuthWrapped = true;
    }
  }
  // every custom message the app sends over its websocket (whatever lumen's handler names): the fallback
  // for the password answer when the page's own functions cannot be wrapped
  lp.custom = [];
  var WS = window.WebSocket;
  if (WS && !WS.__lpWrapped) {
    var Hooked = function (url, protocols) {
      var ws = protocols === undefined ? new WS(url) : new WS(url, protocols);
      ws.addEventListener('message', function (ev) {
        try {
          if (typeof ev.data !== 'string' || ev.data.indexOf('"custom"') < 0) return;
          var m = JSON.parse(ev.data.replace(/^[a-z0-9]+#[0-9]+\|m\|/i, ''));
          var c = m && m.custom;
          if (!c) return;
          Object.keys(c).forEach(function (type) {
            var x = c[type] || {};
            lp.custom.push({ type: type, ok: !!x.ok, has_ok: Object.prototype.hasOwnProperty.call(x, 'ok'), message: x.message || null,
              nonce: x.nonce || null, json: x.json || null, at: Date.now() - lp.t0 });
          });
        } catch (e) { /* not a Shiny message */ }
      });
      return ws;
    };
    Hooked.prototype = WS.prototype;
    ['CONNECTING', 'OPEN', 'CLOSING', 'CLOSED'].forEach(function (k) { Hooked[k] = WS[k]; });
    Hooked.__lpWrapped = true;
    window.WebSocket = Hooked;
  }
  var iv = setInterval(wrap, 50);
  document.addEventListener('DOMContentLoaded', wrap);
  window.addEventListener('load', function () { wrap(); setTimeout(function () { clearInterval(iv); }, 8000); });
})();
