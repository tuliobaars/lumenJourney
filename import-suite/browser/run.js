/* Lumen import suite - in-page probe. Defines window.__lumenProbeRun(opts):
 * waits for the story, scrolls through every chapter (views only draw when
 * visible), uses the main controls like a reader would (filter, endpoint,
 * explorer presets, patient record, study setup, dark mode) and returns what
 * happened: errors, views that could not be drawn, chapters present, ...
 * Mirrors tools/story-dev/smoke.py, but every step is done from inside the
 * page so any browser driver (Chromote, Playwright, plain headless Chrome)
 * runs exactly the same probe. */
window.__lumenProbeRun = async function (opts) {
  opts = opts || {};
  var sleep = function (ms) { return new Promise(function (r) { setTimeout(r, ms); }); };
  // wait until the page has drawn: views render in requestAnimationFrame after the visibility callbacks
  var frame = function () { return new Promise(function (r) { requestAnimationFrame(function () { r(); }); }); };
  var settle = async function (ms) { await frame(); await frame(); if (ms) await sleep(ms); };
  var lp = window.__lp || { errors: [], warnings: [], msgs: [] };
  var t0 = Date.now();
  var steps = [];
  var root = function () { return document.getElementById('lumen-story'); };
  var q = function (s) { return document.querySelector(s); };
  var qa = function (s) { return [].slice.call(document.querySelectorAll(s)); };
  var esc = function () {
    document.dispatchEvent(new KeyboardEvent('keydown', { key: 'Escape', keyCode: 27, bubbles: true }));
    var close = q('.ls-sheet-wrap.on .ls-icon-btn[aria-label="Close"]');
    if (close) close.click();
  };
  var errors0 = lp.errors.length;
  var waited = 0, limit = opts.readyTimeout || 30000;
  while (waited < limit) {
    var r = root();
    if (r && (r.classList.contains('ls-ready') || r.querySelector('.ls-fatal'))) break;
    await sleep(50); waited += 50;
  }
  var ready = !!(root() && root().classList.contains('ls-ready'));
  var readyMs = Date.now() - t0;
  // Password lock: a wrong password must be refused, the right one must open the study
  var lock = null;
  var lockEl = function () { return q('#lumen-story .ls-lock:not(.off)'); };
  if (ready && (lockEl() || root().classList.contains('ls-locked'))) {
    var info = null;
    try { info = JSON.parse((q('#lumen-story-data') || {}).textContent || '{}').meta.lock || null; } catch (e) { info = null; }
    lock = { locked: true, kind: info && info.server ? 'server' : (info && info.hash ? 'hash' : 'unknown'), wrong: null, unlocked: false, ms: null, message: null };
    var submit = async function (pw, waitMs) {
      var el = lockEl(); if (!el) return 'no lock';
      var inp = el.querySelector('input'), form = el.querySelector('form');
      if (!inp || !form) return 'no password form';
      var msgEl = el.querySelector('.ls-lock-msg');
      if (msgEl) msgEl.textContent = '';
      inp.value = pw; inp.dispatchEvent(new Event('input', { bubbles: true }));
      if (form.requestSubmit) form.requestSubmit(); else form.dispatchEvent(new Event('submit', { cancelable: true, bubbles: true }));
      var w = 0;
      while (w < waitMs) {
        await sleep(100); w += 100;
        if (!lockEl()) return 'opened';
        var m = msgEl ? (msgEl.textContent || '').trim() : '';
        if (m && !/checking|opening/i.test(m)) return 'refused: ' + m;
      }
      return 'no answer within ' + Math.round(waitMs / 1000) + ' s';
    };
    if (opts.password) {
      var w1 = await submit('suite-wrong-' + Math.random().toString(36).slice(2, 8), opts.lockTimeout || 30000);
      lock.wrong = w1;
      if (w1 === 'opened') { lock.unlocked = true; lock.message = 'opened with a wrong password'; }
      else {
        var tU = Date.now();
        if (window.__lp) window.__lp.unlockAt = tU - window.__lp.t0;
        var w2 = await submit(opts.password, opts.lockTimeout || 30000);
        lock.ms = Date.now() - tU;
        lock.unlocked = w2 === 'opened';
        lock.message = w2;
        if (lock.unlocked) {   // the study (re)starts behind the lock: wait until it is drawn
          var w3 = 0;
          while (w3 < limit && !(root() && root().classList.contains('ls-ready') && !root().classList.contains('ls-locked'))) { await sleep(50); w3 += 50; }
          await settle(400);
        }
      }
    } else {
      lock.message = 'no password given to the suite (--password=)';
    }
  }
  var pause = opts.pause == null ? 40 : opts.pause;
  var step = async function (name, fn) {
    var e0 = lp.errors.length, s0 = Date.now();
    try {
      var note = await fn();
      steps.push({ step: name, ok: true, note: note == null ? null : String(note), new_errors: lp.errors.length - e0, ms: Date.now() - s0 });
    } catch (e) {
      steps.push({ step: name, ok: false, note: String((e && e.message) || e), new_errors: lp.errors.length - e0, ms: Date.now() - s0 });
    }
    await settle(pause);
  };
  var scrollAll = async function () {
    var y = 0, H = document.documentElement.scrollHeight, vh = window.innerHeight || 900, n = 0;
    while (y < H && n < 400) {
      window.scrollTo(0, y); await settle(opts.scrollPause == null ? 10 : opts.scrollPause);
      // views draw when within 120 px of the viewport: steps of one viewport + 200 px leave no gap
      y += Math.max(200, vh + 200); H = document.documentElement.scrollHeight; n++;
    }
    window.scrollTo(0, H); await settle(60);
    return 'page height ' + H + ' px';
  };
  var usable = ready && (!lock || lock.unlocked);
  if (usable && opts.interact === 'scroll') {
    await step('scroll through every chapter', scrollAll);
  } else if (usable && opts.interact !== false) {
    await step('scroll through every chapter', scrollAll);
    await step('filter: open the panel, apply the first filter', async function () {
      var b = q('.ls-lens-main'); if (!b) return 'no filter button';
      b.click(); await settle(60);
      var chip = q('.ls-filter .ls-chip'); if (chip) chip.click();
      await settle(60); esc();
      return chip ? 'filter applied' : 'no filter chips';
    });
    await step('efficacy: switch endpoint', async function () {
      var sec = q('#ls-efficacy'); if (!sec) return 'no efficacy chapter';
      sec.scrollIntoView(); await settle(60);
      var seg = qa('#ls-efficacy .ls-section-controls .ls-seg-btn');
      if (seg.length > 1) { seg[1].click(); await settle(60); seg[0].click(); return seg.length + ' endpoints'; }
      return 'single endpoint';
    });
    await step('explore: every preset', async function () {
      var sec = q('#ls-explore'); if (!sec) return 'no explorer';
      sec.scrollIntoView(); await settle(60);
      var chips = qa('#ls-explore .ls-ex-sub .ls-chip');
      for (var k = 0; k < chips.length; k++) { chips[k].click(); await settle(30); }
      return chips.length + ' presets';
    });
    await step('patient record: open and close', async function () {
      var dot = q('#ls-explore circle.ls-pt');
      var chips = qa('#ls-explore .ls-ex-sub .ls-chip');
      for (var k = 0; !dot && k < chips.length; k++) { chips[k].click(); await settle(40); dot = q('#ls-explore circle.ls-pt'); }
      if (!dot) return 'no patient dots in any explorer preset';
      dot.dispatchEvent(new MouseEvent('click', { bubbles: true })); await settle(80);
      var opened = !!q('.ls-sheet-wrap'); esc(); return opened ? 'opened' : 'no record sheet';
    });
    await step('study setup panel: open and close', async function () {
      if (!window.LumenStory || !window.LumenStory.openSetup) return 'not available';
      window.LumenStory.openSetup(); await settle(80); esc(); return 'opened';
    });
    await step('dark mode: toggle twice', async function () {
      var t = q('.ls-icon-btn[aria-label="Toggle dark mode"]'); if (!t) return 'no toggle';
      t.click(); await settle(40); t.click(); return 'toggled';
    });
    await step('PDF article: lay out and close', async function () {
      var btn = qa('#lumen-story .ls-nav-actions button, #lumen-story .ls-colophon button').filter(function (b) { return /^PDF/.test((b.textContent || '').trim()); })[0];
      if (!btn) return 'no PDF button (this lumen has no article layout)';
      var t0a = Date.now();
      btn.click(); await settle(100);
      var art = q('.ls-article-host .lsa');
      if (!art) throw new Error('the PDF layout did not open');
      var note = art.querySelectorAll('.lsa-fig').length + ' figures, ' + art.querySelectorAll('.lsa-table').length + ' tables, ' +
        art.querySelectorAll('svg').length + ' charts, ' + (Date.now() - t0a) + ' ms';
      var close = qa('.ls-article-host .lsa-btn').filter(function (b) { return /close/i.test(b.textContent || ''); })[0];
      if (close) close.click(); else document.dispatchEvent(new KeyboardEvent('keydown', { key: 'Escape', bubbles: true }));
      await settle(60);
      if (q('.ls-article-host')) throw new Error('the PDF preview did not close');
      return note;
    });
    if (opts.rescroll !== false) await step('scroll again with the filter applied', scrollAll);
  }
  var texts = function (sel) { return qa(sel).map(function (e) { return (e.textContent || '').trim(); }); };
  return {
    ready: ready, ready_ms: readyMs, lock: lock,
    fatal: texts('.ls-fatal').join(' | ') || null,
    draw_errors: texts('.ls-empty').filter(function (t) { return /could not be drawn/i.test(t); }),
    empty_notes: texts('.ls-empty').filter(function (t) { return !/could not be drawn/i.test(t); }).slice(0, 30),
    sections: qa('#lumen-story section[id^="ls-"], #lumen-story header[id^="ls-"], #lumen-story footer[id^="ls-"]').map(function (e) { return e.id; }),
    toasts: texts('.ls-toast').filter(Boolean),
    hero: ((q('.ls-hero') && q('.ls-hero').innerText) || '').replace(/\s+/g, ' ').slice(0, 400),
    title: document.title,
    charts: qa('#lumen-story svg').length, nodes: qa('#lumen-story *').length,
    errors: lp.errors.slice(errors0), warnings: lp.warnings.slice(),
    all_errors: lp.errors.slice(),
    steps: steps, n_msgs: lp.msgs.length,
    elapsed_ms: Date.now() - t0
  };
};
window.__lumenProbeAuthJson = function () {
  var lp = window.__lp || {};
  var a = lp.auth || [];
  for (var k = a.length - 1; k >= 0; k--) if (a[k].ok && a[k].json) return a[k].json;
  // fallback: the first study the app sent over the websocket after the password was entered
  var c = lp.custom || [], t = lp.unlockAt || 0;
  for (var j = 0; j < c.length; j++) if (c[j].ok && c[j].json && c[j].at >= t) return c[j].json;
  return null;
};
// replies of the app to uploads and folder loads: what the story received (onShinyMessage), or, when
// that cannot be observed, the answers seen on the websocket (not the password answers)
window.__lpData = function () {
  var c = (window.__lp && window.__lp.custom) || [];
  return c.filter(function (x) { return x.has_ok && !/auth|lock|password/i.test(x.type); });
};
window.__lumenProbeReplyCount = function () {
  var m = (window.__lp && window.__lp.msgs) || [];
  return Math.max(m.length, window.__lpData().length);
};
window.__lumenProbeLastMsg = function () {
  var m = (window.__lp && window.__lp.msgs) || [], d = window.__lpData();
  if (m.length >= d.length) return m.length ? m[m.length - 1] : null;
  var x = d[d.length - 1];
  return { ok: x.ok, message: x.message, nonce: x.nonce, json: x.json, at: x.at };
};
