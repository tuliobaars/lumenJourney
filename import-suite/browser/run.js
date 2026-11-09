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
    await sleep(100); waited += 100;
  }
  var ready = !!(root() && root().classList.contains('ls-ready'));
  var readyMs = Date.now() - t0;
  var pause = opts.pause == null ? 200 : opts.pause;
  var step = async function (name, fn) {
    var e0 = lp.errors.length;
    try {
      var note = await fn();
      steps.push({ step: name, ok: true, note: note == null ? null : String(note), new_errors: lp.errors.length - e0 });
    } catch (e) {
      steps.push({ step: name, ok: false, note: String((e && e.message) || e), new_errors: lp.errors.length - e0 });
    }
    await sleep(pause);
  };
  var scrollAll = async function () {
    var y = 0, H = document.documentElement.scrollHeight, vh = window.innerHeight || 900, n = 0;
    while (y < H && n < 400) {
      window.scrollTo(0, y); await sleep(opts.scrollPause == null ? 80 : opts.scrollPause);
      y += Math.max(200, vh * 0.75); H = document.documentElement.scrollHeight; n++;
    }
    window.scrollTo(0, H); await sleep(300);
    return 'page height ' + H + ' px';
  };
  if (ready && opts.interact === 'scroll') {
    await step('scroll through every chapter', scrollAll);
  } else if (ready && opts.interact !== false) {
    await step('scroll through every chapter', scrollAll);
    await step('filter: open the panel, apply the first filter', async function () {
      var b = q('.ls-lens-main'); if (!b) return 'no filter button';
      b.click(); await sleep(400);
      var chip = q('.ls-filter .ls-chip'); if (chip) chip.click();
      await sleep(400); esc();
      return chip ? 'filter applied' : 'no filter chips';
    });
    await step('efficacy: switch endpoint', async function () {
      var sec = q('#ls-efficacy'); if (!sec) return 'no efficacy chapter';
      sec.scrollIntoView(); await sleep(500);
      var seg = qa('#ls-efficacy .ls-section-controls .ls-seg-btn');
      if (seg.length > 1) { seg[1].click(); await sleep(500); seg[0].click(); return seg.length + ' endpoints'; }
      return 'single endpoint';
    });
    await step('explore: every preset', async function () {
      var sec = q('#ls-explore'); if (!sec) return 'no explorer';
      sec.scrollIntoView(); await sleep(500);
      var chips = qa('#ls-explore .ls-ex-sub .ls-chip');
      for (var k = 0; k < chips.length; k++) { chips[k].click(); await sleep(250); }
      return chips.length + ' presets';
    });
    await step('patient record: open and close', async function () {
      var dot = q('#ls-explore circle.ls-pt');
      var chips = qa('#ls-explore .ls-ex-sub .ls-chip');
      for (var k = 0; !dot && k < chips.length; k++) { chips[k].click(); await sleep(400); dot = q('#ls-explore circle.ls-pt'); }
      if (!dot) return 'no patient dots in any explorer preset';
      dot.dispatchEvent(new MouseEvent('click', { bubbles: true })); await sleep(500);
      var opened = !!q('.ls-sheet-wrap'); esc(); return opened ? 'opened' : 'no record sheet';
    });
    await step('study setup panel: open and close', async function () {
      if (!window.LumenStory || !window.LumenStory.openSetup) return 'not available';
      window.LumenStory.openSetup(); await sleep(600); esc(); return 'opened';
    });
    await step('dark mode: toggle twice', async function () {
      var t = q('.ls-icon-btn[aria-label="Toggle dark mode"]'); if (!t) return 'no toggle';
      t.click(); await sleep(300); t.click(); return 'toggled';
    });
    await step('scroll again with the filter applied', scrollAll);
  }
  var texts = function (sel) { return qa(sel).map(function (e) { return (e.textContent || '').trim(); }); };
  return {
    ready: ready, ready_ms: readyMs,
    fatal: texts('.ls-fatal').join(' | ') || null,
    draw_errors: texts('.ls-empty').filter(function (t) { return /could not be drawn/i.test(t); }),
    empty_notes: texts('.ls-empty').filter(function (t) { return !/could not be drawn/i.test(t); }).slice(0, 30),
    sections: qa('#lumen-story section[id^="ls-"], #lumen-story header[id^="ls-"], #lumen-story footer[id^="ls-"]').map(function (e) { return e.id; }),
    toasts: texts('.ls-toast').filter(Boolean),
    hero: ((q('.ls-hero') && q('.ls-hero').innerText) || '').replace(/\s+/g, ' ').slice(0, 400),
    title: document.title,
    errors: lp.errors.slice(errors0), warnings: lp.warnings.slice(),
    all_errors: lp.errors.slice(),
    steps: steps, n_msgs: lp.msgs.length,
    elapsed_ms: Date.now() - t0
  };
};
window.__lumenProbeLastMsg = function () {
  var m = (window.__lp && window.__lp.msgs) || [];
  return m.length ? m[m.length - 1] : null;
};
