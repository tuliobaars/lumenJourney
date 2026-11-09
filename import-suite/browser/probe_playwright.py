"""Lumen import suite - Playwright driver for the in-page probe (browser/run.js).

    python3 probe_playwright.py job.json

The job (written by R/browser.R) holds: url, init_js, run_js, width, height,
timeout_ms, opts, optional chromium (executable path), args, upload_files
(list of paths) and folder_path. Writes the result JSON to job["out"].
Needs: pip install playwright (and a Chromium/Chrome: `playwright install
chromium`, or an installed Google Chrome, or an executable path).
"""
import asyncio, json, sys, time


async def run(job):
    from playwright.async_api import async_playwright
    res = {"backend": "playwright", "ok": True, "harness_error": None, "console": [], "pageerrors": []}
    t_ms = int(job.get("timeout_ms", 120000))
    async with async_playwright() as p:
        browser = None
        errors = []
        attempts = []
        if job.get("chromium"):
            attempts.append({"executable_path": job["chromium"]})
        attempts += [{}, {"channel": "chrome"}, {"channel": "msedge"}]
        for a in attempts:
            try:
                browser = await p.chromium.launch(headless=True, args=job.get("args") or [], **a)
                res["browser"] = a.get("executable_path") or a.get("channel") or "playwright chromium"
                break
            except Exception as e:  # try the next browser
                errors.append(f"{a}: {str(e).splitlines()[0]}")
        if browser is None:
            raise RuntimeError("no Chromium/Chrome available for Playwright: " + " | ".join(errors))
        ctx = await browser.new_context(viewport={"width": int(job["width"]), "height": int(job["height"])}, accept_downloads=False)
        page = await ctx.new_page()
        page.set_default_timeout(t_ms)
        page.on("console", lambda m: res["console"].append({"type": m.type, "text": m.text[:1000]}))
        page.on("pageerror", lambda e: res["pageerrors"].append(str(e)[:1000]))
        await page.add_init_script(job["init_js"])
        t0 = time.time()
        await page.goto(job["url"], wait_until="load", timeout=t_ms)
        res["load_s"] = round(time.time() - t0, 2)
        if job.get("return_payload"):
            res["page_json"] = await page.evaluate("(document.getElementById('lumen-story-data') || {}).textContent || null")
        await page.evaluate(job["run_js"])
        opts = job.get("opts") or {}
        res["main"] = await page.evaluate("opts => window.__lumenProbeRun(opts)", opts)
        if job.get("upload_files"):
            n0 = await page.evaluate("(window.__lp && window.__lp.msgs.length) || 0")
            t1 = time.time()
            await page.set_input_files("#lumen_story_files", job["upload_files"])
            try:
                await page.wait_for_function(f"window.__lp && window.__lp.msgs.length > {n0}", timeout=t_ms)
                res["upload_msg"] = await page.evaluate("window.__lumenProbeLastMsg()")
            except Exception as e:
                res["upload_msg"] = None
                res["upload_error"] = f"no reply from the app within {t_ms // 1000} s ({type(e).__name__})"
            res["upload_s"] = round(time.time() - t1, 2)
            await page.wait_for_timeout(1500)
            res["after_upload"] = await page.evaluate("opts => window.__lumenProbeRun(opts)", job.get("opts_after") or opts)
        if job.get("folder_path"):
            n0 = await page.evaluate("(window.__lp && window.__lp.msgs.length) || 0")
            t1 = time.time()
            await page.evaluate(
                "p => window.Shiny.setInputValue('lumen_story_request', {action: 'folder', path: p, nonce: String(Date.now())}, {priority: 'event'})",
                job["folder_path"])
            try:
                await page.wait_for_function(f"window.__lp && window.__lp.msgs.length > {n0}", timeout=t_ms)
                res["folder_msg"] = await page.evaluate("window.__lumenProbeLastMsg()")
            except Exception as e:
                res["folder_msg"] = None
                res["folder_error"] = f"no reply from the app within {t_ms // 1000} s ({type(e).__name__})"
            res["folder_s"] = round(time.time() - t1, 2)
            await page.wait_for_timeout(1500)
            res["after_folder"] = await page.evaluate("opts => window.__lumenProbeRun(opts)", job.get("opts_after") or opts)
        await browser.close()
    return res


def main(path):
    job = json.load(open(path, encoding="utf-8"))
    try:
        res = asyncio.run(run(job))
    except Exception as e:
        res = {"backend": "playwright", "ok": False, "harness_error": f"{type(e).__name__}: {str(e)[:2000]}"}
    with open(job["out"], "w", encoding="utf-8") as f:
        json.dump(res, f)


if __name__ == "__main__":
    main(sys.argv[1])
