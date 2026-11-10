"""Lumen import suite - persistent Playwright browser for the in-page probe.

    python3 probe_server.py config.json

Started once per worker. Keeps one headless Chromium open and runs probe jobs
sent as JSON lines on stdin, one after the other; each job writes its result to
job["out"] and the server prints "DONE <id>" (or "FAIL <id> <message>").
config.json: {"chromium": path or null, "args": [...], "init_js": "...", "run_js": "..."}
A job: {"id", "url", "width", "height", "timeout_ms", "reply_timeout_ms", "opts", "opts_after",
        "upload_files", "folder_path", "return_payload", "out"}
"""
import asyncio, json, sys, time


async def launch(p, cfg):
    errors, attempts = [], []
    if cfg.get("chromium"):
        attempts.append({"executable_path": cfg["chromium"]})
    attempts += [{}, {"channel": "chrome"}, {"channel": "msedge"}]
    for a in attempts:
        try:
            b = await p.chromium.launch(headless=True, args=cfg.get("args") or [], **a)
            return b, a.get("executable_path") or a.get("channel") or "playwright chromium"
        except Exception as e:
            errors.append(f"{a}: {str(e).splitlines()[0]}")
    raise RuntimeError("no Chromium/Chrome available for Playwright: " + " | ".join(errors))


async def run_job(browser, cfg, job):
    res = {"backend": "playwright", "ok": True, "harness_error": None, "pageerrors": []}
    t_ms = int(job.get("timeout_ms", 120000))
    ctx = await browser.new_context(viewport={"width": int(job.get("width", 1440)), "height": int(job.get("height", 900))},
                                    reduced_motion="reduce" if job.get("reduced_motion") else "no-preference")
    try:
        await ctx.add_init_script(cfg["init_js"])
        page = await ctx.new_page()
        page.set_default_timeout(t_ms)
        page.on("pageerror", lambda e: res["pageerrors"].append(str(e)[:1000]))
        t0 = time.time()
        await page.goto(job["url"], wait_until="load", timeout=t_ms)
        res["load_s"] = round(time.time() - t0, 2)
        if job.get("return_payload"):
            res["page_json"] = await page.evaluate("(document.getElementById('lumen-story-data') || {}).textContent || null")
        await page.evaluate(cfg["run_js"])
        opts = job.get("opts") or {}
        after = job.get("opts_after") or opts
        res["main"] = await page.evaluate("o => window.__lumenProbeRun(o)", opts)
        if job.get("return_payload"):
            res["auth_json"] = await page.evaluate("window.__lumenProbeAuthJson ? window.__lumenProbeAuthJson() : null")
        r_ms = int(job.get("reply_timeout_ms") or t_ms)
        for kind in ("upload", "folder"):
            if kind == "upload" and not job.get("upload_files"):
                continue
            if kind == "folder" and not job.get("folder_path"):
                continue
            lk = (res.get("main") or {}).get("lock")
            if lk and not lk.get("unlocked"):
                res[kind + "_msg"] = None
                res[kind + "_error"] = "not tried: the page stayed locked"
                continue
            n0 = await page.evaluate("window.__lumenProbeReplyCount()")
            t1 = time.time()
            if kind == "upload":
                await page.set_input_files("#lumen_story_files", job["upload_files"])
            else:
                await page.evaluate("p => window.Shiny.setInputValue('lumen_story_request', {action: 'folder', path: p, nonce: String(Date.now())}, {priority: 'event'})",
                                    job["folder_path"])
            try:
                await page.wait_for_function(f"window.__lumenProbeReplyCount() > {n0}", timeout=r_ms)
                res[kind + "_msg"] = await page.evaluate("window.__lumenProbeLastMsg()")
            except Exception as e:
                res[kind + "_msg"] = None
                res[kind + "_error"] = f"no reply from the app within {r_ms // 1000} s ({type(e).__name__})"
            res[kind + "_s"] = round(time.time() - t1, 2)
            await page.wait_for_timeout(300)
            res["after_" + kind] = await page.evaluate("o => window.__lumenProbeRun(o)", after)
    finally:
        await ctx.close()
    return res


async def main(cfg_path):
    from playwright.async_api import async_playwright
    cfg = json.load(open(cfg_path, encoding="utf-8"))
    loop = asyncio.get_running_loop()
    async with async_playwright() as p:
        try:
            browser, name = await launch(p, cfg)
        except Exception as e:
            print(f"FATAL {e}", flush=True)
            return
        print(f"READY {name}", flush=True)
        while True:
            line = await loop.run_in_executor(None, sys.stdin.readline)
            if not line:
                break
            line = line.strip()
            if not line:
                continue
            if line == "QUIT":
                break
            job = json.loads(line)
            try:
                res = await run_job(browser, cfg, job)
            except Exception as e:
                res = {"backend": "playwright", "ok": False, "harness_error": f"{type(e).__name__}: {str(e)[:1500]}"}
                if not browser.is_connected():
                    browser, name = await launch(p, cfg)
            with open(job["out"], "w", encoding="utf-8") as f:
                json.dump(res, f)
            print(f"DONE {job['id']}", flush=True)
        await browser.close()


if __name__ == "__main__":
    asyncio.run(main(sys.argv[1]))
