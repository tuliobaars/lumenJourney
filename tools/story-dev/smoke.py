"""Headless smoke test of a built story page (Chromium via playwright).

    python3 tools/story-dev/smoke.py story.html [--chromium /path/to/chrome] [--password health]

Opens the password lock (if any), scrolls through every chapter, uses the main controls (filters, endpoint,
comparator, explorer presets, patient record, dark mode) and fails on any
console error.
"""
import asyncio, pathlib, sys
from playwright.async_api import async_playwright

async def main(page_file, chromium=None, password="health"):
    url = pathlib.Path(page_file).resolve().as_uri()
    async with async_playwright() as p:
        browser = await p.chromium.launch(executable_path=chromium) if chromium else await p.chromium.launch()
        errors = []
        for width, height in [(1440, 900), (390, 844)]:
            pg = await browser.new_page(viewport={"width": width, "height": height})
            pg.on("pageerror", lambda e: errors.append(f"{width}px: {e}"))
            pg.on("console", lambda m: errors.append(f"{width}px: {m.text}") if m.type == "error" else None)
            await pg.goto(url)
            await pg.wait_for_timeout(800)
            if await pg.query_selector(".ls-lock"):
                await pg.fill(".ls-lock-input", "not it")
                await pg.keyboard.press("Enter")
                await pg.wait_for_timeout(300)
                if not await pg.query_selector(".ls-lock-wrong"):
                    errors.append(f"{width}px: a wrong password was not refused")
                await pg.fill(".ls-lock-input", password)
                await pg.keyboard.press("Enter")
                await pg.wait_for_timeout(1200)
                if await pg.query_selector(".ls-lock"):
                    errors.append(f"{width}px: the password did not open the story")
            y, total = 0, await pg.evaluate("document.documentElement.scrollHeight")
            while y < total:
                await pg.evaluate(f"window.scrollTo(0, {y})")
                await pg.wait_for_timeout(150)
                y += height // 2
                total = await pg.evaluate("document.documentElement.scrollHeight")
            await pg.evaluate("window.scrollTo(0, 1200)")
            await pg.wait_for_timeout(400)
            await pg.click(".ls-lens-main")
            await pg.wait_for_timeout(400)
            await pg.click(".ls-filter .ls-chip >> nth=0")
            await pg.wait_for_timeout(400)
            await pg.keyboard.press("Escape")
            await pg.wait_for_timeout(400)
            if await pg.query_selector("#ls-efficacy"):
                await pg.evaluate("document.getElementById('ls-efficacy').scrollIntoView()")
                await pg.wait_for_timeout(500)
                seg = pg.locator("#ls-efficacy .ls-section-controls .ls-seg-btn")
                if await seg.count() > 1:
                    await seg.nth(1).click()
                    await pg.wait_for_timeout(500)
            await pg.evaluate("document.getElementById('ls-explore').scrollIntoView()")
            await pg.wait_for_timeout(600)
            chips = pg.locator(".ls-ex-sub .ls-chip")
            for k in range(await chips.count()):
                await chips.nth(k).click()
                await pg.wait_for_timeout(300)
            dot = await pg.query_selector("#ls-explore circle.ls-pt")
            if dot:
                await dot.dispatch_event("click")
                await pg.wait_for_timeout(500)
                await pg.keyboard.press("Escape")
            await pg.click(".ls-icon-btn[aria-label='Toggle dark mode']")
            await pg.wait_for_timeout(400)
            await pg.close()
        await browser.close()
    if errors:
        print("FAILED:\n" + "\n".join(errors))
        sys.exit(1)
    print("ok: no console errors")

if __name__ == "__main__":
    args = sys.argv[1:]
    chromium = args[args.index("--chromium") + 1] if "--chromium" in args else None
    password = args[args.index("--password") + 1] if "--password" in args else "health"
    asyncio.run(main(args[0], chromium, password))
