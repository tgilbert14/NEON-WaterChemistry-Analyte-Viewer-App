#!/usr/bin/env node
// Browser check: a tab chosen the moment the app says a site is ready must stay
// chosen. The ready signal here is the working veil (#wcOverlay) clearing while
// the site's tabs (#mainTabsWrap) are on screen. For each site the check opens
// ?site=<SITE> cold, clicks the Seasonal pattern tab in the same instant the veil
// clears, waits two seconds, and requires the main_tabs input and the open tab
// pane to still be Seasonal pattern. It then presses Change site, explores the
// next site in the list from its map popup, and checks the same thing in session.
// enter_site() queues nav_select("main_tabs", ...) for the end of its flush; if
// the tabs show and the veil clears before that flush lands, the queued switch
// undoes the click. A load whose tabs show but whose veil never rises and clears
// gives no ready signal, and fails too.
// Whether the context band already named the site at ready is printed for
// information only: the band draws in a later cycle, after the tabs report that
// they are visible.
//
// Needs Playwright with Chromium (npm ci, or npm install -g playwright, then
// npx playwright install chromium). Usage, against a running app:
//   node scripts/check_tab_after_load.mjs [base-url] [SITE,SITE,...]
// (add NODE_PATH="$(npm root -g)" for a global Playwright). Defaults:
// http://127.0.0.1:7437 and SYCA,ARIK,HOPB,CRAM,REDB. Exit 0 when every load
// keeps the tab, 1 when any load switches it back or gives no ready signal, 2 when
// the check could not run. Requests to neonscience.org are refused: the app boots
// from its bundles.
import { createRequire } from "node:module";

const require = createRequire(import.meta.url);
let chromium;
try {
  ({ chromium } = require("playwright"));
} catch (e) {
  console.error('Playwright is not installed: run npm ci here, or npm install -g playwright and run with NODE_PATH="$(npm root -g)".');
  process.exit(2);
}

const base = (process.argv[2] || "http://127.0.0.1:7437").replace(/\/+$/, "");
const sites = (process.argv[3] || "SYCA,ARIK,HOPB,CRAM,REDB").split(",").map((s) => s.trim().toUpperCase()).filter(Boolean);
const TAB = "Seasonal pattern";
const HOLD_MS = 2000;
const READY_MS = 25000;   // below the veil's own 30 s safety clear

let browser;
try {
  browser = await chromium.launch();
} catch (e) {
  console.error(`Chromium did not start: ${String(e.message).split("\n")[0]}`);
  process.exit(2);
}

// Watch the veil from the first paint and click inside the page right as it
// clears, so nothing between "ready" and the click can let a queued update land.
const watchVeil = (tab) => {
  window.__tabCheck = { armed: true, readyAt: null, band: null, clicked: false, noLink: false, t0: 0 };
  document.addEventListener("DOMContentLoaded", () => {
    const veil = document.getElementById("wcOverlay");
    if (!veil) return;
    let up = false;
    new MutationObserver(() => {
      const now = getComputedStyle(veil).display !== "none";
      const wrap = document.getElementById("mainTabsWrap");
      const tabsShown = !!wrap && wrap.getClientRects().length > 0;
      const c = window.__tabCheck;
      if (up && !now && tabsShown && c.armed && c.readyAt === null) {
        c.readyAt = Math.round(performance.now() - c.t0);
        const band = document.querySelector(".context-band .cb-site-code");
        c.band = band ? (band.textContent || "").trim() : "";
        queueMicrotask(() => {
          const link = document.querySelector(`#main_tabs a[data-value="${tab}"]`);
          if (link) { link.click(); c.clicked = true; } else c.noLink = true;
        });
      }
      up = now;
    }).observe(veil, { attributes: true, attributeFilter: ["style"] });
  });
};

const tabState = (page) => page.evaluate(() => {
  // The open pane, named by the link that opens it (each link followed to its pane).
  const nav = document.getElementById("main_tabs");
  const links = nav ? Array.from(nav.querySelectorAll('a[data-value][href^="#tab-"]')) : [];
  const open = links.filter((a) => {
    const pane = document.getElementById(a.getAttribute("href").slice(1));
    return pane && pane.classList.contains("active");
  }).map((a) => a.getAttribute("data-value"));
  return {
    readyAt: window.__tabCheck.readyAt,
    band: window.__tabCheck.band,
    input: window.Shiny && window.Shiny.shinyapp ? window.Shiny.shinyapp.$inputValues.main_tabs : null,
    pane: open.length ? open.join(" and ") : null,
  };
});

// Wait for ready, hold, and report one load. Returns "ok", "fail" or throws.
const judge = async (page, label, site, errors) => {
  const got = await page.waitForFunction(() => window.__tabCheck.clicked || window.__tabCheck.noLink, null, { timeout: READY_MS }).then(() => true, () => false);
  if (!got) {
    const tabsShown = await page.evaluate(() => { const w = document.getElementById("mainTabsWrap"); return !!w && w.getClientRects().length > 0; });
    if (!tabsShown) throw new Error(`${label}: the site's tabs never showed`);
    console.log(`FAIL ${label}: the tabs showed but the working veil never rose and cleared within ${READY_MS / 1000} s, so the app gave no ready signal`);
    return "fail";
  }
  if (await page.evaluate(() => window.__tabCheck.noLink)) throw new Error(`${label}: no ${TAB} tab link at ready`);
  await page.waitForTimeout(HOLD_MS);
  const s = await tabState(page);
  const kept = s.input === TAB && s.pane === TAB;
  const bandNote = new RegExp(`\\b${site}\\b`).test(s.band || "") ? "the context band already named the site" : "the context band had not drawn the site yet";
  console.log(`${kept ? "ok  " : "FAIL"} ${label}: ready ${s.readyAt} ms after the start (${bandNote}), clicked ${TAB}; ${HOLD_MS / 1000} s later the main_tabs input is ${s.input} and the open pane is ${s.pane}${kept ? "" : " (switched back)"}${errors.length ? `; console errors: ${errors.length}` : ""}`);
  return kept ? "ok" : "fail";
};

let failed = 0;
let broken = 0;
let loads = 0;
for (let i = 0; i < sites.length; i++) {
  const site = sites[i];
  const next = sites[(i + 1) % sites.length];
  const ctx = await browser.newContext({ viewport: { width: 1440, height: 900 } });
  let refused = 0;
  await ctx.route(/neonscience\.org/i, (r) => { refused++; r.abort(); });
  const page = await ctx.newPage();
  const errors = [];
  page.on("pageerror", (e) => errors.push(e.message));
  page.on("console", (m) => { if (m.type() === "error") errors.push(m.text()); });
  await page.addInitScript(watchVeil, TAB);
  try {
    loads++;
    await page.goto(`${base}/?site=${encodeURIComponent(site)}`, { waitUntil: "domcontentloaded", timeout: 120000 });
    await page.waitForFunction(() => window.Shiny && window.Shiny.shinyapp && window.Shiny.shinyapp.isConnected(), null, { timeout: 120000 });
    if ((await judge(page, `${site} cold`, site, errors)) === "fail") failed++;

    // In session: Change site, then Explore the next site from its map popup.
    if (next !== site) {
      loads++;
      await page.waitForFunction(() => !document.documentElement.classList.contains("shiny-busy"), null, { timeout: 60000 });
      await page.locator("#changeSite").click();
      await page.waitForFunction(() => { const m = document.getElementById("map"); return !!m && m.clientWidth > 0; }, null, { timeout: 20000 });
      await page.waitForTimeout(1200);
      await page.locator("#map").scrollIntoViewIfNeeded();
      const opened = await page.evaluate((code) => {
        const w = window.HTMLWidgets && HTMLWidgets.find("#map");
        const m = w && w.getMap && w.getMap();
        if (!m) return false;
        const re = new RegExp("mapExplore'\\s*,\\s*'" + code + "'");
        let hit = null;
        m.eachLayer((l) => { if (hit || !l.getPopup || !l.getPopup()) return; const c = l.getPopup().getContent(); if (typeof c === "string" && re.test(c)) hit = l; });
        if (!hit) return false;
        hit.openPopup();
        return true;
      }, next);
      if (!opened) throw new Error(`no map popup for ${next} after Change site`);
      await page.waitForTimeout(400);
      await page.evaluate(() => { const c = window.__tabCheck; c.readyAt = null; c.band = null; c.clicked = false; c.noLink = false; c.t0 = performance.now(); });
      await page.locator(".leaflet-popup-content .wc-pop-go").first().click();
      if ((await judge(page, `${site} then ${next} in session`, next, errors)) === "fail") failed++;
    }
    if (refused) console.log(`     ${site}: neonscience.org requests refused: ${refused}`);
  } catch (e) {
    broken++;
    console.log(`ERR  ${site}: ${String(e.message).split("\n")[0]}`);
  }
  await ctx.close();
}
await browser.close();
if (broken) {
  console.log(`${broken} of ${sites.length} sites could not be checked.`);
  process.exit(2);
}
console.log(failed ? `${failed} of ${loads} loads switched the chosen tab back or gave no ready signal.` : `All ${loads} loads kept the chosen tab.`);
process.exit(failed ? 1 : 0);
