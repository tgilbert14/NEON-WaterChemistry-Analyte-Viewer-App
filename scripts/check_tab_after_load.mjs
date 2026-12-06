#!/usr/bin/env node
// Browser check: when the app says a site is ready, (1) a tab chosen in that
// instant stays chosen, (2) the context band already names the site, and (3)
// keyboard focus is on the band, unless the person was already on a visible
// control, which keeps its focus. The ready signal is the working veil
// (#wcOverlay) clearing while the site's tabs (#mainTabsWrap) are on screen.
//
// For each site: open ?site=<SITE> cold; press Change site and explore the next
// site from its map popup; then open the Search tab and press a real "Go to
// site" button for another site. At each ready the check clicks the Seasonal
// pattern tab in the same instant and reads the tab two seconds later. On the
// last site's Search load it first puts keyboard focus on the Compare tab link,
// a visible control, and requires that focus to be kept at ready. The first site
// runs at phone width (390 px), the rest at 1440 px: run the check against a
// freshly started app, because on a phone the first session's site switch once
// had a flush refused by Shiny's client, which left the band on the old site.
// enter_site() queues nav_select("main_tabs", ...) for the end of its flush and
// Shiny reports idle just before a flush, so a veil cleared at that idle said
// ready before the switch landed; the band draws in a later cycle.
//
// Needs Playwright with Chromium (npm ci, or npm install -g playwright, then
// npx playwright install chromium). Usage, against a running app:
//   node scripts/check_tab_after_load.mjs [base-url] [SITE,SITE,...]
// (add NODE_PATH="$(npm root -g)" for a global Playwright). Defaults:
// http://127.0.0.1:7437 and SYCA,ARIK,HOPB,CRAM,REDB. Exit 0 when every load
// passes, 1 when any load switches the tab back, says ready before the band names
// the site, leaves focus elsewhere, or gives no ready signal, 2 when the check
// could not run. Requests to neonscience.org are refused: the app boots from its
// bundles.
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
const KEEP_TAB = "Compare";
const HOLD_MS = 2000;
const PHONE = { viewport: { width: 390, height: 844 }, isMobile: true, hasTouch: true };
const DESKTOP = { viewport: { width: 1440, height: 900 } };
const READY_MS = 25000;   // below the veil's own 30 s safety clear

let browser;
try {
  browser = await chromium.launch();
} catch (e) {
  console.error(`Chromium did not start: ${String(e.message).split("\n")[0]}`);
  process.exit(2);
}

// Watch the veil from the first paint. At ready, note the band and the focus,
// then click inside the page so nothing can land between "ready" and the click.
const watchVeil = (tab) => {
  window.__tabCheck = { armed: true, readyAt: null, band: null, focus: null, focusOnBand: false, focusKept: null, keepEl: null, clicked: false, noLink: false, t0: 0 };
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
        const code = document.querySelector("#context_band .cb-site-code");
        c.band = code ? (code.textContent || "").trim() : "";
        const a = document.activeElement, band = document.getElementById("context_band");
        c.focus = a ? a.tagName.toLowerCase() + (a.id ? "#" + a.id : "") + (a.getAttribute && a.getAttribute("data-value") ? `[${a.getAttribute("data-value")}]` : "") : "none";
        c.focusOnBand = !!(a && band && (a === band || band.contains(a)));
        c.focusKept = c.keepEl ? a === c.keepEl : null;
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
  const c = window.__tabCheck;
  return {
    readyAt: c.readyAt, band: c.band, focus: c.focus, focusOnBand: c.focusOnBand, focusKept: c.focusKept,
    input: window.Shiny && window.Shiny.shinyapp ? window.Shiny.shinyapp.$inputValues.main_tabs : null,
    pane: open.length ? open.join(" and ") : null,
  };
});

const arm = (page) => page.evaluate(() => {
  const c = window.__tabCheck;
  c.readyAt = null; c.band = null; c.focus = null; c.focusOnBand = false; c.focusKept = null; c.keepEl = null;
  c.clicked = false; c.noLink = false; c.t0 = performance.now();
});

// Wait for ready, hold, and judge one load. Returns true when it passes; throws
// when the check itself could not run.
const judge = async (page, label, site, errors, keep) => {
  const got = await page.waitForFunction(() => window.__tabCheck.clicked || window.__tabCheck.noLink, null, { timeout: READY_MS }).then(() => true, () => false);
  if (!got) {
    const tabsShown = await page.evaluate(() => { const w = document.getElementById("mainTabsWrap"); return !!w && w.getClientRects().length > 0; });
    if (!tabsShown) throw new Error(`${label}: the site's tabs never showed`);
    console.log(`FAIL ${label}: the tabs showed but the working veil never rose and cleared within ${READY_MS / 1000} s, so the app gave no ready signal${errors.length ? `; console errors: ${errors.length}, the first: ${String(errors[0]).split("\n")[0].slice(0, 160)}` : ""}`);
    return false;
  }
  if (await page.evaluate(() => window.__tabCheck.noLink)) throw new Error(`${label}: no ${TAB} tab link at ready`);
  await page.waitForTimeout(HOLD_MS);
  const s = await tabState(page);
  const kept = s.input === TAB && s.pane === TAB;
  const bandOk = s.band === `(${site})`;
  const focusOk = keep ? s.focusKept === true : s.focusOnBand;
  const ok = kept && bandOk && focusOk;
  const focusNote = keep ? (focusOk ? `focus kept on the ${KEEP_TAB} tab link` : `focus moved to ${s.focus} from the ${KEEP_TAB} tab link`) : (focusOk ? "focus on the context band" : `focus on ${s.focus}, not the context band`);
  console.log(`${ok ? "ok  " : "FAIL"} ${label}: ready ${s.readyAt} ms after the start, the band ${bandOk ? "named " + site : `read "${s.band || "nothing"}"`}, ${focusNote}; clicked ${TAB}, ${HOLD_MS / 1000} s later the main_tabs input is ${s.input} and the open pane is ${s.pane}${kept ? "" : " (switched back)"}${errors.length ? `; console errors: ${errors.length}` : ""}`);
  return ok;
};

let failed = 0;
let broken = 0;
let loads = 0;
for (let i = 0; i < sites.length; i++) {
  const site = sites[i];
  const next = sites[(i + 1) % sites.length];
  const phone = i === 0;
  const tag = phone ? " (390 px)" : "";
  const ctx = await browser.newContext(phone ? PHONE : DESKTOP);
  let refused = 0;
  await ctx.route(/neonscience\.org/i, (r) => { refused++; r.abort(); });
  const page = await ctx.newPage();
  const errors = [];
  page.on("pageerror", (e) => errors.push(e.message));
  page.on("console", (m) => { if (m.type() === "error") errors.push(m.text()); });
  await page.addInitScript(watchVeil, TAB);
  const idle = () => page.waitForFunction(() => !document.documentElement.classList.contains("shiny-busy"), null, { timeout: 60000 });
  let current = site;
  try {
    loads++;
    await page.goto(`${base}/?site=${encodeURIComponent(site)}`, { waitUntil: "domcontentloaded", timeout: 120000 });
    await page.waitForFunction(() => window.Shiny && window.Shiny.shinyapp && window.Shiny.shinyapp.isConnected(), null, { timeout: 120000 });
    if (!(await judge(page, `${site} cold${tag}`, site, errors, false))) failed++;

    // In session: Change site, then Explore the next site from its map popup.
    if (next !== site) {
      loads++;
      await idle();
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
      await arm(page);
      await page.locator(".leaflet-popup-content .wc-pop-go").first().click();
      if (!(await judge(page, `${site} then ${next} in session${tag}`, next, errors, false))) failed++;
      current = next;
    }

    // Search: a real "Go to site" button while the tabs show.
    loads++;
    await idle();
    await page.waitForTimeout(800);
    await page.locator('#main_tabs a[data-value="search"]').click();
    const go = page.locator(`#search_table .search-go:not([data-site="${current}"])`).first();
    await go.waitFor({ state: "visible", timeout: 30000 });
    const target = await go.getAttribute("data-site");
    const keep = i === sites.length - 1;
    await arm(page);
    await go.click();
    if (keep) {
      // a person already on a visible control: the Compare tab link, by keyboard
      await page.evaluate((t) => {
        const a = document.querySelector(`#main_tabs a[data-value="${t}"]`);
        if (a) { a.focus(); window.__tabCheck.keepEl = a; }
      }, KEEP_TAB);
    }
    if (!(await judge(page, `${current} then Search "Go to site" ${target}${keep ? `, focus on the ${KEEP_TAB} link` : ""}${tag}`, target, errors, keep))) failed++;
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
console.log(failed ? `${failed} of ${loads} loads failed: the tab switched back, ready came before the band named the site, focus was not where it belongs, or there was no ready signal.` : `All ${loads} loads kept the chosen tab, with the band naming the site and focus in place at ready.`);
process.exit(failed ? 1 : 0);
