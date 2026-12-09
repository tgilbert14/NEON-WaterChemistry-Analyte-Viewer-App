#!/usr/bin/env node

// A real browser session against the Water Chemistry app: a deep link, three
// tabs, a site change through the picker map, the map's markers, and a dialog
// opened from a dialog. The curl smoke proves the HTML arrived; this proves the
// Shiny session works.
// Pattern from NEON-My-Little-Inverts scripts/post_deploy_browser.mjs.
//
// Every check that depends on the server applying a state change (the ?site=
// deep link, the mapExplore site change) polls for up to 90 s instead of
// reading the page once. On a cold start right after a deploy, Actions run
// 40776451098 (2026-10-28) found Shiny idle while the context band still named
// the default site SYCA; the deep link landed later and a warm re-run passed.
//
// usage: node scripts/browser_smoke.mjs <base-url>
//        (or BROWSER_SMOKE_URL=<base-url> node scripts/browser_smoke.mjs)

import { chromium } from "playwright";

const base = process.argv[2] || process.env.BROWSER_SMOKE_URL;
const expectedTitle = "NEON Water Chemistry · Analyte Viewer";
const snagText = "This view hit a snag";
const tabs = ["Compare", "Relationship", "Seasonal pattern"];
const minMarkers = 30;
const timeout = Number(process.env.BROWSER_SMOKE_TIMEOUT_MS || 180_000);
const stateTimeout = Number(process.env.BROWSER_SMOKE_STATE_TIMEOUT_MS || 90_000);

function fail(message) {
  throw new Error(`Water Chemistry browser smoke failed: ${message}`);
}

if (!base) {
  console.error("usage: node scripts/browser_smoke.mjs <base-url>");
  process.exit(2);
}

// Shiny is idle once html.shiny-busy has stayed off for a quiet window; one
// idle tick between two renders is not enough.
async function waitIdle(page, label) {
  await page.evaluate(() => { window.__wcIdleSince = undefined; });
  try {
    await page.waitForFunction(
      () => {
        if (!window.Shiny || !window.Shiny.shinyapp
            || !window.Shiny.shinyapp.isConnected()) return false;
        const busy = document.documentElement.classList.contains("shiny-busy");
        const now = Date.now();
        if (busy || window.__wcIdleSince === undefined) {
          window.__wcIdleSince = busy ? undefined : now;
          return false;
        }
        return now - window.__wcIdleSince >= 1500;
      },
      null,
      { timeout, polling: 250 },
    );
  } catch {
    fail(`${label}: Shiny did not reach idle within ${timeout / 1000} s`);
  }
  if (await page.locator("#shiny-disconnected-overlay").count()) {
    fail(`${label}: the Shiny session disconnected`);
  }
}

// Poll until the context band's site code names `code`; the server applies
// the deep link and site changes after the first idle tick on a cold start.
async function waitForBandSite(page, code, label) {
  const started = Date.now();
  try {
    await page.waitForFunction(
      (want) => (document.querySelector(".context-band .cb-site-code")?.textContent || "").includes(want),
      code,
      { timeout: stateTimeout, polling: 250 },
    );
  } catch {
    const band = await page.locator(".context-band .cb-site-code").textContent().catch(() => "");
    const waited = ((Date.now() - started) / 1000).toFixed(1);
    fail(`${label}: the context band names "${(band || "").trim()}", not ${code}, after waiting ${waited} s`);
  }
}

async function requireNoSnag(page, label) {
  const hit = await page.evaluate(
    (text) => document.body.textContent.includes(text),
    snagText,
  );
  if (hit) fail(`${label}: the page shows "${snagText}"`);
}

function requireNoPageErrors(errors, label) {
  if (errors.length) fail(`${label}: pageerror ${errors.join(" | ")}`);
}

async function clickChangeSite(page, label) {
  const link = page.locator("#changeSite");
  try {
    await link.waitFor({ state: "visible", timeout });
  } catch {
    fail(`${label}: #changeSite is not visible`);
  }
  await link.click();
  await waitIdle(page, label);
}

// The one place a dialog opens from a dialog: "About this site" in a map popup,
// then "How this site was sampled" inside it. Shiny replaces the open dialog
// without closing it, so Bootstrap kept the page locked (overflow: hidden) after
// the last one closed, until www/dialog-focus.js. Opened from the keyboard and
// closed with Escape: the page must scroll again and focus must be back on the
// "About this site" button. Returns how far an 800 px wheel moved the page.
async function dialogChain(page, code) {
  const label = `${code} About this site, then How this site was sampled`;
  const opened = await page.evaluate((site) => {
    const widget = window.HTMLWidgets && window.HTMLWidgets.find("#map");
    const map = widget && widget.getMap && widget.getMap();
    if (!map) return false;
    let hit = null;
    map.eachLayer((layer) => {
      const popup = !hit && layer.getPopup && layer.getPopup();
      const content = popup && popup.getContent();
      if (typeof content === "string" && content.includes(`'mapInfo','${site}'`)) hit = layer;
    });
    if (hit) hit.openPopup();
    return !!hit;
  }, code);
  if (!opened) fail(`${label}: no map popup names ${code}`);
  const about = page.locator(".leaflet-popup-content .wc-pop-info").first();
  await about.waitFor({ state: "visible", timeout: stateTimeout });
  await about.focus();
  await page.keyboard.press("Enter");
  const inner = page.locator(".modal.show a.info-link", { hasText: "How this site was sampled" }).first();
  try {
    await inner.waitFor({ state: "visible", timeout: stateTimeout });
  } catch {
    fail(`${label}: the About this site dialog did not show its sampling link`);
  }
  await inner.focus();
  await page.keyboard.press("Enter");
  // Escape reaches Bootstrap once the dialog has finished opening and holds focus.
  try {
    await page.waitForFunction(() => {
      const m = document.querySelector(".modal.show");
      const a = document.activeElement;
      return !!m && /sampled/i.test(m.querySelector(".modal-title")?.textContent || "") &&
        getComputedStyle(m).opacity === "1" && !!a && m.contains(a);
    }, null, { timeout: stateTimeout, polling: 100 });
  } catch {
    fail(`${label}: the sampling dialog did not replace the first one`);
  }
  await page.keyboard.press("Escape");
  try {
    await page.waitForFunction(() => !document.querySelector(".modal.show, .modal-backdrop"),
      null, { timeout: stateTimeout, polling: 100 });
  } catch {
    fail(`${label}: the dialog did not close on Escape`);
  }
  await page.waitForTimeout(300);
  const after = await page.evaluate(() => {
    const el = document.activeElement;
    return {
      overflow: document.body.style.overflow,
      paddingRight: document.body.style.paddingRight,
      focus: el && el.classList.contains("wc-pop-info") ? "about" : `${el ? el.tagName : "none"} "${((el && el.textContent) || "").trim().slice(0, 30)}"`,
    };
  });
  if (after.overflow || after.paddingRight) {
    fail(`${label}: after the last dialog closed the page keeps overflow "${after.overflow}" and padding-right "${after.paddingRight}"`);
  }
  if (after.focus !== "about") fail(`${label}: focus is on ${after.focus}, not on the About this site button`);
  // The wheel goes to the page margin, right of the splash: over the map it
  // would zoom the map instead.
  await page.evaluate(() => window.scrollTo(0, 0));
  const view = page.viewportSize();
  await page.mouse.move(view.width - 40, Math.round(view.height * 0.6));
  await page.mouse.wheel(0, 800);
  await page.waitForTimeout(800);
  const { moved, room } = await page.evaluate(() => ({
    moved: Math.round(window.scrollY),
    room: document.documentElement.scrollHeight - window.innerHeight,
  }));
  await page.evaluate(() => window.scrollTo(0, 0));
  if (room > 0 && moved <= 0) fail(`${label}: an 800 px mouse wheel moved the page ${moved} px`);
  return moved;
}

const browser = await chromium.launch({ headless: true });
try {
  const page = await browser.newPage({ viewport: { width: 1280, height: 900 } });
  page.setDefaultTimeout(timeout);
  const pageErrors = [];
  page.on("pageerror", (error) => pageErrors.push(error.message));

  const url = new URL(base);
  url.searchParams.set("site", "REDB");
  const response = await page.goto(url.href, { waitUntil: "domcontentloaded", timeout });
  if (!response || !response.ok()) {
    fail(`navigation to ${url.href} returned ${response ? response.status() : "no response"}`);
  }
  await waitIdle(page, "REDB deep link");

  const shell = await page.evaluate(() => ({
    title: document.title,
    lang: document.documentElement.getAttribute("lang"),
    heavy: typeof window.WC_HEAVY,
  }));
  if (shell.heavy !== "object") fail(`typeof window.WC_HEAVY is ${shell.heavy}, not object`);
  if (shell.title !== expectedTitle) fail(`document.title is "${shell.title}", not "${expectedTitle}"`);
  if (shell.lang !== "en") fail(`<html lang> is "${shell.lang}", not "en"`);
  await waitForBandSite(page, "REDB", "REDB deep link");
  await waitIdle(page, "REDB deep link applied");
  await requireNoSnag(page, "REDB deep link");

  for (const tab of tabs) {
    const link = page.locator(`#main_tabs a[data-value="${tab}"]`);
    if (!(await link.count())) fail(`no "${tab}" tab`);
    await link.click();
    await waitIdle(page, `REDB ${tab} tab`);
    await requireNoSnag(page, `REDB ${tab} tab`);
  }
  requireNoPageErrors(pageErrors, "REDB tabs");

  // The climate driver card on the Seasonal pattern tab (the last tab above):
  // it shows only when R/climate.R, data/climate_aquatic.rds,
  // data/driver_priors.csv and data/annual_signals.rds all loaded, so this also
  // proves they were published. REDB's card names its setting and the pixel
  // caveat (snow that falls higher in the catchment is not counted).
  const cardBody = page.locator(".drv-card .drv-body").first();
  try {
    await cardBody.waitFor({ state: "visible", timeout: stateTimeout });
  } catch {
    fail("REDB Seasonal pattern: the climate driver card did not show");
  }
  const cardText = ((await cardBody.textContent()) || "").replace(/\s+/g, " ").trim();
  for (const want of ["Semi-arid mountain stream", "Expected main driver", "Weather is read at the sampling point"]) {
    if (!cardText.includes(want)) fail(`REDB climate card lacks "${want}": "${cardText.slice(0, 200)}"`);
  }

  await clickChangeSite(page, "first Change site");
  await page.evaluate(() => window.Shiny.setInputValue("mapExplore", "ARIK", { priority: "event" }));
  await waitForBandSite(page, "ARIK", "ARIK via mapExplore");
  await waitIdle(page, "ARIK via mapExplore");
  const arik = await page.locator(".context-band").textContent().catch(() => "");
  if (!arik || !arik.includes("Arikaree River")) {
    fail(`after mapExplore ARIK the context band reads "${(arik || "").trim().slice(0, 120)}"`);
  }
  await requireNoSnag(page, "ARIK via mapExplore");

  await clickChangeSite(page, "second Change site");
  let markers = 0;
  try {
    await page.waitForFunction(
      (min) => {
        const el = document.getElementById("map");
        const widget = el && window.HTMLWidgets && window.HTMLWidgets.find("#map");
        const map = widget && widget.getMap && widget.getMap();
        if (!map || !window.L) return false;
        let n = 0;
        map.eachLayer((layer) => { if (layer instanceof window.L.CircleMarker) n += 1; });
        window.__wcMarkers = n;
        return n >= min;
      },
      minMarkers,
      { timeout: 60_000, polling: 500 },
    );
  } catch {
    // fall through to the count below
  }
  markers = await page.evaluate(() => window.__wcMarkers || 0);
  if (markers < minMarkers) fail(`the picker map has ${markers} CircleMarker layers, fewer than ${minMarkers}`);
  const scrolled = await dialogChain(page, "SYCA");
  requireNoPageErrors(pageErrors, "the session");

  console.log(
    `OK: ${base} · REDB deep link, ${tabs.join(", ")} tabs, the REDB climate card, ARIK via mapExplore, ${markers} map markers, a dialog opened from a dialog (focus back on About this site, the page scrolls ${scrolled} px), no pageerror.`,
  );
} finally {
  await browser.close();
}
