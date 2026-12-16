// =============================================================================
// reports/demo/record_demo.mjs  -  builds the RideWise demo video
//
// What it does
//   1. Reads the narration (narration.json, written by make_narration.R from
//      outputs/tables) and the voice clips (audio/*.wav, made by tts.ps1).
//   2. Writes the title cards (cards/*.html). Every number on them is read from
//      outputs/tables or the pipeline log, never typed in.
//   3. Opens Microsoft Edge (headless, 1920x1080) and drives the REAL dashboard:
//      the login app on :4321 and the demo-session app on :4323. Every screen is
//      captured with the Chrome DevTools screencast.
//   4. Places each voice clip at the moment its sentence was scheduled, writes
//      captions (SRT) and assembles build/RideWise_Demo.mp4 with ffmpeg.
//
// Run (from the project root, with both apps running):
//   node reports/demo/record_demo.mjs
// =============================================================================
import { chromium } from "playwright-core";
import ffmpegPath from "ffmpeg-static";
import fs from "node:fs";
import path from "node:path";
import { execFileSync } from "node:child_process";
import { fileURLToPath, pathToFileURL } from "node:url";

const DEMO = path.dirname(fileURLToPath(import.meta.url));
const ROOT = path.resolve(DEMO, "..", "..");
const OUT = path.join(DEMO, "build");
const FRAMES = path.join(OUT, "frames");
const LOGIN_URL = "http://127.0.0.1:4321/";
const APP_URL = "http://127.0.0.1:4323/";
const GAP_MS = 450;               // silence between sentences
const VIEW = { width: 1536, height: 864 }, DPR = 1.25;   // -> 1920x1080 frames

// ---------------------------------------------------------------- inputs ----
const need = (f) => { if (!fs.existsSync(f)) throw new Error(`Missing ${f}`); return f; };
const narration = JSON.parse(fs.readFileSync(need(path.join(DEMO, "narration.json")), "utf8"));
const N = Object.fromEntries(narration.map((s) => [s.id, s.lines]));

function readWav(file) {             // returns { rate, pcm (16-bit mono Buffer) }
  const b = fs.readFileSync(file);
  let p = 12, rate = 0, ch = 1, bits = 16, pcm = null;
  while (p < b.length - 8) {
    const id = b.toString("ascii", p, p + 4), size = b.readUInt32LE(p + 4);
    if (id === "fmt ") { ch = b.readUInt16LE(p + 10); rate = b.readUInt32LE(p + 12); bits = b.readUInt16LE(p + 22); }
    if (id === "data") pcm = b.subarray(p + 8, p + 8 + size);
    p += 8 + size + (size % 2);
  }
  if (ch !== 1 || bits !== 16 || !pcm) throw new Error(`Unexpected WAV format: ${file}`);
  return { rate, pcm };
}
const clips = {};
for (const s of narration) for (const l of s.lines) clips[l.id] = readWav(need(path.join(DEMO, "audio", `${l.id}.wav`)));
const RATE = Object.values(clips)[0].rate;
const durMs = (id) => (clips[id].pcm.length / 2 / RATE) * 1000;

function readCsv(name) {             // small CSV reader (handles quoted fields)
  const txt = fs.readFileSync(need(path.join(ROOT, "outputs", "tables", `${name}.csv`)), "utf8").trim();
  const rows = [];
  for (const line of txt.split(/\r?\n/)) {
    const out = []; let cur = "", q = false;
    for (let i = 0; i < line.length; i++) {
      const c = line[i];
      if (q) { if (c === '"' && line[i + 1] === '"') { cur += '"'; i++; } else if (c === '"') q = false; else cur += c; }
      else if (c === '"') q = true; else if (c === ",") { out.push(cur); cur = ""; } else cur += c;
    }
    out.push(cur); rows.push(out);
  }
  const [h, ...r] = rows;
  return r.map((x) => Object.fromEntries(h.map((k, i) => [k, x[i]])));
}
const fmt = (x) => Number(x).toLocaleString("en-US", { maximumFractionDigits: 0 });

// ------------------------------------------------------------ title cards ----
const quality = readCsv("quality_summary");
const qv = (m, col = "hourly") => quality.find((r) => r.metric === m)[col];
const kpi = Object.fromEntries(readCsv("kpi_overview").map((r) => [r.kpi, r.display]));
const pipelineLog = fs.readFileSync(need(path.join(DEMO, "pipeline_log.txt")), "utf8").split(/\r?\n/);
const logStart = pipelineLog.findIndex((l) => l.includes("PIPELINE COMPLETE")) - 1;
const logTail = pipelineLog.slice(logStart, logStart + 14).join("\n");
const TEAM = ["Firmalan, Johann Franz F. (Leader)", "Suay, Joseph Miller", "Empeno, Aj", "Francisco, Angelo", "Esgueraa, Chadimeyl"];
const GITHUB = "github.com/johannfranzero/pc25-ridewise";
const logo = pathToFileURL(path.join(ROOT, "dashboard", "www", "logo.svg")).href;
const esc = (s) => s.replace(/&/g, "&amp;").replace(/</g, "&lt;");

const CARD_CSS = `
@import url('https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700;800&family=JetBrains+Mono:wght@400;600&display=swap');
*{box-sizing:border-box;margin:0}
body{width:1536px;height:864px;overflow:hidden;font-family:Inter,'Segoe UI',sans-serif;color:#0E1A2B;background:#F4F6F9}
body.dark{background:radial-gradient(1200px 700px at 80% 10%,#1B2E4B 0%,#0E1A2B 60%);color:#fff}
.pad{padding:64px 88px}
.eyebrow{font-size:15px;font-weight:600;letter-spacing:.14em;text-transform:uppercase;color:#1F4FD1}
.dark .eyebrow{color:#8FB0FF}
h1{font-size:76px;font-weight:800;letter-spacing:-.02em}
h2{font-size:42px;font-weight:750;letter-spacing:-.015em;margin:10px 0 28px}
.muted{color:#5B6B82}.dark .muted{color:#A9B6C9}
.card{background:#fff;border:1px solid #E3E8EF;border-radius:10px;padding:22px 24px}
[data-step]{opacity:0;transform:translateY(14px);transition:opacity .6s ease,transform .6s ease}
[data-step].on{opacity:1;transform:none}
.tag{display:inline-block;font-size:13px;font-weight:600;padding:4px 10px;border-radius:999px;background:#E8EEFC;color:#1F4FD1}
.tag.o{background:#FCEEE7;color:#C2410C}.tag.g{background:#E3F3F1;color:#0F766E}
`;
const STEP_JS = `<script>window.step=k=>document.querySelectorAll('[data-step]').forEach(e=>{if(+e.dataset.step<=k)e.classList.add('on')});</script>`;
const page = (body, cls = "") => `<!DOCTYPE html><html><head><meta charset="utf-8"><style>${CARD_CSS}</style></head><body class="${cls}">${body}${STEP_JS}</body></html>`;

const cards = {
  intro: page(`
  <div class="pad" style="height:100%;display:flex;flex-direction:column;justify-content:center">
    <div data-step="0" style="display:flex;align-items:center;gap:18px"><img src="${logo}" style="height:64px"><span class="eyebrow">System demo</span></div>
    <h1 data-step="0" style="margin-top:22px">RideWise</h1>
    <div data-step="0" style="font-size:28px;font-weight:500;margin-top:8px" class="muted">Industry Statistical Analytics &amp; Predictive Intelligence System, built in R</div>
    <div data-step="1" style="display:flex;gap:14px;margin-top:44px">
      <span class="tag">How the system works</span><span class="tag o">Statistical methods</span><span class="tag g">Insights &amp; recommendations</span></div>
    <div data-step="1" style="margin-top:70px;display:grid;grid-template-columns:repeat(5,auto);gap:10px 30px;font-size:17px;justify-content:start">
      ${TEAM.map((t) => `<div>${esc(t)}</div>`).join("")}</div>
    <div data-step="1" class="muted" style="margin-top:14px;font-size:15px">PC25 – R Language w/Lab · 3.6-BSIT · National Teachers College</div>
  </div>`, "dark"),

  problem: page(`
  <div class="pad">
    <div class="eyebrow" data-step="0">The problem</div>
    <h2 data-step="0">How should the operator size the active fleet, schedule rebalancing crews and time maintenance so supply meets demand?</h2>
    <div data-step="1" style="display:grid;grid-template-columns:repeat(4,1fr);gap:18px">
      ${[["Q1 Weather", "Do mean daily rentals differ across weather conditions?", "One-way ANOVA"],
         ["Q2 Drivers", "Which factors explain daily rental volume, and by how much?", "Linear regression"],
         ["Q3 Peaks", "Can we predict which hours will be high-demand?", "Logistic regression"],
         ["Q4 Outlook", "What daily demand should we expect over the next 8 weeks?", "Time-series forecast"]]
        .map(([a, b, c]) => `<div class="card"><div style="font-weight:700;font-size:20px;color:#1F4FD1">${a}</div><div style="font-size:18px;margin:10px 0 16px;min-height:76px">${b}</div><span class="tag o">${c}</span></div>`).join("")}
    </div>
    <div data-step="2" class="card" style="margin-top:22px;display:flex;gap:40px;align-items:center;font-size:18px">
      <div><div class="muted" style="font-size:14px">Data</div><b>UCI Bike Sharing Dataset</b> · Capital Bikeshare, Washington D.C.</div>
      <div><div class="muted" style="font-size:14px">Hourly records</div><b>${fmt(qv("Rows (raw)"))}</b></div>
      <div><div class="muted" style="font-size:14px">Daily records</div><b>${fmt(qv("Rows (raw)", "daily"))}</b></div>
      <div><div class="muted" style="font-size:14px">License</div><b>CC BY 4.0</b></div>
    </div>
  </div>`),

  pipeline: page(`
  <div class="pad" style="padding-top:52px">
    <div class="eyebrow" data-step="0">How the system works</div>
    <h2 data-step="0" style="margin-bottom:22px">One R pipeline, one source of truth</h2>
    <div style="display:grid;grid-template-columns:1.05fr 1fr;gap:28px">
      <div style="display:flex;flex-direction:column;gap:12px">
        <div data-step="0" class="card" style="padding:14px 20px"><span class="tag">data/raw</span>&nbsp; hour.csv · day.csv <span class="muted">(never modified)</span></div>
        <div data-step="0" class="card" style="padding:14px 20px"><b>04_Analysis_Pipeline.R</b> runs, in order:
          <div style="display:grid;grid-template-columns:1fr 1fr;gap:4px 18px;margin-top:8px;font-size:15px;font-family:'JetBrains Mono',monospace">
          <span>01_clean.R</span><span>05_classification.R</span><span>02_eda.R</span><span>06_ancova.R</span><span>03_inference.R</span><span>07_timeseries.R</span><span>04_regression.R</span><span>08_recommendations.R</span></div></div>
        <div data-step="1" class="card" style="padding:14px 20px"><span class="tag g">outputs/</span>&nbsp; tables (CSV) · models (RDS) · figures (PNG)</div>
        <div data-step="2" style="display:grid;grid-template-columns:1fr 1fr;gap:12px">
          <div class="card" style="padding:14px 20px;border-left:4px solid #1F4FD1"><b>Shiny dashboard</b><div class="muted" style="font-size:15px">9 screens, secure login</div></div>
          <div class="card" style="padding:14px 20px;border-left:4px solid #C2410C"><b>R Markdown report</b><div class="muted" style="font-size:15px">knitted to HTML</div></div></div>
        <div data-step="3" style="display:flex;gap:10px;flex-wrap:wrap"><span class="tag">renv.lock</span><span class="tag">set.seed(2026)</span><span class="tag">here::here()</span><span class="tag o">split before preprocessing</span></div>
      </div>
      <div data-step="1" style="background:#0E1A2B;color:#D6E2F5;border-radius:10px;padding:18px 22px;font-family:'JetBrains Mono',monospace;font-size:15px;line-height:1.5;white-space:pre">${esc(logTail)}</div>
    </div>
  </div>`),

  outro: page(`
  <div class="pad" style="height:100%;display:flex;flex-direction:column;justify-content:center">
    <div style="display:flex;align-items:center;gap:18px"><img src="${logo}" style="height:56px"><span class="eyebrow">Thank you</span></div>
    <h1 style="margin-top:20px;font-size:64px">RideWise</h1>
    <div class="muted" style="font-size:24px;margin-top:6px">${kpi.total_rentals} rentals analysed · ${kpi.days_covered} days · ${kpi.hours_covered} hours · every number computed in R</div>
    <div style="margin-top:46px;display:grid;grid-template-columns:repeat(5,auto);gap:10px 30px;font-size:17px;justify-content:start">${TEAM.map((t) => `<div>${esc(t)}</div>`).join("")}</div>
    <div style="margin-top:40px;font-size:22px"><span class="tag" style="font-size:18px">Source code</span>&nbsp; ${GITHUB}</div>
  </div>`, "dark"),
};
fs.mkdirSync(path.join(DEMO, "cards"), { recursive: true });
for (const [k, html] of Object.entries(cards)) fs.writeFileSync(path.join(DEMO, "cards", `${k}.html`), html);
const cardUrl = (k) => pathToFileURL(path.join(DEMO, "cards", `${k}.html`)).href;

// --------------------------------------------------------------- browser ----
fs.rmSync(OUT, { recursive: true, force: true });
fs.mkdirSync(FRAMES, { recursive: true });
const browser = await chromium.launch({ channel: "msedge", headless: true });
const context = await browser.newContext({ viewport: VIEW, deviceScaleFactor: DPR });
// A visible mouse pointer and a highlight style, injected into every page
await context.addInitScript(() => {
  window.addEventListener("DOMContentLoaded", () => {
    const st = document.createElement("style");
    st.textContent = `.__spot{outline:3px solid #C2410C!important;outline-offset:4px;border-radius:10px;transition:outline-color .3s}
      #__cur{position:fixed;left:0;top:0;width:26px;height:26px;z-index:2147483647;pointer-events:none;transform:translate(-200px,-200px)}
      #__cur svg{transition:transform .12s}#__cur.down svg{transform:scale(.8)}`;
    document.head.appendChild(st);
    const c = document.createElement("div"); c.id = "__cur";
    c.innerHTML = `<svg viewBox="0 0 24 24" width="26" height="26"><path d="M3 2l7.5 19 2.6-8.1L21 10.3z" fill="#0E1A2B" stroke="#fff" stroke-width="1.6" stroke-linejoin="round"/></svg>`;
    document.body.appendChild(c);
    addEventListener("mousemove", (e) => { c.style.transform = `translate(${e.clientX - 3}px,${e.clientY - 2}px)`; }, true);
    addEventListener("mousedown", () => c.classList.add("down"), true);
    addEventListener("mouseup", () => c.classList.remove("down"), true);
  });
});
const pg = await context.newPage();
const cdp = await context.newCDPSession(pg);
const frames = [];
cdp.on("Page.screencastFrame", async ({ data, metadata, sessionId }) => {
  const f = path.join(FRAMES, `f${String(frames.length).padStart(6, "0")}.jpg`);
  fs.writeFileSync(f, Buffer.from(data, "base64"));
  frames.push({ f, t: metadata.timestamp * 1000 });
  cdp.send("Page.screencastFrameAck", { sessionId }).catch(() => {});
});

// ---------------------------------------------------------------- helpers ---
const sleep = (ms) => new Promise((r) => setTimeout(r, Math.max(0, ms)));
const sleepUntil = (t) => sleep(t - Date.now());
let mouse = { x: VIEW.width / 2, y: VIEW.height + 40 };
async function moveTo(x, y, ms = 650) {
  const s = { ...mouse }, n = Math.max(8, Math.round(ms / 16));
  for (let i = 1; i <= n; i++) {
    const k = i / n, e = k < 0.5 ? 2 * k * k : 1 - Math.pow(-2 * k + 2, 2) / 2;
    await pg.mouse.move(s.x + (x - s.x) * e, s.y + (y - s.y) * e);
    await sleep(14);
  }
  mouse = { x, y };
}
async function center(loc) {
  await loc.scrollIntoViewIfNeeded();
  const b = await loc.boundingBox();
  if (!b) throw new Error("Element not visible: " + loc);
  return { x: b.x + b.width / 2, y: b.y + b.height / 2 };
}
async function click(loc, ms) {
  const c = await center(loc);
  await moveTo(c.x, c.y, ms);
  await sleep(120);
  await pg.mouse.down(); await sleep(90); await pg.mouse.up();
}
async function idle(extra = 700) {
  await sleep(300);
  await pg.waitForFunction(() => window.Shiny && !document.documentElement.classList.contains("shiny-busy"), null, { timeout: 60000 });
  await sleep(extra);
}
async function scrollToY(y, ms = 1400) {
  await pg.evaluate(([y, ms]) => new Promise((r) => {
    const s = scrollY, d = Math.max(0, Math.min(y, document.documentElement.scrollHeight - innerHeight)) - s, t0 = performance.now();
    const f = (t) => { const k = Math.min(1, (t - t0) / ms), e = k < .5 ? 2 * k * k : 1 - Math.pow(-2 * k + 2, 2) / 2; scrollTo(0, s + d * e); k < 1 ? requestAnimationFrame(f) : r(); };
    requestAnimationFrame(f);
  }), [y, ms]);
}
async function scrollToEl(loc, offset = 24, ms) {
  const y = await loc.evaluate((el, off) => el.getBoundingClientRect().top + scrollY - off, offset);
  await scrollToY(y, ms);
}
const card = (title) => pg.locator(".rw-card:visible", { has: pg.locator(".rw-card-title", { hasText: title }) }).first();
async function spot(loc, ms = 2600) {
  await loc.evaluate((el, ms) => { el.classList.add("__spot"); setTimeout(() => el.classList.remove("__spot"), ms); }, ms);
}
async function nav(pageId) {
  await click(pg.locator(`.rw-nav-link[data-page="${pageId}"]`));
  await idle(900);
}
// Load a page and make sure its stylesheet and images really loaded. On a
// machine short of memory the browser can drop requests
// (ERR_INSUFFICIENT_RESOURCES), which would leave an unstyled page in the video.
async function goto(url, shiny = false) {
  for (let attempt = 1; attempt <= 4; attempt++) {
    if (url.startsWith("http")) { await pg.goto("about:blank"); await sleep(600); }
    await pg.goto(url, { waitUntil: "load" });
    const ok = await pg.evaluate(() => {
      const css = [...document.styleSheets].filter((s) => s.href && s.href.includes("styles.css"));
      const cssOk = css.every((s) => { try { return s.cssRules.length > 0; } catch { return true; } });
      const imgOk = [...document.images].every((i) => i.complete && i.naturalWidth > 0);
      return cssOk && imgOk && (!location.href.startsWith("http") || css.length > 0);
    });
    if (ok) break;
    console.log(`  reload ${url} (attempt ${attempt}: assets missing)`);
    await sleep(1500);
  }
  await pg.mouse.move(mouse.x, mouse.y);
  if (shiny) await idle(1500); else await sleep(700);
}
const step = (k) => pg.evaluate((k) => window.step && window.step(k), k);

// Scene runner: schedules the scene's sentences back to back from t0, runs the
// on-screen actions (which wait for sentence i with ctx.at(i)), then waits for
// the last sentence to finish.
const plan = [];
async function scene(id, act) {
  const lines = N[id];
  if (!lines) throw new Error(`No narration for scene ${id}`);
  const t0 = Date.now() + 350, starts = [];
  let t = t0;
  for (const l of lines) { starts.push(t); plan.push({ ...l, at: t, dur: durMs(l.id) }); t += durMs(l.id) + GAP_MS; }
  const ctx = { at: (i, off = 0) => sleepUntil(starts[i] + off), end: (i) => starts[i] + durMs(lines[i].id) };
  await act(ctx);
  await sleepUntil(t + 250);
  console.log(`scene ${id.padEnd(16)} done (${((t - t0) / 1000).toFixed(1)} s)`);
}

// ------------------------------------------------------------- warm-up -----
console.log("Warming up the apps...");
await goto(APP_URL, true);
await goto(LOGIN_URL);

// --------------------------------------------------------------- record ----
await goto(cardUrl("intro"));
await cdp.send("Page.startScreencast", { format: "jpeg", quality: 88, maxWidth: 1920, maxHeight: 1080, everyNthFrame: 1 });
await sleep(400);

await scene("intro", async (c) => { await step(0); await c.at(1); await step(1); });

await goto(cardUrl("problem"));
await scene("problem", async (c) => { await step(0); await c.at(1, 600); await step(1); await c.at(2); await step(2); });

await goto(cardUrl("pipeline"));
await scene("pipeline", async (c) => {
  await step(0); await c.at(1, 300); await step(1); await c.at(2, 300); await step(2); await c.at(3, 300); await step(3);
});

await goto(LOGIN_URL);
await scene("login", async (c) => {
  const user = pg.locator("#auth-user_id"), pwd = pg.locator("#auth-user_pwd");
  await c.at(1, -2600);
  await click(user); await pg.keyboard.type("demo.viewer", { delay: 70 });
  await click(pwd); await pg.keyboard.type("not-the-password", { delay: 55 });
  await click(pg.locator("#auth-go_auth"));
  await c.at(2, 1200);
  await goto(APP_URL, true);
  await moveTo(150, 700);
  await spot(pg.locator(".rw-nav").first().or(pg.locator("nav, .rw-sidebar").first()), 3000).catch(() => {});
});

await scene("overview", async (c) => {
  await spot(pg.locator(".rw-kpi-value").first().locator("xpath=ancestor::div[contains(@class,'rw-grid')][1]"), 3500).catch(() => {});
  await c.at(1, 400); await scrollToY(0);
  await c.at(2, 300); await scrollToEl(card("Daily rentals"), 24).catch(() => {});
  await sleep(4500); await scrollToY(99999, 4000);
  await sleep(2500); await scrollToY(0, 1500);
});

await nav("p02");
await scene("quality", async (c) => {
  await c.at(1); await scrollToY(250, 1500);
  await c.at(2, 800); await scrollToY(620, 2000);
  await c.at(3); await scrollToY(99999, 3500);
});

await nav("p03");
await scene("explore", async (c) => {
  await c.at(0, 2500); await spot(pg.locator(".rw-filters"), 3000);
  await c.at(1, 400);
  await click(pg.locator("#ex_daytype label", { hasText: "Working day" })); await idle(300);
  await spot(pg.locator("#ex_count"), 3500);
  await sleep(2500); await scrollToY(480, 2200);
  await c.at(2); await scrollToY(99999, 2500);
  await c.at(2, 4200); await scrollToY(0, 1500);
  await click(pg.locator("#ex_reset")); await idle(300);
});

await nav("p04");
await scene("tests", async (c) => {
  await sleep(2500); await scrollToY(330, 2500);
  await c.at(1, 1000); await scrollToY(760, 2500);
  await c.at(2); await scrollToEl(card("t-test").or(card("Working")).first(), 24, 2000).catch(() => scrollToY(1500, 2000));
  await c.at(3); await scrollToEl(card("Chi-square").or(card("chi-square")).first(), 24, 2000).catch(() => scrollToY(99999, 2000));
});

await nav("p05");
await scene("regression", async (c) => {
  await c.at(1, 300);
  await click(pg.locator("#reg_model label", { hasText: "Simple" })); await idle(300);
  await c.at(1, 7500);
  await click(pg.locator("#reg_model label", { hasText: "selected" })); await idle(300);
  await c.at(2, 400); await spot(pg.locator("#reg_kpis"), 3500);
  await c.at(3); await scrollToEl(card("What-if"), 24, 1600);
  await spot(card("What-if"), 2000);
  const sel = pg.locator("#wi_weather + .selectize-control .selectize-input, #wi_weather ~ .selectize-control .selectize-input").first();
  await click(sel); await sleep(500);
  await click(pg.locator(".selectize-dropdown:visible .option", { hasText: "Rain/Snow" }).first()); await idle(300);
  await spot(pg.locator("#wi_result"), 4000);
  await c.at(4); await scrollToEl(card("Residual diagnostics"), 24, 1800);
  await c.at(4, 4000); await scrollToY(99999, 1500);
});

await nav("p06");
await scene("classification", async (c) => {
  await c.at(0, 3000); await scrollToY(200, 1200);
  await c.at(1, 300); await scrollToEl(card("Decision threshold"), 24, 1500);
  await c.at(2, 1500);
  const handle = pg.locator("#cls_thr").locator("xpath=..").locator(".irs-handle").first();
  const line = await pg.locator("#cls_thr").locator("xpath=..").locator(".irs-line").first().boundingBox();
  const h = await center(handle);
  await moveTo(h.x, h.y); await pg.mouse.down();
  const targetX = line.x + ((0.35 - 0.01) / 0.98) * line.width;
  await moveTo(targetX, h.y, 1600); await pg.mouse.up();
  await pg.evaluate(() => $("#cls_thr").data("ionRangeSlider").update({ from: 0.35 }));
  await idle(300);
  await spot(pg.locator("#cls_cm"), 4000);
  await c.at(3); await scrollToEl(card("baseline").or(card("Baseline")).first(), 24, 1600).catch(() => scrollToY(1100, 1600));
  await c.at(4); await scrollToEl(card("Odds").or(card("odds")).first(), 24, 1600).catch(() => scrollToY(99999, 1600));
});

await nav("p07");
await scene("ancova", async (c) => {
  await sleep(3000); await scrollToY(300, 2000);
  await c.at(1, 300); await scrollToY(700, 2000);
  await c.at(2); await scrollToEl(card("Factorial").or(card("factorial")).first(), 24, 2000).catch(() => scrollToY(99999, 2000));
});

await nav("p08");
await scene("forecast", async (c) => {
  await c.at(1, 300); await scrollToY(500, 2000);
  await c.at(2, 300); await spot(pg.locator("table:visible").last(), 3000).catch(() => {});
  await c.at(3, 200); await scrollToY(0, 1500);
  await click(pg.locator("#fc_h label", { hasText: "14 days" })); await idle(1000);
  await click(pg.locator("#fc_h label", { hasText: "28 days" })); await idle(1000);
  await click(pg.locator("#fc_h label", { hasText: "56 days" })); await idle(300);
});

await nav("p09");
await scene("recommendations", async (c) => {
  const recCards = pg.locator(".rw-card:visible").filter({ hasText: "Owner" });
  for (let i = 1; i <= 4; i++) {
    await c.at(i, -200);
    const r = recCards.nth(i - 1);
    if (await r.count()) { await scrollToEl(r, 90, 1000).catch(() => {}); await spot(r, durMs(N.recommendations[i].id)).catch(() => {}); }
  }
});

await goto(pathToFileURL(path.join(ROOT, "reports", "02_Project_Report.html")).href);
await scene("limits", async (c) => {
  await pg.evaluate(() => document.getElementById("limitations").scrollIntoView());
  await c.at(1); await pg.evaluate(() => document.getElementById("ethics-and-privacy").scrollIntoView());
  await c.at(2); await scrollToY(0, 1);
  await sleep(600); await scrollToY(4000, 5000);
});

await goto(APP_URL, true);
await scene("outro", async (c) => {
  await click(pg.locator("#logout"), 900);
  await pg.waitForURL(/signed_out/, { timeout: 15000 });
  await pg.mouse.move(mouse.x, mouse.y);
  await c.at(1, 600);
  await pg.goto(cardUrl("outro"), { waitUntil: "load" });
});
await sleep(1500);
const endT = Date.now();
await cdp.send("Page.stopScreencast");
await sleep(300);
await browser.close();
console.log(`Captured ${frames.length} frames`);

// -------------------------------------------------------------- assemble ----
const t0 = frames[0].t, totalMs = endT - t0;
// 1. Narration track: each clip at its scheduled time
const pcm = Buffer.alloc(Math.ceil((totalMs / 1000) * RATE) * 2);
for (const p of plan) {
  const off = Math.round(((p.at - t0) / 1000) * RATE) * 2;
  clips[p.id].pcm.copy(pcm, off, 0, Math.min(clips[p.id].pcm.length, pcm.length - off));
}
const hdr = Buffer.alloc(44);
hdr.write("RIFF", 0); hdr.writeUInt32LE(36 + pcm.length, 4); hdr.write("WAVEfmt ", 8);
hdr.writeUInt32LE(16, 16); hdr.writeUInt16LE(1, 20); hdr.writeUInt16LE(1, 22); hdr.writeUInt32LE(RATE, 24);
hdr.writeUInt32LE(RATE * 2, 28); hdr.writeUInt16LE(2, 32); hdr.writeUInt16LE(16, 34); hdr.write("data", 36); hdr.writeUInt32LE(pcm.length, 40);
fs.writeFileSync(path.join(OUT, "narration.wav"), Buffer.concat([hdr, pcm]));

// 2. Captions: long sentences are split into chunks timed by their length
const ts = (ms) => { const d = new Date(Math.max(0, ms)); return d.toISOString().substring(11, 23).replace(".", ","); };
let srt = "", n = 0;
for (const p of plan) {
  const words = p.caption.split(" "), parts = Math.ceil(p.caption.length / 90), per = Math.ceil(words.length / parts);
  const chunks = []; for (let i = 0; i < words.length; i += per) chunks.push(words.slice(i, i + per).join(" "));
  let s = p.at - t0; const total = chunks.reduce((a, x) => a + x.length, 0);
  for (const ch of chunks) {
    const d = p.dur * (ch.length / total);
    srt += `${++n}\n${ts(s)} --> ${ts(s + d)}\n${ch}\n\n`; s += d;
  }
}
fs.writeFileSync(path.join(OUT, "captions.srt"), srt);

// 3. Frames -> constant 30 fps video timeline
let list = "ffconcat version 1.0\n";
frames.forEach((fr, i) => {
  const next = i + 1 < frames.length ? frames[i + 1].t : endT;
  list += `file 'frames/${path.basename(fr.f)}'\nduration ${((next - fr.t) / 1000).toFixed(4)}\n`;
});
list += `file 'frames/${path.basename(frames.at(-1).f)}'\n`;
fs.writeFileSync(path.join(OUT, "frames.txt"), list);

const style = "Fontname=Segoe UI,Fontsize=11,PrimaryColour=&H00FFFFFF,OutlineColour=&H202B1A0E,BackColour=&H202B1A0E,BorderStyle=3,Outline=8,Shadow=0,MarginV=22,MarginL=60,MarginR=60";
const common = ["-y", "-loglevel", "error", "-f", "concat", "-safe", "0", "-i", "frames.txt", "-i", "narration.wav"];
const venc = ["-c:v", "libx264", "-preset", "medium", "-crf", "20", "-pix_fmt", "yuv420p", "-c:a", "aac", "-b:a", "160k", "-movflags", "+faststart", "-shortest"];
execFileSync(ffmpegPath, [...common, "-vf", `fps=30,scale=1920:1080,subtitles=captions.srt:force_style='${style}'`, ...venc, "RideWise_Demo.mp4"], { cwd: OUT, stdio: "inherit" });
execFileSync(ffmpegPath, [...common, "-vf", "fps=30,scale=1920:1080", ...venc, "RideWise_Demo_no_captions.mp4"], { cwd: OUT, stdio: "inherit" });
console.log(`Done: ${(totalMs / 1000).toFixed(1)} s -> ${path.join(OUT, "RideWise_Demo.mp4")}`);
