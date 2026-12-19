// Key app screenshots for README.md and vignettes/app_walkthrough.Rmd (man/figures/app-*.png).
// 1. Rscript tools/readme-fixture.R <dir>      (fresh directory, current metaUI installed)
// 2. Rscript -e 'shiny::runApp("<dir>", port = 8833, launch.browser = FALSE)'
// 3. node tools/readme-screenshots.cjs [outdir]   (METAUI_PLAYWRIGHT, METAUI_CHROMIUM, METAUI_URL optional)
// 4. Compress: python3 tools/readme-screenshots.py <outdir> man/figures
const { chromium } = require(process.env.METAUI_PLAYWRIGHT || 'playwright');
const fs = require('node:fs');
const path = require('node:path');
const url = process.env.METAUI_URL || 'http://127.0.0.1:8833/';
const out = process.argv[2] || 'readme-shots';
fs.mkdirSync(out, { recursive: true });
const idle = async p => {
  await p.waitForTimeout(800);
  await p.waitForFunction(() => !document.documentElement.classList.contains('shiny-busy'), { timeout: 240000 }).catch(() => {});
  await p.waitForFunction(() => {
    const pane = document.querySelector('.tab-pane.active');
    return pane && !/Preparing /.test(pane.innerText) && !pane.querySelector('.recalculating');
  }, { timeout: 240000 });
  await p.waitForTimeout(1500);
};
const tab = async (p, t) => { await p.locator('.nav-tabs > li > a', { hasText: t }).first().click(); await idle(p); };
(async () => {
  const browser = await chromium.launch(process.env.METAUI_CHROMIUM ? { executablePath: process.env.METAUI_CHROMIUM } : {});
  const W = 1280, H = 820;
  const ctx = await browser.newContext({ viewport: { width: W, height: H }, deviceScaleFactor: 1.5, colorScheme: 'light' });
  const p = await ctx.newPage();
  const errors = [];
  p.on('pageerror', e => errors.push(String(e)));
  await p.goto(url);
  await p.waitForSelector('#effectestimate table', { timeout: 240000 });
  await idle(p);
  const shot = (name, h = H) => p.screenshot({ path: path.join(out, `app-${name}.png`), clip: { x: 0, y: 0, width: W, height: h } });
  // Detail tabs: the main panel only (no title bar or filters), so the text stays legible in the README.
  const panel = async (name, h = 700) => {
    const box = await p.evaluate(() => {
      const r = document.querySelector('.nav-tabs').closest('.col-sm-8, .col-md-8, main, [role="main"]') || document.querySelector('.nav-tabs').parentElement;
      const b = r.getBoundingClientRect(), t = document.querySelector('.nav-tabs').getBoundingClientRect();
      return { x: Math.floor(b.left), y: Math.floor(t.top - 16) };
    });
    await p.screenshot({ path: path.join(out, `app-${name}.png`), clip: { x: box.x, y: box.y, width: W - box.x, height: h } });
  };
  await shot('summary', 830);
  await tab(p, 'Forest plot'); await panel('forest');
  await tab(p, 'Moderation');
  await p.evaluate(() => {
    const s = document.querySelector('.tab-pane.active select');
    const values = s.selectize ? Object.keys(s.selectize.options) : [...s.options].map(o => o.value);
    const v = values.find(x => /Stimulus/.test(x));
    if (s.selectize) s.selectize.setValue(v); else { s.value = v; $(s).trigger('change'); }
  });
  await idle(p); await idle(p);
  await panel('moderation', 780);
  await tab(p, 'Publication bias'); await panel('publication-bias', 722);
  await tab(p, 'Sample'); await panel('sample');
  await tab(p, 'Outlier diagnostics'); await panel('outliers');
  await browser.close();
  if (errors.length) { console.error(errors); process.exit(1); }
})();
