// Screenshots for vignettes/getting_started.Rmd (man/figures/guide-*.png).
// 1. Run the guide's prepare_data() and generate_shiny() code, saving to <dir> (current metaUI installed).
// 2. Rscript -e 'metaUI::preview_app("<dir>", port = 8834, launch.browser = FALSE)'
//    Rscript -e 'shiny::runApp("<dir>", port = 8835, launch.browser = FALSE)'
// 3. node tools/guide-screenshots.cjs <outdir>   (METAUI_PLAYWRIGHT, METAUI_CHROMIUM optional)
// 4. Compress: python3 tools/readme-screenshots.py <outdir> man/figures
const { chromium } = require(process.env.METAUI_PLAYWRIGHT || 'playwright');
const fs = require('node:fs');
const path = require('node:path');
const out = process.argv[2] || 'guide-shots';
fs.mkdirSync(out, { recursive: true });
(async () => {
  const browser = await chromium.launch(process.env.METAUI_CHROMIUM ? { executablePath: process.env.METAUI_CHROMIUM } : {});
  const ctx = await browser.newContext({ viewport: { width: 1280, height: 820 }, deviceScaleFactor: 1.5, colorScheme: 'light' });
  const errors = [];
  for (const [name, port] of [['preview', 8834], ['summary', 8835]]) {
    const p = await ctx.newPage();
    p.on('pageerror', e => errors.push(`${name}: ${e}`));
    await p.goto(`http://127.0.0.1:${port}/`);
    await p.waitForSelector('#effectestimate table', { timeout: 240000 });
    await p.waitForTimeout(800);
    await p.waitForFunction(() => !document.documentElement.classList.contains('shiny-busy') && !document.querySelector('.tab-pane.active .recalculating'), { timeout: 240000 });
    await p.waitForTimeout(1500);
    await p.screenshot({ path: path.join(out, `guide-${name}.png`) });
  }
  await browser.close();
  if (errors.length) { console.error(errors); process.exit(1); }
})();
