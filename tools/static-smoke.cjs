// Starts an exported static site in a browser, opens every tab, refits a narrower selection and downloads every file.
// Usage: node tools/static-smoke.cjs SITE_DIR [webkit|safari|chromium|firefox] [seconds]
// "safari" drives the installed Safari through safaridriver (macOS only); the others need Playwright.
const http = require('http'), fs = require('fs'), path = require('path');
const { spawn } = require('child_process');
const [, , root, engine = 'webkit', limit = '240'] = process.argv;
const types = { '.html': 'text/html', '.js': 'text/javascript', '.mjs': 'text/javascript', '.css': 'text/css',
  '.json': 'application/json', '.wasm': 'application/wasm', '.svg': 'image/svg+xml' };
const sleep = ms => new Promise(r => setTimeout(r, ms));
const server = http.createServer((req, res) => {
  let file = path.join(root, decodeURIComponent(new URL(req.url, 'http://x').pathname));
  if (file.endsWith('/')) file += 'index.html';
  if (path.relative(root, file).startsWith('..')) { res.writeHead(403); return res.end(); }
  fs.readFile(file, (error, body) => {
    if (error) { res.writeHead(404); return res.end(); }
    res.writeHead(200, { 'Content-Type': types[path.extname(file)] || 'application/octet-stream' });
    res.end(body);
  });
});
// Runs in the page: the app sits in same-origin nested frames.
const probe = `(function(tab) {
  function find(w) { try { if (w.document.querySelector('#go') && w.Shiny) return w; } catch (e) { return null; }
    for (var i = 0; i < w.frames.length; i++) { var f = find(w.frames[i]); if (f) return f; } return null; }
  var w = find(window); if (!w) return { state: 'loading', text: document.body.innerText.slice(0, 300) };
  var d = w.document, tabs = Array.from(d.querySelectorAll('.nav-tabs a')).map(function(a) { return a.innerText.trim(); });
  if (tab) Array.from(d.querySelectorAll('.nav-tabs a')).filter(function(a) { return a.innerText.trim() === tab; })[0].click();
  var pane = d.querySelector('.tab-content > .active');
  return { state: 'app', tabs: tabs, estimate: (d.querySelector('.metaui-primary-value') || {}).innerText,
    busy: d.documentElement.classList.contains('shiny-busy'), text: pane ? pane.innerText.slice(0, 4000) : '',
    active: (d.querySelector('.nav-tabs .active') || {}).innerText,
    errors: Array.from(d.querySelectorAll('.tab-content > .active .shiny-output-error')).map(function(e) { return e.innerText; }).filter(Boolean),
    images: Array.from(d.querySelectorAll('.tab-content > .active .shiny-plot-output')).filter(function(p) { return p.offsetWidth; })
      .map(function(p) { var i = p.querySelector('img'); return !!i && i.complete && i.naturalWidth > 0; }),
    disconnected: !!d.querySelector('#shiny-disconnected-overlay') };
})`;
// Runs a statement in the app's window, called w.
const inApp = code => `(function() { function find(f) { try { if (f.document.querySelector('#go') && f.Shiny) return f; } catch (e) { return null; }
  for (var i = 0; i < f.frames.length; i++) { var g = find(f.frames[i]); if (g) return g; } return null; } var w = find(window); ${code} })()`;
async function playwright(url) {
  const browser = await require('playwright')[engine].launch(), page = await browser.newPage({ viewport: { width: 1380, height: 900 } });
  const errors = []; page.on('pageerror', e => { errors.push(e.message); console.log('page error:', e.message); });
  page.on('console', m => { if (m.type() === 'error' || /exceed|error/i.test(m.text())) console.log('console:', m.text().slice(0, 4000)); });
  await page.goto(url);
  return { errors, evaluate: code => page.evaluate(code), shot: name => process.env.SHOTS && page.screenshot({ path: path.join(process.env.SHOTS, name + '.png') }), close: () => browser.close(), name: engine + ' ' + browser.version() };
}
async function safari(url) {
  const driver = spawn('safaridriver', ['-p', '4445'], { stdio: 'inherit' }); await sleep(2000);
  const call = async (method, route, body) => {
    const r = await (await fetch('http://127.0.0.1:4445' + route, { method, body: body && JSON.stringify(body) })).json();
    if (r.value && r.value.error) throw new Error(r.value.message); return r.value;
  };
  const session = await call('POST', '/session', { capabilities: { alwaysMatch: { browserName: 'safari' } } }), base = '/session/' + session.sessionId;
  await call('POST', base + '/url', { url });
  return { evaluate: code => call('POST', base + '/execute/sync', { script: 'return ' + code, args: [] }), shot: () => {},
    close: async () => { await call('DELETE', base); driver.kill(); }, name: 'Safari ' + session.capabilities.browserVersion };
}
server.listen(0, '127.0.0.1', async () => {
  const url = `http://127.0.0.1:${server.address().port}/`, start = Date.now();
  let failed = false, page;
  try {
    page = await (engine === 'safari' ? safari : playwright)(url);
    console.log(page.name);
    const until = async (test, seconds, what) => {
      let last; const end = Date.now() + seconds * 1000;
      while (Date.now() < end) { last = await page.evaluate(probe + '()').catch(e => ({ state: 'navigating', text: e.message })); if (last.disconnected) break; if (test(last)) return last; await sleep(500); }
      throw new Error(`${what} not ready: ${JSON.stringify(last)}`);
    };
    const seconds = () => ((Date.now() - start) / 1000).toFixed(1) + ' s';
    const app = await until(s => s.estimate && !s.busy, +limit, 'Summary');
    if (page.errors) page.errors.length = 0; // the page reloads itself while starting, which cancels requests
    // safaridriver does not report page errors, so the page and the app collect their own.
    await page.evaluate(inApp(`w.top.pageErrors = []; [w.top, w].forEach(function(f) {
      f.addEventListener('error', function(e) { if (e.message) w.top.pageErrors.push(e.message); });
      f.addEventListener('unhandledrejection', function(e) { w.top.pageErrors.push(String(e.reason)); }); });`));
    console.log('app tabs:', app.tabs.join(', ')); console.log(`Summary after ${seconds()}: ${app.estimate}`);
    // An export with a saved page is only fast if the app accepts it, which it does silently.
    if (fs.readFileSync(path.join(root, 'app.json'), 'utf8').includes('"page.rds"') &&
        !await page.evaluate(inApp(`return !!w.document.querySelector('script[src*="/metaui-page/"]');`))) throw new Error('the app did not use its saved page');
    for (const tab of app.tabs.filter(t => t && t !== 'Summary' && (!process.env.TAB || t === process.env.TAB))) {
      await page.evaluate(probe + `(${JSON.stringify(tab)})`); await sleep(1000);
      const s = await until(x => (x.active || '').trim() === tab && !x.busy && x.text.length > 80 && x.images.every(Boolean), +(process.env.TAB_SECONDS || 120), tab);
      if (s.errors.length) throw new Error(`${tab}: ${s.errors.join('; ')}`);
      await page.shot(tab); console.log(`${tab} after ${seconds()}`);
    }
    if (app.tabs.includes('Publication bias')) {
      await page.evaluate(probe + `('Publication bias')`); await sleep(1000);
      await page.evaluate(inApp(`var b = w.document.querySelector('#zcurve_bootstrap'); if (b) b.click();`)); await sleep(1000);
      await until(x => !x.busy && x.images.every(Boolean), 120, 'Z-curve bootstrap'); console.log(`Z-curve bootstrap after ${seconds()}`);
    }
    await page.evaluate(probe + `('Summary')`);
    await page.evaluate(inApp(`w.$('#outliers_z_scores').data('ionRangeSlider').update({ from: -1, to: 1 });`)); await sleep(2000);
    await page.evaluate(inApp(`w.$('#go').trigger('click');`));
    const refit = await until(s => s.estimate && !s.busy && s.estimate !== app.estimate, 120, 'Refit'); await page.shot('refit');
    console.log(`Refit after ${seconds()}: ${refit.estimate}`);
    await page.evaluate(inApp(`w.downloads = {}; Array.from(w.document.querySelectorAll('a.shiny-download-link')).filter(function(a) { return a.getAttribute('href'); }).reduce(function(before, a) {
      return before.then(function() { return w.fetch(a.href).then(function(r) { return r.blob().then(function(b) { w.downloads[a.id] = r.ok ? b.size : -r.status; }); })
        .catch(function(e) { w.downloads[a.id] = String(e); }); }); }, Promise.resolve()).then(function() { w.downloads.done = true; });`));
    let files; for (let i = 0; i < 240; i++) { files = JSON.parse(await page.evaluate(inApp('return JSON.stringify(w.downloads);'))); if (files.done) break; await sleep(500); }
    console.log(`Downloads after ${seconds()}: ${JSON.stringify(files)}`);
    if (!files.done || Object.values(files).some(size => size !== true && !(size > 0))) throw new Error('a download failed');
    const missing = ['executeDownload', 'executeCodeDownload', 'executeQuartoDownload', 'executeBundleDownload', 'executeSelectedCsv', 'forest_pdf'].filter(id => !(id in files));
    if (missing.length) throw new Error('downloads not offered: ' + missing.join(', '));
    const errors = [...(page.errors || []), ...JSON.parse(await page.evaluate(inApp('return JSON.stringify(w.top.pageErrors);')))];
    if (errors.length) throw new Error('page errors: ' + errors.join('; '));
  } catch (e) { failed = true; console.error('FAILED', e.message); }
  if (page) await page.close().catch(() => {});
  server.close(); process.exit(failed ? 1 : 0);
});
