// Responsive Option A (wide right panel) + Option F (narrow/mobile in-plot readout & card)
// browser verification for Outlier diagnostics.
const { chromium } = require(process.env.METAUI_PLAYWRIGHT || 'playwright');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const { spawn } = require('node:child_process');

const root = process.env.METAUI_OUTLIER_DIR;
assert(root, 'Set METAUI_OUTLIER_DIR to the fresh outlier-fixture.R output directory');
const evidence = path.join(root, 'evidence');
fs.mkdirSync(evidence, { recursive: true });
const port = Number(process.env.METAUI_OUTLIER_PORT || 8779);
const url = `http://127.0.0.1:${port}/`;
const log = fs.createWriteStream(path.join(evidence, 'shiny.log'));
const server = spawn('Rscript', ['--vanilla', '-e',
  `shiny::runApp('.',host='127.0.0.1',port=${port},launch.browser=FALSE)`],
  { cwd: path.join(root, 'app'), env: process.env });
server.stdout.pipe(log);
server.stderr.pipe(log);
let serverError;
server.on('error', e => { serverError = e; });
let browser, page;
const errors = [];

async function waitServer() {
  for (let i = 0; i < 120; i++) {
    if (serverError) throw serverError;
    if (server.exitCode !== null) throw Error(`Shiny exited with ${server.exitCode}; see shiny.log`);
    try {
      const response = await fetch(url);
      if (response.ok) {
        if (!(await response.text()).includes('Synthetic outlier cluster fixture'))
          throw Error('Selected port serves another application; choose METAUI_OUTLIER_PORT');
        return;
      }
    } catch (error) {
      if (error.message.includes('Selected port')) throw error;
    }
    await new Promise(resolve => setTimeout(resolve, 250));
  }
  throw Error('Shiny did not become reachable in 30 seconds');
}

async function getOutlierPoints(p) {
  return p.evaluate(() => {
    const svg = document.querySelector('#violin .metaui-dist-svg');
    const dataEl = document.querySelector('#violin .metaui-outlier-data');
    if (!svg || !dataEl) return [];
    const data = JSON.parse(dataEl.textContent);
    return [...svg.querySelectorAll('.metaui-dist-dots .metaui-dist-dot')].map((c, i) => {
      const r = c.getBoundingClientRect();
      return {
        idx: i,
        x: r.left + r.width / 2,
        y: r.top + r.height / 2,
        xPlot: data.points[i].x,
        title: data.points[i].title
      };
    });
  });
}

async function countCoveredDots(p) {
  return p.evaluate(() => {
    const vis = el => {
      const cs = getComputedStyle(el);
      const r = el.getBoundingClientRect();
      return cs.display !== 'none' && cs.visibility !== 'hidden' && r.width > 0 && r.height > 0 && el.getClientRects().length > 0;
    };
    const dots = [...document.querySelectorAll('#violin .metaui-dist-dots .metaui-dist-dot')].map(c => c.getBoundingClientRect());
    const boxes = [...document.querySelectorAll('[data-overlay], [data-shows], #metaui-outlier-rcol')].filter(vis).map(el => el.getBoundingClientRect());
    return dots.filter(d => boxes.some(b => d.left < b.right && d.right > b.left && d.top < b.bottom && d.bottom > b.top)).length;
  });
}

(async () => {
  await waitServer();
  browser = await chromium.launch({
    headless: true,
    ...(process.env.METAUI_CHROMIUM ? { executablePath: process.env.METAUI_CHROMIUM } : {})
  });

  // 1. Wide desktop (1400x900) -> Option A right sticky panel.
  page = await browser.newPage({ viewport: { width: 1400, height: 900 } });
  page.on('pageerror', e => errors.push(e.message));
  await page.goto(url);
  await page.waitForFunction(() => window.Shiny?.shinyapp?.$socket?.readyState === 1);
  await page.locator('#go').click();
  await page.waitForFunction(() => {
    const ov = document.querySelector('#selection_overview')?.textContent.trim() || '';
    return ov.includes('100') && !document.querySelector('.shiny-busy');
  }, null, { timeout: 60000 });

  await page.getByRole('tab', { name: 'Outlier diagnostics', exact: true }).click();
  await page.waitForFunction(() => {
    const dots = document.querySelectorAll('#violin .metaui-dist-dots .metaui-dist-dot');
    return !document.querySelector('.metaui-pane-loading') && dots.length >= 10;
  }, null, { timeout: 60000 });
  await page.locator('#violin').scrollIntoViewIfNeeded();
  await page.waitForTimeout(250);

  const layoutA = await page.evaluate(() => document.getElementById('metaui-outlier-grid')?.dataset.layout);
  assert.equal(layoutA, 'a', '1400px desktop must use Option A layout');

  const pts = await getOutlierPoints(page);
  const cluster = pts.filter(p => p.xPlot < 380);
  const highPts = pts.filter(p => p.xPlot > 380);
  assert(cluster.length >= 8, `Expected at least 8 low-tail outlier dots, got ${cluster.length}`);
  assert(highPts.length >= 2, `Expected at least 2 high-tail outlier dots, got ${highPts.length}`);

  // Sweep EVERY dot in the dense cluster: preview updates in right panel, zero dots covered.
  const seenPreviews = new Set();
  for (const pt of cluster) {
    assert(/ClusterStudy \(2022\), sample 1 \u2014 effect \d+/.test(pt.title), `Ambiguous outlier title: ${pt.title}`);
    await page.mouse.move(pt.x, pt.y);
    await page.waitForFunction((idx) => {
      const p = document.getElementById('metaui-outlier-rpanel');
      return p && !p.hidden && p.dataset.kind === 'hover' && p.dataset.shows === String(idx);
    }, pt.idx, { timeout: 5000 });
    assert.equal(await countCoveredDots(page), 0, `Overlay covered a dot while hovering ${pt.idx}`);
    const txt = await page.locator('#metaui-outlier-rpanel').innerText();
    assert(/effect \d+/.test(txt), `Right panel preview missing unambiguous effect label: ${txt}`);
    assert(txt.includes('Click the dot'), `Right panel preview missing dot cue: ${txt}`);
    seenPreviews.add(txt);
  }
  assert.equal(seenPreviews.size, cluster.length, `Every dot in dense cluster must preview uniquely (${seenPreviews.size} vs ${cluster.length})`);

  // Click dotA -> pinned in right panel, green selection ring visible, double-click & re-click keep open.
  const dotA = cluster[0];
  const dotHigh = highPts[0];
  await page.mouse.click(dotA.x, dotA.y);
  await page.waitForFunction((idx) => {
    const p = document.getElementById('metaui-outlier-rpanel');
    const ring = document.querySelector('#violin .metaui-dist-sel-ring');
    return p && p.dataset.kind === 'pinned' && p.dataset.shows === String(idx) && ring && ring.getAttribute('visibility') !== 'hidden';
  }, dotA.idx, { timeout: 5000 });
  const rpanelHtml = await page.locator('#metaui-outlier-rpanel').innerHTML();
  assert(rpanelHtml.includes('https://doi.org/10.1000/cluster-2022'), 'Right panel missing DOI link');
  assert(rpanelHtml.includes('metaui-copy-ref'), 'Right panel missing copy button');
  await page.screenshot({ path: path.join(evidence, 'desktop-1400-outlier-A.png') });

  // Double-click & re-click keep it open; moving straight across high stack to right panel returns to pinned dotA.
  await page.mouse.dblclick(dotA.x, dotA.y);
  await page.waitForTimeout(150);
  assert.equal(await page.evaluate(() => document.getElementById('metaui-outlier-rpanel').dataset.kind), 'pinned');
  await page.mouse.move(dotHigh.x, dotHigh.y, { steps: 3 });
  await page.waitForFunction((idx) => document.getElementById('metaui-outlier-rpanel').dataset.shows === String(idx), dotHigh.idx, { timeout: 5000 });
  const copyBox = await page.locator('#metaui-outlier-rpanel .metaui-copy-ref').boundingBox();
  await page.mouse.move(copyBox.x + copyBox.width / 2, copyBox.y + copyBox.height / 2, { steps: 4 });
  await page.waitForFunction((idx) => {
    const p = document.getElementById('metaui-outlier-rpanel');
    return p.dataset.kind === 'pinned' && p.dataset.shows === String(idx);
  }, dotA.idx, { timeout: 5000 });

  // Click-away on empty plot area closes; click dotHigh switches; click sidebar closes.
  const emptyPlot = await page.evaluate(() => {
    const r = document.querySelector('#violin .metaui-dist-svg').getBoundingClientRect();
    return { x: r.left + r.width / 2, y: r.top + r.height * 0.7 };
  });
  await page.mouse.click(emptyPlot.x, emptyPlot.y);
  await page.waitForFunction(() => !document.getElementById('metaui-outlier-rpanel').dataset.kind, null, { timeout: 5000 });

  await page.mouse.click(dotHigh.x, dotHigh.y);
  await page.waitForFunction((idx) => document.getElementById('metaui-outlier-rpanel').dataset.shows === String(idx), dotHigh.idx, { timeout: 5000 });
  // Pressing Escape without moving the pointer returns the right panel to idle (never stays in hover preview).
  await page.keyboard.press('Escape');
  await page.waitForFunction(() => {
    const p = document.getElementById('metaui-outlier-rpanel');
    return p && !p.dataset.kind && !p.dataset.shows && p.classList.contains('metaui-ocard-idle');
  }, null, { timeout: 5000 });
  await page.mouse.click(dotHigh.x, dotHigh.y);
  await page.waitForFunction((idx) => document.getElementById('metaui-outlier-rpanel').dataset.shows === String(idx), dotHigh.idx, { timeout: 5000 });
  await page.mouse.click(50, 500);
  await page.waitForFunction(() => !document.getElementById('metaui-outlier-rpanel').dataset.kind, null, { timeout: 5000 });

  // Single-tab-stop keyboard stepping + Enter/Esc (zero .metaui-outlier-kbd buttons).
  assert.equal(await page.locator('.metaui-outlier-kbd-btn').count(), 0, 'per-dot keyboard overlay must be removed');
  await page.locator('#metaui-dist-plot').focus();
  await page.keyboard.press('Enter');
  await page.waitForFunction(() => document.getElementById('metaui-outlier-rpanel').dataset.shows === '0', null, { timeout: 5000 });
  await page.keyboard.press('ArrowRight');
  await page.waitForFunction(() => document.getElementById('metaui-outlier-rpanel').dataset.shows === '1', null, { timeout: 5000 });
  await page.keyboard.press('Escape');
  await page.waitForFunction(() => !document.getElementById('metaui-outlier-rpanel').dataset.kind, null, { timeout: 5000 });

  // Outlier list Details expands inline with 0 scroll jump.
  await page.locator('#outlier_list details summary').click();
  const scrollBefore = await page.evaluate(() => window.scrollY);
  await page.locator('#outlier_list .metaui-outlier-detail-btn').first().click();
  await page.waitForSelector('#outlier_list tr.metaui-outlier-inline-row', { timeout: 5000 });
  const scrollAfter = await page.evaluate(() => window.scrollY);
  assert(Math.abs(scrollAfter - scrollBefore) <= 2, `Outlier list inline Details jumped scroll by ${scrollAfter - scrollBefore}px`);
  await page.locator('#outlier_list [data-inline-close]').click();
  assert.equal(await page.locator('#outlier_list tr.metaui-outlier-inline-row').count(), 0);

  // 2. Narrow desktop (1280x800) -> Option F in-plot readout + card.
  await page.setViewportSize({ width: 1280, height: 800 });
  await page.waitForFunction(() => document.getElementById('metaui-outlier-grid')?.dataset.layout === 'f', null, { timeout: 5000 });
  await page.locator('#violin').scrollIntoViewIfNeeded();
  await page.waitForTimeout(150);
  const ptsF = await getOutlierPoints(page);
  await page.mouse.move(ptsF[0].x, ptsF[0].y);
  await page.waitForFunction(() => {
    const ro = document.querySelector('#violin .metaui-outlier-readout');
    return ro && !ro.hidden && ro.dataset.shows === '0';
  }, null, { timeout: 5000 });
  await page.mouse.click(ptsF[0].x, ptsF[0].y);
  await page.waitForFunction(() => {
    const sc = document.querySelector('#violin .metaui-outlier-stage-card');
    return sc && !sc.hidden && sc.dataset.shows === '0';
  }, null, { timeout: 5000 });
  assert.equal(await countCoveredDots(page), 0, 'Option F readout/card must not cover any dot');
  await page.screenshot({ path: path.join(evidence, 'desktop-1280-outlier-F.png') });
  // The readout sits above the plot, never repeats the open card, and the histogram is hidden
  // (not dimmed) behind the card, so no axis labels or bar slivers show around it.
  const fState = await page.evaluate(() => {
    const ro = document.querySelector('#violin .metaui-outlier-readout');
    const svg = document.querySelector('#violin .metaui-dist-svg');
    const sc = document.querySelector('#violin .metaui-outlier-stage-card');
    const histo = document.querySelector('#violin .metaui-dist-histo');
    const study = sc.querySelector('.metaui-det-study').textContent;
    return {
      readoutAbovePlot: ro.getBoundingClientRect().bottom <= svg.getBoundingClientRect().top + 0.5,
      readoutRepeatsCard: ro.textContent.includes(study) || ro.dataset.shows !== undefined,
      histoVisibility: getComputedStyle(histo).visibility,
      cardKeysHint: !!sc.querySelector('.metaui-oc-keys')
    };
  });
  assert.equal(fState.readoutAbovePlot, true, 'Option F readout must sit above the plot, not over it');
  assert.equal(fState.readoutRepeatsCard, false, 'Option F readout must not repeat the open card');
  assert.equal(fState.histoVisibility, 'hidden', 'Option F must hide the histogram behind the open card');
  assert.equal(fState.cardKeysHint, false, 'Option F card must not repeat the key hint shown above the plot');
  // Moving over another dot names it, with a switch cue, while the card keeps the selection.
  await page.mouse.move(ptsF[1].x, ptsF[1].y);
  await page.waitForFunction(() => {
    const ro = document.querySelector('#violin .metaui-outlier-readout');
    const sc = document.querySelector('#violin .metaui-outlier-stage-card');
    return ro.dataset.shows === '1' && ro.textContent.includes('switch') && sc.dataset.shows === '0';
  }, null, { timeout: 5000 });

  // 3. In-place filter update while on Outlier diagnostics keeps dots wired.
  await page.evaluate(() => {
    const cb = document.querySelector('#metaUI__filter_Domain input[value="Clinical"]');
    if (cb && cb.checked) cb.click();
  });
  await page.locator('#go').click();
  await page.waitForFunction(() => {
    return !document.querySelector('.shiny-busy') &&
      document.querySelectorAll('#violin .metaui-dist-dots .metaui-dist-dot').length === 9;
  }, null, { timeout: 60000 });
  await page.locator('#violin').scrollIntoViewIfNeeded();
  await page.waitForTimeout(250);
  const ptsAfter = await getOutlierPoints(page);
  assert.equal(ptsAfter.length, 9, `Expected 9 outliers after filtering out Clinical, got ${ptsAfter.length}`);
  await page.mouse.click(ptsAfter[0].x, ptsAfter[0].y);
  await page.waitForFunction(() => {
    const sc = document.querySelector('#violin .metaui-outlier-stage-card');
    return sc && !sc.hidden && sc.dataset.shows === '0';
  }, null, { timeout: 5000 });

  // 4. Touch-enabled mobile viewport (390x844): Option F tap opens directly under dots, 0 overflow, list Details not clipped.
  const mctx = await browser.newContext({ viewport: { width: 390, height: 844 }, hasTouch: true, isMobile: true });
  const mpage = await mctx.newPage();
  mpage.on('pageerror', e => errors.push(e.message));
  await mpage.goto(url);
  await mpage.waitForFunction(() => window.Shiny?.shinyapp?.$socket?.readyState === 1);
  await mpage.waitForFunction(() => !document.querySelector('.shiny-busy') && (document.querySelector('#selection_overview')?.textContent || '').includes('100'), null, { timeout: 30000 });
  await mpage.getByRole('tab', { name: 'Outlier diagnostics', exact: true }).click();
  await mpage.waitForFunction(() => {
    return !document.querySelector('.metaui-pane-loading') &&
      document.querySelectorAll('#violin .metaui-dist-dots .metaui-dist-dot').length >= 10;
  }, null, { timeout: 60000 });
  await mpage.locator('#violin').scrollIntoViewIfNeeded();
  await mpage.waitForTimeout(300);
  const mobilePts = await getOutlierPoints(mpage);
  await mpage.touchscreen.tap(mobilePts[0].x, mobilePts[0].y);
  await mpage.waitForFunction(() => {
    const sc = document.querySelector('#violin .metaui-outlier-stage-card');
    return sc && !sc.hidden && sc.dataset.shows === '0';
  }, null, { timeout: 5000 });
  await mpage.locator('#violin .metaui-outlier-stage-card [data-act="next"]').tap();
  await mpage.waitForFunction(() => {
    const sc = document.querySelector('#violin .metaui-outlier-stage-card');
    return sc && !sc.hidden && sc.dataset.shows === '1';
  }, null, { timeout: 5000 });
  await mpage.locator('#outlier_list details summary').click();
  await mpage.waitForTimeout(150);
  const mobileCheck = await mpage.evaluate(() => {
    const sc = document.querySelector('#violin .metaui-outlier-stage-card').getBoundingClientRect();
    const wrap = document.querySelector('#outlier_list .metaui-scroll').getBoundingClientRect();
    const btn = document.querySelector('#outlier_list .metaui-outlier-detail-btn').getBoundingClientRect();
    return {
      overflow: document.documentElement.scrollWidth - document.documentElement.clientWidth,
      cardOnScreen: sc.top >= 0 && sc.top < window.innerHeight - 60,
      listBtnClipped: btn.right > wrap.right + 1
    };
  });
  assert(mobileCheck.overflow <= 1, `Mobile horizontal overflow: ${mobileCheck.overflow}px`);
  assert.equal(mobileCheck.cardOnScreen, true, 'Mobile tapped card must appear on-screen below the dots');
  assert.equal(mobileCheck.listBtnClipped, false, 'Mobile outlier list Details button must not be clipped');
  await mpage.screenshot({ path: path.join(evidence, 'mobile-390-outlier.png') });
  await mctx.close();

  assert.deepEqual(errors, [], `JS page errors: ${errors.join('; ')}`);
  fs.writeFileSync(path.join(evidence, 'result.json'), JSON.stringify({
    ok: true,
    cluster_dots_swept: cluster.length,
    unique_previews: seenPreviews.size,
    mobile_overflow: mobileCheck.overflow,
    js_errors: errors
  }, null, 2));
  console.log(`Outlier A/F browser checks passed (${cluster.length} cluster dots swept, 0 covered, mobile overflow ${mobileCheck.overflow}px).`);
})().catch(async error => {
  console.error(error);
  if (page) {
    await page.screenshot({ path: path.join(evidence, 'failure.png') }).catch(() => {});
  }
  process.exitCode = 1;
}).finally(async () => {
  if (browser) await browser.close();
  server.kill('SIGTERM');
  log.end();
});
