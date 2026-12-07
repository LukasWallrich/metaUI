// Dense-cluster pointer sweep + docked details panel verification for Outlier diagnostics.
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

async function getOutlierPoints() {
  return page.evaluate(() => {
    const gd = document.getElementById('violin');
    const trace = gd && gd.data && gd.data[1];
    const fl = gd && gd._fullLayout;
    if (!trace || !fl || !fl.xaxis || !fl.yaxis) return [];
    const rect = gd.getBoundingClientRect();
    return trace.x.map((xv, i) => ({
      idx: i,
      xVal: xv,
      yVal: trace.y[i],
      x: rect.left + fl.margin.l + fl.xaxis.l2p(xv),
      y: rect.top + fl.margin.t + fl.yaxis.l2p(trace.y[i]),
      title: trace.customdata[i] && trace.customdata[i].title
    }));
  });
}

(async () => {
  await waitServer();
  browser = await chromium.launch({
    headless: true,
    ...(process.env.METAUI_CHROMIUM ? { executablePath: process.env.METAUI_CHROMIUM } : {})
  });
  page = await browser.newPage({ viewport: { width: 1280, height: 900 } });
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
    const gd = document.getElementById('violin');
    return !document.querySelector('.metaui-pane-loading') &&
      gd && gd.data && gd.data[1] && gd.data[1].x && gd.data[1].x.length >= 10 && gd._fullLayout;
  }, null, { timeout: 60000 });
  await page.locator('#violin').scrollIntoViewIfNeeded();
  await page.waitForTimeout(200);

  const pts = await getOutlierPoints();
  const cluster = pts.filter(p => p.xVal < -0.5);
  assert(cluster.length >= 8, `Expected at least 8 dense low-tail outlier dots, got ${cluster.length}`);
  const highPts = pts.filter(p => p.xVal > 0.5);
  assert(highPts.length >= 2, `Expected at least 2 high-tail outlier dots, got ${highPts.length}`);

  // 1. Sweep the pointer across EVERY dot in the dense stacked cluster.
  const seenTooltips = new Set();
  for (const pt of cluster) {
    assert(/ClusterStudy \(2022\), sample 1 \u2014 effect \d+/.test(pt.title), `Ambiguous outlier title: ${pt.title}`);
    await page.mouse.move(pt.x, pt.y);
    await page.waitForFunction((idx) => {
      const tip = document.getElementById('metaui-outlier-tooltip');
      return tip && !tip.hidden && tip.getAttribute('data-outlier-idx') === String(idx);
    }, pt.idx, { timeout: 5000 });

    const check = await page.evaluate(({ x, y }) => {
      const tip = document.getElementById('metaui-outlier-tooltip');
      const panel = document.getElementById('metaui-outlier-details');
      const hit = document.elementFromPoint(x, y);
      return {
        pointerEvents: getComputedStyle(tip).pointerEvents,
        hitInTooltip: !!(hit && tip.contains(hit)),
        hitInPanel: !!(hit && panel && panel.contains(hit)),
        panelHidden: !panel || panel.hidden,
        tipText: tip.innerText.trim(),
        tipHtml: tip.innerHTML
      };
    }, { x: pt.x, y: pt.y });

    assert.equal(check.pointerEvents, 'none', 'Compact tooltip must have pointer-events: none');
    assert.equal(check.hitInTooltip, false, `Tooltip blocked dot ${pt.idx} at (${pt.x}, ${pt.y})`);
    assert.equal(check.hitInPanel, false, `Details panel blocked dot ${pt.idx}`);
    assert.equal(check.panelHidden, true, 'Hover alone must not open the full details panel');
    assert(/effect \d+/.test(check.tipText), `Tooltip missing unambiguous effect label: ${check.tipText}`);
    assert(/r = /.test(check.tipText), `Tooltip missing effect size r: ${check.tipText}`);
    assert(/N = /.test(check.tipText), `Tooltip missing N: ${check.tipText}`);
    assert(!/Moderators/.test(check.tipText), 'Compact hover tooltip should not dump full moderators');
    seenTooltips.add(check.tipText);
  }
  assert.equal(seenTooltips.size, cluster.length, `Every dot in dense cluster must show its own unique tooltip (${seenTooltips.size} vs ${cluster.length})`);

  // 2. Click dot A -> docked panel opens below #violin without overlapping it.
  const dotA = cluster[0];
  const dotB = cluster[cluster.length - 1];
  const dotHigh = highPts[0];
  await page.mouse.click(dotA.x, dotA.y);
  await page.waitForFunction((idx) => {
    const p = document.getElementById('metaui-outlier-details');
    return p && !p.hidden && p.getAttribute('data-outlier-idx') === String(idx);
  }, dotA.idx, { timeout: 5000 });

  const panelA = await page.evaluate(() => {
    const v = document.getElementById('violin').getBoundingClientRect();
    const p = document.getElementById('metaui-outlier-details');
    const r = p.getBoundingClientRect();
    return {
      violinBottom: v.bottom,
      panelTop: r.top,
      title: p.querySelector('.metaui-outlier-panel-title').textContent.trim(),
      bodyHtml: p.querySelector('.metaui-outlier-panel-body').innerHTML,
      bodyText: p.querySelector('.metaui-outlier-panel-body').innerText
    };
  });
  assert(panelA.panelTop >= panelA.violinBottom - 1, `Docked panel overlapped #violin (${panelA.panelTop} < ${panelA.violinBottom})`);
  assert.equal(panelA.title, dotA.title);
  assert(panelA.bodyHtml.includes('https://doi.org/10.1000/cluster-2022'), 'Details panel missing DOI link');
  assert(panelA.bodyHtml.includes('metaui-copy-ref'), 'Details panel missing copy button');
  assert(/<dt>Effect<\/dt><dd>effect \d+<\/dd>/.test(panelA.bodyHtml), 'Details panel Effect row must label numbered effect unambiguously');
  assert(/moderators/i.test(panelA.bodyText), 'Details panel missing Moderators section');

  // 3. While panel A is open, hovering dot B still shows compact tooltip for B, and one click switches panel to B.
  await page.mouse.move(dotB.x, dotB.y);
  await page.waitForFunction((idx) => {
    const tip = document.getElementById('metaui-outlier-tooltip');
    return tip && !tip.hidden && tip.getAttribute('data-outlier-idx') === String(idx);
  }, dotB.idx, { timeout: 5000 });
  await page.screenshot({ path: path.join(evidence, 'desktop-1280-outlier.png') });

  await page.mouse.click(dotB.x, dotB.y);
  await page.waitForFunction((idx) => {
    const p = document.getElementById('metaui-outlier-details');
    return p && !p.hidden && p.getAttribute('data-outlier-idx') === String(idx);
  }, dotB.idx, { timeout: 5000 });

  // Switch across to high-tail dot in one click.
  await page.mouse.click(dotHigh.x, dotHigh.y);
  await page.waitForFunction((idx) => {
    const p = document.getElementById('metaui-outlier-details');
    return p && !p.hidden && p.getAttribute('data-outlier-idx') === String(idx);
  }, dotHigh.idx, { timeout: 5000 });
  assert((await page.locator('#metaui-outlier-details .metaui-outlier-panel-title').innerText()).includes('PeakStudy (2023)'));

  // Escape closes docked details panel.
  await page.keyboard.press('Escape');
  await page.waitForFunction(() => document.getElementById('metaui-outlier-details')?.hidden === true, null, { timeout: 5000 });

  // 4. Keyboard strip + expandable table Details button.
  await page.locator('.metaui-outlier-kbd-btn').first().focus();
  await page.keyboard.press('ArrowRight');
  await page.keyboard.press('Enter');
  await page.waitForFunction(() => {
    const p = document.getElementById('metaui-outlier-details');
    return p && !p.hidden && p.getAttribute('data-outlier-idx') === '1';
  }, null, { timeout: 5000 });
  await page.locator('#metaui-outlier-details .metaui-outlier-panel-close').click();
  await page.waitForFunction(() => document.getElementById('metaui-outlier-details')?.hidden === true, null, { timeout: 5000 });

  await page.locator('#outlier_list details summary').click();
  const tableText = await page.locator('#outlier_list table.metaui-outliers tbody').innerText();
  assert(/ClusterStudy \(2022\), sample 1 \u2014 effect \d+/.test(tableText), 'Outlier table missing unambiguous effect label');
  await page.locator('#outlier_list .metaui-outlier-detail-btn').first().click();
  await page.waitForFunction(() => {
    const p = document.getElementById('metaui-outlier-details');
    return p && !p.hidden && p.getAttribute('data-outlier-idx') === '0';
  }, null, { timeout: 5000 });
  await page.keyboard.press('Escape');
  await page.waitForFunction(() => document.getElementById('metaui-outlier-details')?.hidden === true, null, { timeout: 5000 });

  // 5. In-place filter update while on Outlier diagnostics keeps hover + click wired.
  await page.evaluate(() => {
    const cb = document.querySelector('#metaUI__filter_Domain input[value="Clinical"]');
    if (cb && cb.checked) cb.click();
  });
  await page.locator('#go').click();
  await page.waitForFunction(() => {
    const gd = document.getElementById('violin');
    return !document.querySelector('.shiny-busy') && gd && gd.data && gd.data[1] && gd.data[1].x.length === 9;
  }, null, { timeout: 60000 });
  await page.waitForTimeout(250);
  const ptsAfter = await getOutlierPoints();
  assert(ptsAfter.length === 9, `Expected 9 outliers after filtering out Clinical, got ${ptsAfter.length}`);
  await page.mouse.move(ptsAfter[0].x, ptsAfter[0].y);
  await page.waitForFunction(() => {
    const tip = document.getElementById('metaui-outlier-tooltip');
    return tip && !tip.hidden && tip.getAttribute('data-outlier-idx') === '0';
  }, null, { timeout: 5000 });
  await page.mouse.click(ptsAfter[0].x, ptsAfter[0].y);
  await page.waitForFunction(() => {
    const p = document.getElementById('metaui-outlier-details');
    return p && !p.hidden && p.getAttribute('data-outlier-idx') === '0';
  }, null, { timeout: 5000 });

  // 6. Touch-enabled mobile viewport (390x844): tap dots to open & switch panel below plot without overflow.
  const mctx = await browser.newContext({ viewport: { width: 390, height: 844 }, hasTouch: true, isMobile: true });
  const mpage = await mctx.newPage();
  mpage.on('pageerror', e => errors.push(e.message));
  await mpage.goto(url);
  await mpage.waitForFunction(() => window.Shiny?.shinyapp?.$socket?.readyState === 1);
  await mpage.waitForFunction(() => !document.querySelector('.shiny-busy') && (document.querySelector('#selection_overview')?.textContent || '').includes('100'), null, { timeout: 30000 });
  await mpage.getByRole('tab', { name: 'Outlier diagnostics', exact: true }).click();
  await mpage.waitForFunction(() => {
    const gd = document.getElementById('violin');
    return !document.querySelector('.metaui-pane-loading') &&
      gd && gd.data && gd.data[1] && gd.data[1].x && gd.data[1].x.length >= 10 && gd._fullLayout;
  }, null, { timeout: 60000 });
  await mpage.locator('#violin').scrollIntoViewIfNeeded();
  await mpage.waitForTimeout(350);
  const mobilePts = await mpage.evaluate(() => {
    const gd = document.getElementById('violin');
    const trace = gd.data[1]; const fl = gd._fullLayout; const rect = gd.getBoundingClientRect();
    return trace.x.map((xv, i) => ({
      idx: i, x: rect.left + fl.margin.l + fl.xaxis.l2p(xv), y: rect.top + fl.margin.t + fl.yaxis.l2p(trace.y[i])
    }));
  });
  await mpage.touchscreen.tap(mobilePts[0].x, mobilePts[0].y);
  await mpage.waitForFunction(() => {
    const p = document.getElementById('metaui-outlier-details');
    return p && !p.hidden && p.getAttribute('data-outlier-idx') === '0';
  }, null, { timeout: 5000 });
  await mpage.touchscreen.tap(mobilePts[1].x, mobilePts[1].y);
  await mpage.waitForFunction(() => {
    const p = document.getElementById('metaui-outlier-details');
    return p && !p.hidden && p.getAttribute('data-outlier-idx') === '1';
  }, null, { timeout: 5000 });
  await mpage.locator('#metaui-outlier-details').scrollIntoViewIfNeeded();
  const mobileCheck = await mpage.evaluate(() => {
    const v = document.getElementById('violin').getBoundingClientRect();
    const p = document.getElementById('metaui-outlier-details').getBoundingClientRect();
    return {
      overflow: document.documentElement.scrollWidth - document.documentElement.clientWidth,
      panelTop: p.top,
      violinBottom: v.bottom
    };
  });
  assert(mobileCheck.overflow <= 1, `Mobile horizontal overflow: ${mobileCheck.overflow}px`);
  assert(mobileCheck.panelTop >= mobileCheck.violinBottom - 1, 'Mobile panel overlapped #violin');
  await mpage.screenshot({ path: path.join(evidence, 'mobile-390-outlier.png') });
  await mctx.close();

  assert.deepEqual(errors, [], `JS page errors: ${errors.join('; ')}`);
  fs.writeFileSync(path.join(evidence, 'result.json'), JSON.stringify({
    ok: true,
    cluster_dots_swept: cluster.length,
    unique_tooltips: seenTooltips.size,
    mobile_overflow: mobileCheck.overflow,
    js_errors: errors
  }, null, 2));
  console.log(`Outlier dense-cluster browser checks passed (${cluster.length} stacked cluster dots swept, ${seenTooltips.size} unique tooltips).`);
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
