// Run against the static export of browser-fixture.R on a local HTTP server.
const { chromium } = require(process.env.METAUI_PLAYWRIGHT || 'playwright');
const assert = require('node:assert/strict');

async function checkStaticApp(url) {
  const { origin, hostname } = new URL(url);
  assert.equal(hostname, '127.0.0.1', 'Use a local fixture served on 127.0.0.1');
  const browser = await chromium.launch({
    headless: true,
    executablePath: process.env.METAUI_CHROMIUM,
    args: ['--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE 127.0.0.1']
  });
  try {
    const page = await browser.newPage({viewport: {width: 1360, height: 900}});
    const external = new Set();
    const context = page.context();
    context.on('request', request => {
      const address = new URL(request.url());
      if (/^https?:$/.test(address.protocol) && address.origin !== origin) external.add(request.url());
    });
    await context.route(/^https?:/, route =>
      new URL(route.request().url()).origin === origin ? route.continue() : route.abort());
    await page.goto(url);
    // Only exercise the interactive frame. The precomputed preview cannot filter.
    const live = page.frameLocator('#root iframe').first();
    await live.locator('#effectestimate table').first().waitFor({timeout: 120000});
    await page.locator('#metaui-preview').waitFor({state: 'hidden'});
    await live.locator('#selection_overview').filter({hasText: /^16 of 16/}).waitFor();
    await live.locator('#metaUI__filter_Group').evaluate(el =>
      el.ownerDocument.defaultView.$(el).selectpicker('val', ['G1', 'G2']).trigger('change'));
    await live.locator('#apply_state_box').waitFor({state: 'visible'});
    await live.locator('#go').click();
    await live.locator('#selection_overview').filter({hasText: /^4 of 16/}).waitFor();
    await live.locator('#resetFilters').click();
    await live.locator('#selection_overview').filter({hasText: /^16 of 16/}).waitFor();
    await live.getByText('Data & code', {exact: true}).click();
    const expectBundle = process.env.METAUI_NO_ZIP !== '1';
    assert.equal(await live.locator('#downloadBundle').count(), expectBundle ? 1 : 0,
      'Unexpected ZIP button availability. Set METAUI_NO_ZIP=1 only for builds without zip.');
    const buttons = ['#downloadData'];
    if (expectBundle) buttons.push('#downloadBundle');
    for (const button of buttons) {
      const [download] = await Promise.all([
        page.waitForEvent('download'),
        live.locator(button).click()
      ]);
      assert.equal(await download.failure(), null);
      assert.match(download.suggestedFilename(), button === '#downloadData' ? /[.]xlsx$/ : /[.]zip$/);
    }
    assert.deepEqual([...external], [], 'The default static app requested external resources');
  } finally {
    await browser.close();
  }
}

checkStaticApp(process.argv[2]).then(() => console.log('Static app checks passed with all requests local.'));
