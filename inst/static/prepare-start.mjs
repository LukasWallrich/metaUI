// Runs an exported app's own webR in Node.js to compute its default analysis and page (see static_prepare_start()).
// Usage: node prepare-start.mjs WEBR_DIR WORK_DIR [opening|page]. WORK_DIR has app.json and prepare.R, and receives
// opening_results.rds, page.rds, the page's files in metaui-page/, and start_packages.txt.
import { pathToFileURL } from 'url';
import path from 'path';
import fs from 'fs';

const [, , webrDir, work, what] = process.argv;
const image = file => JSON.stringify(path.join(webrDir, file).replace(/\\/g, '/'));
const { WebR } = await import(pathToFileURL(path.join(webrDir, 'webr.mjs')));
const webR = new WebR({ baseUrl: webrDir.replace(/\\/g, '/') + '/', interactive: false });
await webR.init();
let failed = false;
try {
  // The libraries, their folders and their order as in the browser: the saved page refers to these folders.
  await webR.evalRVoid(`webr::mount("/shinylive/library", ${image('library.data.gz')})`);
  for (const { name, path: archive } of JSON.parse(fs.readFileSync(path.join(work, 'packages.json'), 'utf8')))
    await webR.evalRVoid(`webr::mount(${JSON.stringify('/shinylive/webr/packages/' + name)}, ${image(archive)})`);
  await webR.evalRVoid('.libPaths(c(.libPaths(), "/shinylive/webr/packages", "/shinylive/library"))');
  for (const file of JSON.parse(fs.readFileSync(path.join(work, 'app.json'), 'utf8'))) {
    const target = '/app/' + file.name;
    await webR.evalRVoid(`dir.create(dirname(${JSON.stringify(target)}), recursive = TRUE, showWarnings = FALSE)`);
    // shinylive writes text files with writeLines(), which ends them with a line break.
    await webR.FS.writeFile(target, file.type === 'binary' ? Buffer.from(file.content, 'base64') : Buffer.from(file.content + '\n'));
  }
  await webR.FS.writeFile('/prepare.R', fs.readFileSync(path.join(work, 'prepare.R')));
  // Without small_stack, which fits the models in the background, after this has finished.
  await webR.evalRVoid('options(expressions = 1000, metaUI.small_stack = FALSE); source("/prepare.R")');
  const save = async (from, to) => {
    fs.mkdirSync(path.dirname(to), { recursive: true });
    fs.writeFileSync(to, await webR.FS.readFile(from));
  };
  await webR.evalRVoid('writeLines(static_start_packages("/app"), "/start_packages.txt")');
  await save('/start_packages.txt', path.join(work, 'start_packages.txt'));
  if (what === 'opening') {
    await webR.evalRVoid('withCallingHandlers(opening_precompute("/app"), message = function(m) cat(conditionMessage(m)))', { captureStreams: false });
    await save('/app/opening_results.rds', path.join(work, 'opening_results.rds'));
  }
  const assets = await webR.evalR('static_save_page("/app", "/metaui-page"); list.files("/metaui-page", recursive = TRUE)');
  for (const file of await assets.toArray()) await save('/metaui-page/' + file, path.join(work, 'metaui-page', file));
  await save('/app/page.rds', path.join(work, 'page.rds'));
} catch (error) {
  failed = true;
  console.error(String(error && error.message || error));
}
await webR.close();
process.exit(failed ? 1 : 0);
