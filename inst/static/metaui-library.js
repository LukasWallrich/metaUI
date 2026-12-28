// Viewer only. Fetch alongside webR. Old browsers and failed downloads
// fall back to shinylive's original archives and mounting code.
async function metaUIFetchLibrary(baseUrl) {
  try {
    return await metaUIUnzip(await (window.metauiLibrary || fetch(baseUrl + "metaui-library.gz")));
  } catch (error) {
    console.warn("Loading individual package archives instead", error);
    return null;
  }
}

async function metaUIUnzip(response) {
  if (!response.ok) throw new Error(response.statusText);
  return await new Response(response.body.pipeThrough(new DecompressionStream("gzip"))).blob();
}

// Runs in the webR worker via webr::eval_js. Ordinary Emscripten memory
// files can read direct views into the image. This avoids a synchronous
// Blob read for each small read of R's lazy-load databases.
function metaUIInstallLibrary(url) {
  const FS = Module.FS;
  const bytes = new Uint8Array(Module.downloadFileContent(url).response);
  const end = bytes.length - 4;
  const index = end - new DataView(bytes.buffer, bytes.byteOffset).getUint32(end);
  const archives = JSON.parse(new TextDecoder().decode(bytes.subarray(index, end)));
  let offset = 0;
  // Files of the second image, for metaUIInstallLater().
  const later = globalThis.metauiLater = [];
  for (const [i, archive] of archives.entries()) {
    const root = archive.name ? "/shinylive/webr/packages/" + archive.name : "/shinylive/library";
    const mount = "/tmp/metaui-archive-" + i;
    let mounted = false;
    for (const [path, size, part] of archive.files) {
      FS.mkdirTree(root + path.slice(0, path.lastIndexOf("/")));
      const node = FS.create(root + path, 0o555);
      node.usedBytes = size;
      if (part === 1) {
        node.contents = bytes.subarray(offset, offset + size);
        offset += size;
      } else {
        if (part === 2) later.push([node, size]);
        // Keep help, vignettes and other less common files addressable
        // under their usual names, even for author-edited applications.
        // The same goes for files of the second image until it is there.
        Object.defineProperty(node, "contents", { configurable: true, get() {
          if (!mounted) {
            FS.mkdirTree(mount);
            Module.mountImageUrl(Module.locateFile(archive.source), mount);
            mounted = true;
          }
          const value = FS.readFile(mount + path);
          Object.defineProperty(node, "contents", { value });
          return value;
        }});
      }
    }
  }
  if (offset !== index) throw new Error("Invalid package image");
  return null;
}

// Also runs in the worker.
function metaUIInstallLater(url) {
  const bytes = new Uint8Array(Module.downloadFileContent(url).response);
  if (globalThis.metauiLater.reduce((sum, file) => sum + file[1], 0) !== bytes.length) throw new Error("Invalid package image");
  let offset = 0;
  for (const [node, size] of globalThis.metauiLater) {
    Object.defineProperty(node, "contents", { configurable: true, writable: true, value: bytes.subarray(offset, offset + size) });
    offset += size;
  }
  globalThis.metauiLater = [];
  return null;
}

async function metaUIMount(webR, blob, baseUrl) {
  await metaUIInstall(webR, metaUIInstallLibrary, blob);
  await webR.evalRVoid("options(metaui.library.ready = TRUE)");
  // In the background: what the first page does not need.
  fetch(baseUrl + "metaui-library-later.gz").then(response => response.status === 404 ? null : metaUIUnzip(response))
    .then(later => later && metaUIInstall(webR, metaUIInstallLater, later))
    .catch(error => console.warn("Loading further packages when they are needed", error));
}

async function metaUIInstall(webR, install, blob) {
  // FS.writeFile enumerates each byte via Object.values in this webR.
  // Pass a local URL to the worker so it can read the entire image once.
  const url = URL.createObjectURL(blob);
  try {
    const code = "(" + install.toString() + ")(" + JSON.stringify(url) + ")";
    await webR.evalRVoid("webr::eval_js(" + JSON.stringify(code) + ")");
  } finally {
    URL.revokeObjectURL(url);
  }
}
