// Viewer only. Fetch alongside webR. Old browsers and failed downloads
// fall back to shinylive's original archives and mounting code.
async function metaUIFetchLibrary(baseUrl) {
  try {
    const response = await (window.metauiLibrary || fetch(baseUrl + "metaui-library.gz"));
    if (!response.ok) throw new Error(response.statusText);
    const stream = response.body.pipeThrough(new DecompressionStream("gzip"));
    return await new Response(stream).blob();
  } catch (error) {
    console.warn("Loading individual package archives instead", error);
    return null;
  }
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
  for (const [i, archive] of archives.entries()) {
    const root = archive.name ? "/shinylive/webr/packages/" + archive.name : "/shinylive/library";
    const mount = "/tmp/metaui-archive-" + i;
    let mounted = false;
    for (const [path, size, eager] of archive.files) {
      FS.mkdirTree(root + path.slice(0, path.lastIndexOf("/")));
      const node = FS.create(root + path, 0o555);
      node.usedBytes = size;
      if (eager) {
        node.contents = bytes.subarray(offset, offset + size);
        offset += size;
      } else {
        // Keep help, vignettes and other less common files addressable
        // under their usual names, even for author-edited applications.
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

async function metaUIMount(webR, blob) {
  // FS.writeFile enumerates each byte via Object.values in this webR.
  // Pass a local URL to the worker so it can read the entire image once.
  const url = URL.createObjectURL(blob);
  try {
    const code = "(" + metaUIInstallLibrary.toString() + ")(" + JSON.stringify(url) + ")";
    await webR.evalRVoid("webr::eval_js(" + JSON.stringify(code) + "); options(metaui.library.ready = TRUE)");
  } finally {
    URL.revokeObjectURL(url);
  }
}
