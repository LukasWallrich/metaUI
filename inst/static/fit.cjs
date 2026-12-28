// Use the engine and libraries that will actually serve the app. The
// exported site has no Node dependency. Only the builder runs this file.
const fs = require("node:fs");
const path = require("node:path");
const [, , runtime, appJson, setup, output] = process.argv;
const { WebR } = require(path.resolve(runtime, "webr.cjs"));

async function fit() {
  const webR = new WebR({ baseUrl: runtime + "/", interactive: false });
  await webR.init();
  try {
    await webR.evalRVoid(fs.readFileSync(setup, "utf8"));
    // Match shinylive's .save_files, including the extra newline from
    // writeLines(). The server validates the actual file digests.
    for (const file of JSON.parse(fs.readFileSync(appJson, "utf8"))) {
      if (file.name.includes("/")) continue;
      const bytes = file.type === "text" ? Buffer.from(file.content + "\n") :
        Buffer.from(file.content, "base64");
      await webR.FS.writeFile("/home/web_user/" + file.name, bytes);
    }
    if (await webR.evalRBoolean("static_fit_summary()")) {
      fs.writeFileSync(output, await webR.FS.readFile("/home/web_user/metaui-web-fit.rds"));
    }
  } finally {
    webR.close();
  }
}

fit().catch(error => { console.error(error.message); process.exit(1); });
