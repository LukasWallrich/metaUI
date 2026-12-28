// First in the page of a static app (export_static()). shinylive downloads its files one after the other, each when R
// asks for it. This fetches the large ones side by side from the start, so that they are at hand by then.
(function () {
  var sw = navigator.serviceWorker, run, started = false;
  function start() {
    if (!started) {
      started = true;
      // metaUIFetchLibrary() picks this up.
      METAUI_LIBRARY.forEach(function (file) { window.metauiLibrary = fetch(file); window.metauiLibrary.catch(function () {}); });
      METAUI_FILES.forEach(function (file) {
        fetch(file).then(function (response) { return response.arrayBuffer(); }).catch(function () {});
      });
    }
    if (run) { var app = run; run = null; app(); }
  }
  window.metauiStart = function (app) {
    run = app;
    if (started) start();
  };
  if (!sw || sw.controller) return start();
  // At a first visit, shinylive reloads the page once its service worker is ready, unless that already controls the
  // page. Downloads begun before a reload would be lost, so this makes the same check first.
  sw.ready.then(function () { if (sw.controller) start(); });
  // Neither happens if, for example, service workers are blocked: shinylive then starts and explains the problem.
  setTimeout(start, 8000);
})();
