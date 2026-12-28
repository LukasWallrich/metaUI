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
  // At a first visit, the service worker either takes over this page or shinylive reloads the page once it is ready.
  // Starting before that would download everything twice.
  sw.addEventListener("controllerchange", start);
  // Neither happens if, for example, service workers are blocked: shinylive then starts and explains the problem.
  setTimeout(start, 8000);
})();
