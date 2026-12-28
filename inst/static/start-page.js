// First in the page of a static app (export_static()). shinylive downloads its files one after the other, each when R
// asks for it. This fetches the large ones side by side from the start, so that they are at hand by then.
(function () {
  var sw = navigator.serviceWorker;
  // At a first visit, shinylive reloads the page as soon as its service worker is ready. Nothing starts before that.
  var ready = !sw || !!sw.controller;
  window.metauiStart = function (run) {
    if (ready) return run();
    // Without a reload (for example if service workers are blocked), shinylive starts and explains the problem.
    setTimeout(run, 8000);
  };
  if (!ready) return;
  // metaUIFetchLibrary() picks this up.
  METAUI_LIBRARY.forEach(function (file) { window.metauiLibrary = fetch(file); window.metauiLibrary.catch(function () {}); });
  METAUI_FILES.forEach(function (file) {
    fetch(file).then(function (response) { return response.arrayBuffer(); }).catch(function () {});
  });
})();
