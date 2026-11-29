// ULTRASAT SNR Calculator - dark / light theme.
// Loaded in <head> to avoid a flash of the wrong theme.
(function () {
  var KEY = "snr-theme";
  var root = document.documentElement;

  // Storage can be blocked inside a third-party iframe
  try {
    var stored = localStorage.getItem(KEY);
    if (stored === "dark" || stored === "light") root.setAttribute("data-theme", stored);
  } catch (e) {}

  document.addEventListener("click", function (event) {
    if (!event.target.closest("#themeToggle")) return;
    var next = root.getAttribute("data-theme") === "light" ? "dark" : "light";
    root.setAttribute("data-theme", next);
    try { localStorage.setItem(KEY, next); } catch (e) {}
  });
})();
