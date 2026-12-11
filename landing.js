(function () {
  "use strict";
  const config = window.METACLEANER_LANDING || {};
  const raw = typeof config.shinyAppUrl === "string" ? config.shinyAppUrl.trim() : "";
  const status = document.getElementById("app-status");
  const link = document.getElementById("app-link");
  try {
    const url = new URL(raw);
    const invalid = url.protocol !== "https:" || url.username || url.password ||
      /(^|\.)example\.(org|com|net)$|localhost|^127\./i.test(url.hostname) ||
      /UNCONFIGURED|CHANGEME/i.test(url.href);
    if (invalid) throw new Error("Not a public HTTPS address");
    link.href = url.href;
    link.hidden = false;
    status.classList.remove("unconfigured");
    status.textContent = "Browse plant names and download the reference databases.";
  } catch (_) {
    link.removeAttribute("href");
    link.hidden = true;
    status.classList.add("unconfigured");
    status.textContent = "The online database browser is currently unavailable.";
  }
}());
