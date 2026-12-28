/* ============================================================================
   Basketball Stats - shared navbar + footer
   Depends on data.js (window.BBALL). Injects the floating white header at the
   top of <body> and the credit footer at the bottom, and marks the active tab.
   ========================================================================== */
(function () {
  const BBALL = window.BBALL;
  if (!BBALL) { console.error("data.js must load before nav.js"); return; }

  const base = BBALL.base;
  const active = BBALL.currentSlug; // "" never happens; defaults to "about"
  const LOGO = "https://i.ibb.co/5XhxQYSq/Chat-GPT-Image-Oct-19-2025-12-38-25-PM.png";

  function hrefFor(pg) {
    return pg.home ? base : base + pg.slug + "/";
  }

  function buildHeader() {
    const header = document.createElement("header");
    header.className = "site-header";

    const wrap = document.createElement("div");
    wrap.className = "wrap";

    const brand = document.createElement("a");
    brand.className = "brand";
    brand.href = base; // brand -> landing (About)
    brand.innerHTML =
      '<img src="' + LOGO + '" alt="Basketball Stats logo">' +
      "<strong>Basketball Stats</strong>";

    const nav = document.createElement("nav");
    nav.className = "nav-links";
    for (const pg of BBALL.PAGES) {
      const a = document.createElement("a");
      a.className = "nav-link" + (pg.slug === active ? " active" : "");
      a.href = hrefFor(pg);
      a.textContent = pg.label;
      nav.appendChild(a);
    }

    wrap.appendChild(brand);
    wrap.appendChild(nav);
    header.appendChild(wrap);
    return header;
  }

  function buildFooter() {
    const footer = document.createElement("footer");
    footer.className = "app-credit";
    footer.innerHTML =
      '<div>Application developed by ' +
      '<a href="https://filippospol.github.io/R-bball-projects/" target="_blank" rel="noopener">' +
      "Filippos Polyzos</a></div>" +
      '<div class="app-updated" id="data-updated"></div>';
    return footer;
  }

  function mount() {
    document.body.prepend(buildHeader());
    document.body.appendChild(buildFooter());
    // Fill the footer "Data updated" stamp from the tiny index.json manifest
    // (cheap on every page, including About). Ignore errors silently.
    if (BBALL.loadIndex) BBALL.loadIndex().catch(function () {});
  }

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", mount);
  } else {
    mount();
  }
})();
