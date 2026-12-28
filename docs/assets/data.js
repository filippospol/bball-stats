/* ============================================================================
   Basketball Stats - shared data layer + helpers
   Loaded before nav.js and before each page's own script.
   Everything hangs off window.BBALL.
   ========================================================================== */
(function () {
  const BBALL = (window.BBALL = window.BBALL || {});

  /* --------------------------------------------------------------------------
     Base path. The site is a GitHub Pages PROJECT site served under
     /bball-stats/, with pages at /bball-stats/players/ etc. We derive the base
     from the current URL so links and the data fetch work at any mount point
     (project site, custom domain root, or a local file server).
     -------------------------------------------------------------------------- */
  BBALL.PAGES = [
    { slug: "players",       label: "Players" },
    { slug: "teams",         label: "Teams" },
    { slug: "stats-leaders", label: "Stats Leaders" },
    { slug: "tools",         label: "Tools" },
    { slug: "about",         label: "About", home: true } // home: lives at the site root
  ];

  function computeBase() {
    let p = location.pathname.replace(/index\.html?$/i, "");
    if (!p.endsWith("/")) p += "/";
    for (const pg of BBALL.PAGES) {
      const s = pg.slug + "/";
      if (p.endsWith(s)) { p = p.slice(0, -s.length); break; }
    }
    return p; // always ends with "/"
  }
  BBALL.base = computeBase();

  // Which page are we on? "" / "about" => the About landing.
  BBALL.currentSlug = (function () {
    const p = location.pathname.replace(/index\.html?$/i, "").replace(/\/$/, "");
    for (const pg of BBALL.PAGES) {
      if (pg.slug !== "about" && new RegExp("/" + pg.slug + "$").test(p)) return pg.slug;
    }
    return "about";
  })();

  /* --------------------------------------------------------------------------
     League configuration (ported from the Shiny app).
       code  - key used in playersTab / teams (e.g. "EL")
       label - short name shown in pickers (e.g. "Euroleague", "Europe Cup")
       name  - full name stored in playersAll.LEAGUE / teamGamesFA.LEAGUE
       icon  - flag or logo URL
     Order matches the app's league_choices.
     -------------------------------------------------------------------------- */
  const FLAG = (cc) =>
    "https://raw.githubusercontent.com/HatScripts/circle-flags/dd5910007aee57e20f1b4350d9ec7cef1bb6dfc9/flags/" + cc + ".svg";

  BBALL.LEAGUES = [
    { code: "EL",   label: "Euroleague", name: "Euroleague",
      icon: "https://mediacentre.euroleague.net/front/mediacentre/v2/images/all/thumbs/el.png" },
    { code: "EC",   label: "Eurocup",    name: "Eurocup",
      icon: "https://mediacentre.euroleague.net/front/mediacentre/v2/images/all/thumbs/ec.png" },
    { code: "BCL",  label: "BCL",        name: "Basketball Champions League",
      icon: "https://i.ibb.co/3myy119F/images.png" },
    { code: "FIBA", label: "Europe Cup", name: "FIBA Europe Cup",
      icon: "https://i.ibb.co/4RLmw443/FIBA-Europe-Cup-logo-svg.webp" },
    { code: "GR",   label: "GBL",        name: "GBL",      icon: FLAG("gr") },
    { code: "ES",   label: "ACB",        name: "ACB",      icon: FLAG("es") },
    { code: "IT",   label: "Serie A",    name: "Serie A",  icon: FLAG("it") },
    { code: "FR",   label: "Pro A",      name: "Pro A",    icon: FLAG("fr") },
    { code: "DE",   label: "BBL",        name: "BBL",      icon: FLAG("de") },
    { code: "TR",   label: "TBSL",       name: "TBSL",     icon: FLAG("tr") },
    { code: "BR",   label: "NBB",        name: "NBB",      icon: FLAG("br") },
    { code: "NBA",  label: "NBA",        name: "NBA",
      icon: "https://a4.espncdn.com/combiner/i?img=%2Fi%2Fespn%2Fmisc_logos%2F500%2Fnba.png" },
    { code: "WNBA", label: "WNBA",       name: "WNBA",
      icon: "https://cdn.bleacherreport.net/images/team_logos/328x328/wnba.png" }
  ];
  BBALL.leagueByCode = Object.fromEntries(BBALL.LEAGUES.map((l) => [l.code, l]));
  BBALL.leagueByName = Object.fromEntries(BBALL.LEAGUES.map((l) => [l.name, l]));
  BBALL.isUS = (code) => code === "NBA" || code === "WNBA";

  // Stat columns (player tables carry MIN; team tables do not).
  BBALL.STAT_COLS = ["MIN","PTS","2PM","2PA","3PM","3PA","FTM","FTA",
                     "DREB","OREB","REB","AST","STL","BLK","TOV","PF"];
  BBALL.TEAM_STAT_COLS = BBALL.STAT_COLS.filter((c) => c !== "MIN");

  /* --------------------------------------------------------------------------
     Data loading. SPLIT per-league files under docs/data/ (built by the R
     scripts), plus a small index.json manifest. Each file is fetched once and
     memoised; the browser's HTTP cache covers navigation between pages.

       index.json                 - manifest (which leagues have data + built_at)
       players/<CODE>.json        - per-league player game logs (Players + Tools)
       teams/<CODE>.json          - per-league team logs; NBA/WNBA season averages
       teamGames/<CODE>.json      - per-league team logs with OPP_ cols (Team Trend)
       leaders/topMost.json, leaders/elLeaders.json
       meta.json
     -------------------------------------------------------------------------- */
  BBALL._cache = {};
  BBALL.getJSON = function (relPath) {
    if (BBALL._cache[relPath]) return BBALL._cache[relPath];
    const url = BBALL.base + "data/" + relPath;
    BBALL._cache[relPath] = fetch(url, { cache: "default" }).then(function (r) {
      if (!r.ok) throw new Error("Could not load " + relPath + " (HTTP " + r.status + ")");
      return r.json();
    });
    return BBALL._cache[relPath];
  };

  BBALL.loadIndex = function () {
    return BBALL.getJSON("index.json").then(function (ix) {
      BBALL.index = ix;
      if (ix && ix.built_at) BBALL.setDataUpdated(ix.built_at);
      return ix;
    });
  };
  BBALL.loadPlayers   = function (code) { return BBALL.getJSON("players/" + code + ".json"); };
  BBALL.loadTeams     = function (code) { return BBALL.getJSON("teams/" + code + ".json"); };
  BBALL.loadTeamGames = function (code) { return BBALL.getJSON("teamGames/" + code + ".json"); };
  BBALL.loadLeaders   = function () {
    return Promise.all([BBALL.getJSON("leaders/topMost.json"),
                        BBALL.getJSON("leaders/elLeaders.json")])
      .then(function (a) { return { topMost: a[0], elLeaders: a[1] }; });
  };

  // UI helpers for loading / error states.
  BBALL.spinner = function (el) {
    if (el) el.innerHTML = '<div class="state-msg"><span class="spin"></span></div>';
  };
  BBALL.showError = function (el, err) {
    const msg = (err && err.message) ? err.message : String(err);
    if (el) el.innerHTML = '<div class="state-msg error">' + BBALL.escapeHtml(msg) +
      ". The data files may not have been built yet.</div>";
    console.error(err);
  };
  // Run a promise with spinner + error handling inside mountEl.
  BBALL.guard = function (mountEl, promise, cb) {
    if (mountEl) BBALL.spinner(mountEl);
    return promise.then(cb).catch(function (e) { BBALL.showError(mountEl, e); });
  };

  /* --------------------------------------------------------------------------
     Formatting / math helpers
     -------------------------------------------------------------------------- */
  BBALL.num = function (x) {
    if (x === null || x === undefined || x === "") return null;
    const n = typeof x === "number" ? x : Number(x);
    return Number.isNaN(n) ? null : n;
  };

  BBALL.mean = function (arr) {
    let s = 0, n = 0;
    for (const v of arr) { const x = BBALL.num(v); if (x !== null) { s += x; n++; } }
    return n ? s / n : null;
  };

  BBALL.round = function (x, d = 0) {
    if (x === null || x === undefined || Number.isNaN(x)) return null;
    const f = Math.pow(10, d);
    return Math.round(x * f) / f;
  };

  // Format a number to d decimals; blank for null/NaN.
  BBALL.fmt = function (x, d = 1) {
    const n = BBALL.num(x);
    return n === null ? "" : n.toFixed(d);
  };

  // Per-column means over an array of row objects.
  BBALL.aggregateMeans = function (rows, cols) {
    const out = {};
    for (const c of cols) out[c] = BBALL.mean(rows.map((r) => r[c]));
    return out;
  };

  const MONTHS = ["Jan","Feb","Mar","Apr","May","Jun","Jul","Aug","Sep","Oct","Nov","Dec"];

  // "2026-12-28, OLY vs PAN" -> "28 Dec 26" (mirrors matchup_cell); full value as title.
  BBALL.fmtMatchupDate = function (value) {
    const raw = String(value == null ? "" : value);
    const iso = raw.slice(0, 10);
    const m = /^(\d{4})-(\d{2})-(\d{2})$/.exec(iso);
    if (!m) return iso;
    const yy = m[1].slice(2);
    return `${Number(m[3])} ${MONTHS[Number(m[2]) - 1]} ${yy}`;
  };

  // "2026-12-28 09:23:00" (or ISO) -> "28 Dec 2026" for the footer stamp.
  BBALL.setDataUpdated = function (ts) {
    const el = document.getElementById("data-updated");
    if (!el) return;
    const m = /^(\d{4})-(\d{2})-(\d{2})/.exec(String(ts));
    el.textContent = m
      ? `Data updated: ${Number(m[3])} ${MONTHS[Number(m[2]) - 1]} ${m[1]}`
      : "";
  };

  BBALL.escapeHtml = function (s) {
    return String(s == null ? "" : s).replace(/[&<>"']/g, (c) =>
      ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" }[c]));
  };
})();
