// ================================================================================================
// FIBA Europe Cup (FEC) fixtures downloader - run ONCE PER SEASON (30 seconds).
// Paste into the browser console (F12 > Console) while on
// https://www.fiba.basketball/en/events/fiba-europe-cup-26-27/games and press Enter.
// (If Chrome blocks pasting, type "allow pasting" in the console first.)
//
// Unlike the Champions League (its own site), the FIBA Europe Cup lives on the main fiba.basketball
// site under an event path, but it is the SAME Next.js platform: the whole-season game list is
// server-rendered into the page's React payload (self.__next_f) rather than behind a callable API.
// This reads them out and saves FEC-fixtures.json (every dated game: gameId, date, home, away, and
// the two team codes). Put that file next to FEC-scraper.R in scrapers/. The scraper builds each
// box-score URL as /en/events/<EVENT>/games/{gameId}-{homeCode}-{awayCode} and reads the RSC payload.
//
// NB: run it on the EVENT-scoped games page above (not the generic fiba.basketball games page), so
// the payload holds only FIBA Europe Cup games. Next season, change the event slug in the URL.
// ================================================================================================
(() => {
  // 1) reconstruct the server payload and pull every embedded {...gameId...} object
  const s = (self.__next_f || []).map(x => Array.isArray(x) ? (x[1] || "") : "").join("");
  const objs = []; const seen = new Set(); const re = /"gameId":\s*\d+/g; let m;
  while ((m = re.exec(s))) {
    let b = m.index; while (b > 0 && s[b] !== "{") b--;        // nearest object start
    let depth = 0, inStr = false, esc = false, j = b;          // brace-match to its end
    for (; j < s.length; j++) {
      const c = s[j];
      if (esc) { esc = false; continue; }
      if (c === "\\") { esc = true; continue; }
      if (c === '"') inStr = !inStr;
      else if (!inStr && c === "{") depth++;
      else if (!inStr && c === "}") { if (--depth === 0) { j++; break; } }
    }
    try {
      const o = JSON.parse(s.slice(b, j));
      if (o && o.gameId != null && o.teamA && o.teamB && !seen.has(o.gameId)) {
        seen.add(o.gameId); objs.push(o);
      }
    } catch (e) { /* not a clean game object - skip */ }
  }

  // 2) map to the fixture shape FEC-scraper.R expects, drop undated (TBD) games, sort by date
  const fixtures = objs
    .filter(o => o.gameDateTime && !o.gameDateTime.startsWith("0001"))   // skip placeholder dates
    .map(o => ({
      gameId: String(o.gameId),                  // teamA is the home side, teamB the away side
      date: o.gameDateTime.slice(0, 10),
      home: o.teamA.shortName || o.teamA.officialName,
      away: o.teamB.shortName || o.teamB.officialName,
      homeCode: o.teamA.code,
      awayCode: o.teamB.code
    }))
    .sort((a, b) => a.date.localeCompare(b.date));

  if (fixtures.length === 0) {
    console.log("No games found in the page payload. Make sure the games list has loaded, then re-run.");
    return;
  }

  const blob = new Blob([JSON.stringify(fixtures, null, 1)], { type: "application/json" });
  const a = document.createElement("a");
  a.href = URL.createObjectURL(blob);
  a.download = "FIBA-fixtures.json";
  a.click();
  console.log(`DONE - ${fixtures.length} fixtures saved to FEC-fixtures.json ` +
              `(${fixtures[0].date} .. ${fixtures[fixtures.length - 1].date})`);
})();
