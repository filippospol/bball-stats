# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#
# Builds docs/data/bball-stats-app-data.json : a single precomputed bundle of
# every object the web app needs, so each page loads one file instead of
# fetching ~20 CSVs and re-running all the transforms in the browser.
# (The old .rds bundle for the Shiny app is kept below but commented out.)
#
# Run after the scrapers, from the repo root:  Rscript data/bball-stats-build-data.R
# Reads the CSVs that are already on disk (local paths, not the GitHub URL).
# Author: Filippos Polyzos
#
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

suppressPackageStartupMessages({
  library(dplyr)
  library(purrr)
  library(tidyr)
  library(lubridate)
  library(tibble)
  library(stringr)
  library(stringi)
  library(jsonlite)
})

# Quiet reader (mirrors the app's wrapper):
vroom = function(...) suppressWarnings(suppressMessages(vroom::vroom(...)))

# Where the CSVs live locally (repo root is the working dir in CI):
data_path = "data/"

# RDS output (disabled - the Shiny app is being replaced by the static web app):
# out_path  = paste0(data_path, "bball-stats-app-data.rds")

# JSON output for the static web app. GitHub Pages serves docs/, so the pages
# fetch these with relative paths (./data/...). Written as SPLIT per-league files
# (see emit_split below) so each page loads only what it needs.
out_dir  = "docs/data"

# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Canonical schemas. any_of() ignores CODE for the files that don't have it:
stat_cols    = c("MIN","PTS","2PM","2PA","3PM","3PA","FTM","FTA",
                 "DREB","OREB","REB","AST","STL","BLK","TOV","PF")
tstat_cols   = setdiff(stat_cols, "MIN")
players_cols = c("GAME_ID","SEASON","LEAGUE","PLAYER","TEAM","MATCHUP", stat_cols) # CODE,
teams_cols   = c("TEAM","CODE","MATCHUP", tstat_cols)

# File prefixes -> LEAGUE labels used by the Trend/Leaders filters:
leagues = c(EL="Euroleague", EC="Eurocup", BCL="Basketball Champions League",
            FIBA="FIBA Europe Cup", ES="ACB", GR="GBL", IT="Serie A",
            FR="Pro A", DE="BBL", TR="TBSL", BR="NBB", NBA="NBA", WNBA="WNBA")
teamlog = leagues[!names(leagues) %in% c("NBA","WNBA")]   # NBA/WNBA team files are season averages

# A correctly-typed empty table, so a missing/failed CSV degrades to an empty
# league instead of crashing the whole build (character keys, numeric stats).
make_empty = function(cols) {
  char_cols = intersect(cols, c("GAME_ID","SEASON","LEAGUE","PLAYER","TEAM","MATCHUP","CODE"))
  num_cols  = setdiff(cols, char_cols)
  as_tibble(c(setNames(lapply(char_cols, function(x) character(0)), char_cols),
              setNames(lapply(num_cols,  function(x) numeric(0)),   num_cols)))[cols]
}

# One reader for every file: fixes column order/set and id-column types:
read_stats = function(file, cols) {
  path = paste0(data_path, file)
  if (!file.exists(path)) {
    message("  MISSING ", file, " -> empty table")
    return(make_empty(cols))
  }
  vroom(path) %>%
    mutate(across(any_of(c("GAME_ID","LEAGUE")), as.character),
           across(any_of(stat_cols), as.numeric)) %>%
    select(any_of(cols))
}

# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# GLOBAL NAME / TEAM CANONICALIZATION
# ----------------------------------------------------------------------------------------------
# The same club or player is written differently across leagues: casing ("Paris"
# vs "PARIS"), word order (GBL emits SURNAME NAME), accents/scripts (Greek
# "ΟΛΥΜΠΙΑΚΟΣ" vs "Olympiacos"), and sponsor words ("Baskonia" vs "KOSNER
# BASKONIA"). Left as-is, one entity shows up two or three times in the cross-
# league Tools dropdowns. This collapses those variants to one canonical label
# using GENERAL RULES ONLY - there are NO hardcoded team or player names below;
# every decision is derived from the data itself. A review file of every merge
# is written to data/_name_merge_review.csv so Filippos can audit it.
#
#   Rule 1 (key)    same multiset of normalized, accent/order/case-stripped
#                   tokens  -> same entity. Catches order + case + accents.
#   Rule 2 (subset) one name's tokens are a subset of another's (sponsor/middle
#                   names added) AND they share a token -> same entity.
#   Rule 3 (fuzzy)  OPTIONAL, teams only: the longest distinctive token of each
#                   is a near-spelling-variant (Levenshtein ratio >= fuzzy_min)
#                   but NOT identical -> same entity. Catches transliteration
#                   (OLYMPIAKOS vs OLYMPIACOS). Identical-token-but-different-
#                   rest (Turk TELEKOM vs TELEKOM Bonn; three Hapoel clubs) is
#                   deliberately NOT merged - that is Rule 2's job, and it only
#                   fires when they genuinely nest.

# Generic, non-identifying words dropped before comparison (multilingual
# "basketball"/"club" noise + common sponsor-y filler). NOT team identities.
GENERIC_WORDS = c("BC","BK","KK","SC","CLUB","BASKET","BASKETS","BASKETBALL","FC","PBC","BG","SK",
                  "US","CB","CD","CS","BBC","AS","THE","OF","IF","HOTELS","COLLECTION",
                  "BASQUETE","PALLACANESTRO","BALONCESTO","BASQUET")

# normalized token list for one name (transliterate -> ASCII -> upper -> split)
.name_tokens = function(x) {
  x = stri_trans_general(x, "Any-Latin; Latin-ASCII")
  x = str_squish(toupper(str_replace_all(x, "[^A-Za-z0-9 ]", " ")))
  lapply(str_split(x, " "), function(t) {
    t = t[nchar(t) > 0]
    core = t[!t %in% GENERIC_WORDS]
    if (length(core)) core else t                 # keep something if all-generic
  })
}
.is_ascii = function(s) !grepl("[^ -~]", s)
# the sorted-unique-token key of a name (what Rule 1 groups on)
.name_key = function(x) vapply(lapply(.name_tokens(x), function(t) sort(unique(t))),
                               function(t) paste(t, collapse = " "), character(1))

# Returns tibble(FORM, CANON): each distinct form mapped to its chosen canonical.
name_canon_map = function(forms, weights, use_fuzzy = FALSE, fuzzy_min = 0.86, min_tok_len = 5,
                          lock_keys = character(0)) {
  nm = forms; w = weights
  K  = lapply(.name_tokens(nm), unique)
  n  = length(nm)
  parent = seq_len(n)
  find = function(i) { r=i; while (parent[r]!=r) r=parent[r]
                       while (parent[i]!=r) { nx=parent[i]; parent[i]<<-r; i=nx }; r }
  uni  = function(a,b) { ra=find(a); rb=find(b); if (ra!=rb) parent[rb]<<-ra }

  # Rule 1: identical sorted-token key
  keyv = vapply(K, function(t) paste(sort(t), collapse=" "), character(1))
  for (g in split(seq_len(n), keyv)) if (length(g) > 1) for (j in 2:length(g)) uni(g[1], g[j])

  # Rule 2: token-subset with an anti-hub guard. A shorter name folds into a
  #   longer one ONLY when it nests into exactly one distinct larger entity. So
  #   "Baskonia" -> "KOSNER BASKONIA" (one super) merges, but a bare "DA SILVA"
  #   that sits under both "OSCAR DA SILVA" and "TRISTAN DA SILVA" (two different
  #   people), or a lone "ALEX" under dozens of "ALEX <surname>", does not - it is
  #   ambiguous, so every such name is left alone. Candidate supersets are found
  #   by token blocking: a superset must contain every token of the shorter name.
  t2i = list(); for (i in seq_len(n)) for (tk in K[[i]]) t2i[[tk]] = c(t2i[[tk]], i)
  for (i in seq_len(n)) {
    if (keyv[i] %in% lock_keys) next                 # a name that stands alone in >=2
                                                     # competitions is a real club, never a
                                                     # fragment to fold into a longer, different
                                                     # one (AEK Athens vs Petrolina AEK/Larnaca)
    cand = Reduce(intersect, t2i[K[[i]]])            # forms containing ALL of i's tokens
    supers = cand[keyv[cand] != keyv[i]]             # strictly larger (contain i + more)
    sk = unique(keyv[supers])
    if (length(sk) == 1) uni(i, supers[1])           # exactly one larger entity -> safe
  }

  # Rule 3: fuzzy on the longest distinctive token (teams only)
  if (use_fuzzy) {
    dt = vapply(K, function(t) { t = t[nchar(t) >= min_tok_len]
                                 if (length(t)) t[which.max(nchar(t))] else "" }, character(1))
    cand = which(nchar(dt) > 0)
    if (length(cand) > 1) for (a in 1:(length(cand)-1)) for (b in (a+1):length(cand)) {
      i = cand[a]; j = cand[b]; x = dt[i]; y = dt[j]
      if (x == y) next                                   # identical core -> leave to Rule 2
      if (abs(nchar(x) - nchar(y)) > 2) next
      if (1 - adist(x, y)[1,1] / max(nchar(x), nchar(y)) >= fuzzy_min) uni(i, j)
    }
  }

  comp = vapply(seq_len(n), find, integer(1))
  info = tibble(FORM = nm, w = w, ntok = lengths(K), asc = .is_ascii(nm), comp = comp)
  # Canonical per group: fewest tokens, then ASCII over non-ASCII (Latin over
  # Greek), then most games, then shortest, then alphabetical - all deterministic.
  canon = info %>% group_by(comp) %>%
    arrange(ntok, desc(asc), desc(w), nchar(FORM), FORM, .by_group = TRUE) %>%
    summarise(CANON = first(FORM), .groups = "drop")
  info %>% left_join(canon, by = "comp") %>% transmute(FORM, CANON)
}

# apply a FORM->CANON map to a character vector (unmapped values pass through)
remap_names = function(x, m) { v = setNames(m$CANON, m$FORM); coalesce(unname(v[x]), x) }

# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

message("Reading player files ...")
players = imap(leagues, ~ read_stats(paste0(.y,"-players.csv"), players_cols) %>%
                 mutate(LEAGUE = .x,
                        # WNBA writes SEASON as a bare year:
                        SEASON = if (is.numeric(SEASON)) paste0(SEASON-1,"-",substr(SEASON,3,4))
                        else as.character(SEASON)) %>%
                 distinct(PLAYER, MATCHUP, .keep_all = TRUE))

# --- Canonicalize PLAYER across every league (order/case/accents + subset; no
#     fuzzy, so distinct real players are never collapsed). Fixes e.g. GBL's
#     "NUNN KENDRICK" vs "KENDRICK NUNN" appearing twice in the Tools tab.
player_forms = bind_rows(map(players, ~ tibble(PLAYER = .x$PLAYER))) %>% count(PLAYER, name = "w")
player_map   = name_canon_map(player_forms$PLAYER, player_forms$w, use_fuzzy = FALSE)
players = map(players, ~ mutate(.x, PLAYER = remap_names(PLAYER, player_map)))
message("  canonicalized players: ", sum(player_map$FORM != player_map$CANON), " variant(s) merged")

playersTab = map(players, ~ .x %>%
                   select(-any_of(c("GAME_ID","SEASON","LEAGUE"))) %>%
                   arrange(PLAYER, desc(MATCHUP)))

playersAll = bind_rows(players) %>%
  arrange(PLAYER, LEAGUE, desc(MATCHUP)) %>%
  mutate(PR=PTS+REB, PA=PTS+AST, PRA=PTS+REB+AST, RA=REB+AST) %>%
  select(-any_of(c("GAME_ID","CODE")))

message("Reading team files ...")
teams = map(set_names(names(teamlog)),
            ~ read_stats(paste0(.x,"-teams.csv"), teams_cols) %>%
              distinct(TEAM, MATCHUP, .keep_all = TRUE))

teamsNBA  = read_stats("NBA-teams.csv",  c("TEAM","GP",tstat_cols)) %>% arrange(TEAM)
teamsWNBA = read_stats("WNBA-teams.csv", c("TEAM","GP",tstat_cols)) %>% arrange(TEAM)

# --- Canonicalize TEAM across the box-score leagues (casing + sponsor words +
#     Greek-script transliteration via fuzzy). NBA/WNBA are excluded on purpose:
#     their season-average tables share US city names across the two leagues
#     (e.g. ATLANTA Hawks / ATLANTA Dream) and would false-merge. Forms come from
#     both the team files and the player-file TEAM column so the two line up.
team_forms = bind_rows(
  bind_rows(map(teams, ~ tibble(TEAM = .x$TEAM))),
  playersAll %>% filter(LEAGUE %in% unname(teamlog)) %>% transmute(TEAM)
) %>% count(TEAM, name = "w")
# A club written with the SAME bare key in two or more competitions' TEAM files is a real
# identity, not an abbreviation to absorb. Lock those keys so the subset rule can't fold them
# into a longer, different club that merely shares a word (e.g. "AEK" = AEK Athens, written bare
# in both the GBL and BCL team files, must not be swallowed by "Petrolina AEK" = AEK Larnaca in
# FIBA). Team files carry each league's official name (sponsored where applicable), so a bare key
# in >=2 of them is a genuine standalone club - whereas e.g. "Baskonia" is bare only in its EL
# team file (ACB writes "Kosner Baskonia"), so it stays mergeable. Derived from the data; no
# club names hardcoded. (Rule-1 clubs that share an identical key across leagues - Real Madrid,
# Anadolu Efes - land in this set too, but the lock only gates the subset rule, not Rule 1, so
# their same-key merges are unaffected.)
lock_keys = imap(teams, ~ tibble(TEAM = .x$TEAM, LG = .y)) %>% bind_rows() %>%
  distinct(TEAM, LG) %>% mutate(KEY = .name_key(TEAM)) %>%
  group_by(KEY) %>% summarise(nLg = n_distinct(LG), .groups = "drop") %>%
  filter(nLg >= 2) %>% pull(KEY)
team_map = name_canon_map(team_forms$TEAM, team_forms$w, use_fuzzy = TRUE, fuzzy_min = 0.86,
                          lock_keys = lock_keys)
teams      = map(teams, ~ mutate(.x, TEAM = remap_names(TEAM, team_map)))
playersAll = mutate(playersAll, TEAM = remap_names(TEAM, team_map))
playersTab = map(playersTab, ~ mutate(.x, TEAM = remap_names(TEAM, team_map)))
message("  canonicalized teams:   ", sum(team_map$FORM != team_map$CANON), " variant(s) merged")

# --- Audit trail: every variant that was folded into a canonical label, so the
#     merges can be reviewed (and GENERIC_WORDS / fuzzy_min tuned) without digging
#     through the data. Nothing here is hardcoded; it is purely a report.
merge_review = bind_rows(
  player_map %>% filter(FORM != CANON) %>% transmute(KIND = "player", CANONICAL = CANON, VARIANT = FORM),
  team_map   %>% filter(FORM != CANON) %>% transmute(KIND = "team",   CANONICAL = CANON, VARIANT = FORM)
) %>% arrange(KIND, CANONICAL, VARIANT)
readr::write_csv(merge_review, paste0(data_path, "_name_merge_review.csv"))
message("  wrote ", nrow(merge_review), " merges -> ", data_path, "_name_merge_review.csv")

# Team game logs bound together, tagged with the LEAGUE names used in the player
# files. OPP_ columns = the other team's line in the same game.
teamGamesFA = imap(teams, ~ .x %>% mutate(LEAGUE = teamlog[[.y]])) %>%
  bind_rows() %>%
  select(-any_of("CODE")) %>%
  distinct(LEAGUE, TEAM, MATCHUP, .keep_all = TRUE) %>%
  group_by(LEAGUE, MATCHUP) %>%
  filter(n() == 2) %>%                                                  # both teams present
  mutate(across(any_of(tstat_cols), ~ rev(.), .names = "OPP_{.col}")) %>%
  ungroup() %>%
  arrange(TEAM, LEAGUE, desc(MATCHUP))

# Stat Leaders tab (kept verbatim; NB the season/date cut-offs are hard-coded):
topMost = playersAll %>%
  filter(LEAGUE=="NBA" & SEASON=="2026-27") %>% #2026-27
  mutate(DATE=lubridate::as_date(substr(MATCHUP,1,10))) %>%
  # filter(DATE<"2026-04-14") %>%
  select(PLAYER,TEAM,PTS,REB,AST,`3PM`,STL,BLK,TOV) %>%
  group_by(PLAYER,TEAM) %>%
  reframe(GAMES=n(), across(PTS:TOV, ~ sum(.,na.rm=T))) %>%
  distinct(PLAYER,.keep_all = T) %>%
  arrange(-PTS) %>% ungroup()

elLeaders = playersAll %>%
  filter(LEAGUE=="Euroleague" & SEASON=="2026-27") %>%
  mutate(DATE=lubridate::as_date(substr(MATCHUP,1,10))) %>%
  #filter(DATE<"2026-04-21") %>%
  select(PLAYER,TEAM,PTS,REB,AST,`3PM`,STL,BLK,TOV) %>%
  group_by(PLAYER,TEAM) %>%
  reframe(GAMES=n(), across(PTS:TOV, ~ sum(.,na.rm=T))) %>%
  distinct(PLAYER,.keep_all = T) %>%
  arrange(-PTS) %>% ungroup()

# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Bundle everything into one named list, plus a small meta block so the app can
# show "data as of ..." and detect a stale/short build.
app_data = list(
  playersTab  = playersTab,
  playersAll  = playersAll,
  teams       = teams,
  teamsNBA    = teamsNBA,
  teamsWNBA   = teamsWNBA,
  teamGamesFA = teamGamesFA,
  topMost     = topMost,
  elLeaders   = elLeaders,
  meta        = list(
    built_at   = Sys.time(),
    player_rows = map_int(playersTab, nrow),
    team_rows   = map_int(teams, nrow),
    total_player_rows = nrow(playersAll)
  )
)

# --- RDS bundle (disabled; kept for reference / to revive the Shiny app) -------
# saveRDS(app_data, out_path)   # default gzip; use compress="xz" for a smaller blob

# --- SPLIT JSON for the static web app ----------------------------------------
# One file per league (plus a small index.json manifest) so each page loads only
# what it needs instead of one ~25 MB bundle. Each tibble serializes as an array
# of row objects; NA -> null; scalars unboxed; full numeric precision.
# emit_split is identical to the one in data/rds-to-json.R.
emit_split <- function(app_data, out_dir = "docs/data") {
  out_dir <- sub("/+$", "", out_dir)
  wj <- function(x, path) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    write_json(x, path, dataframe = "rows", auto_unbox = TRUE,
               na = "null", digits = NA, pretty = FALSE)
  }
  leagues <- c(EL="Euroleague", EC="Eurocup", BCL="Basketball Champions League",
               FIBA="FIBA Europe Cup", ES="ACB", GR="GBL", IT="Serie A",
               FR="Pro A", DE="BBL", TR="TBSL", BR="NBB", NBA="NBA", WNBA="WNBA")

  # Players per league (from playersAll: carries SEASON/LEAGUE + PR/PA/PRA/RA, so
  # one file feeds both the Players page and the player Tools).
  player_codes <- character(0)
  for (code in names(leagues)) {
    rows <- app_data$playersAll[app_data$playersAll$LEAGUE == leagues[[code]], , drop = FALSE]
    if (nrow(rows) > 0) {
      wj(rows, file.path(out_dir, "players", paste0(code, ".json")))
      player_codes <- c(player_codes, code)
    }
  }

  # Team tables. Domestic: game logs (app_data$teams, keyed by code).
  team_dom <- character(0)
  for (code in names(app_data$teams)) {
    rows <- app_data$teams[[code]]
    if (!is.null(rows) && nrow(rows) > 0) {
      wj(rows, file.path(out_dir, "teams", paste0(code, ".json")))
      team_dom <- c(team_dom, code)
    }
  }
  # US: season-average tables.
  team_us <- character(0)
  if (!is.null(app_data$teamsNBA)  && nrow(app_data$teamsNBA)  > 0) {
    wj(app_data$teamsNBA,  file.path(out_dir, "teams", "NBA.json"));  team_us <- c(team_us, "NBA")
  }
  if (!is.null(app_data$teamsWNBA) && nrow(app_data$teamsWNBA) > 0) {
    wj(app_data$teamsWNBA, file.path(out_dir, "teams", "WNBA.json")); team_us <- c(team_us, "WNBA")
  }

  # Team game logs with OPP_ columns per league (Team Trend; no NBA/WNBA).
  tg_codes <- character(0)
  for (code in names(leagues)) {
    if (code %in% c("NBA", "WNBA")) next
    rows <- app_data$teamGamesFA[app_data$teamGamesFA$LEAGUE == leagues[[code]], , drop = FALSE]
    if (nrow(rows) > 0) {
      wj(rows, file.path(out_dir, "teamGames", paste0(code, ".json")))
      tg_codes <- c(tg_codes, code)
    }
  }

  # Leaderboards + meta.
  wj(app_data$topMost,   file.path(out_dir, "leaders", "topMost.json"))
  wj(app_data$elLeaders, file.path(out_dir, "leaders", "elLeaders.json"))
  wj(app_data$meta,      file.path(out_dir, "meta.json"))

  # Manifest. I() keeps each list an array even when it has a single element.
  manifest <- list(
    built_at      = app_data$meta$built_at,
    players       = I(player_codes),
    teamsDomestic = I(team_dom),
    teamsUS       = I(team_us),
    teamGames     = I(tg_codes),
    leaders       = I(c("topMost", "elLeaders"))
  )
  wj(manifest, file.path(out_dir, "index.json"))

  message("Wrote split JSON to ", out_dir, "/: ",
          length(player_codes), " player leagues, ",
          length(team_dom) + length(team_us), " team tables, ",
          length(tg_codes), " team-game logs")
  invisible(out_dir)
}

emit_split(app_data, out_dir)

message("  players (per league): ", paste(names(app_data$meta$player_rows),
                                          app_data$meta$player_rows, sep="=", collapse="  "))
message("  playersAll rows: ", app_data$meta$total_player_rows)
