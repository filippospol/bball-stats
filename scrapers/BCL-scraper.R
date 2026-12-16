# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#
# This script extracts box-score data for the Basketball Champions League (FIBA BCL).
# Source: the official championsleague.basketball site. Its box score is server-rendered and
# returned as a Next.js RSC flight payload when you request a game page with the header RSC: 1.
# Match ids + team codes come from scrapers/BCL-fixtures.json (see BCL-fixtures-generator.js).
# (The FIBA LiveStats webcast feed is NOT used: its shared match-ids collide with other leagues.)
# Author: Filippos Polyzos
#
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

#' *LOAD LIBRARIES*
library(dplyr)
library(purrr)
library(stringr)
library(stringi)
library(httr)
library(jsonlite)
library(glue)
library(lubridate)
library(readr)

# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#' *CONFIG*
league = "Basketball Champions League" ; season = "2026-27"
BASE   = "https://www.championsleague.basketball"
# A browser User-Agent is enough; the site answers plain httr with 200 (no Cloudflare block here).
USER_AGENT   = paste0("Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 ",
                      "(KHTML, like Gecko) Chrome/124.0 Safari/537.36")
POLITE_DELAY = 1.0

# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#' *HELPERS*
`%||%` = function(a, b) if (is.null(a) || length(a) == 0 || is.na(a[1])) b else a
clean_name = function(x) str_squish(stri_trans_toupper(stri_trans_general(x %||% "", "latin-ascii")))
mmss_to_min = function(x) {                               # "10:25" -> 10 (rounded minutes)
  x = str_trim(x %||% "")
  if (!str_detect(x, "\\d+:\\d+")) return(NA_real_)
  p = as.integer(str_split(x, ":", simplify = TRUE))
  round((p[1] * 60 + p[2]) / 60)
}

#' *FETCH ONE GAME'S RSC FLIGHT PAYLOAD*  (the box score is inside it)
fetch_rsc = function(game_id, home_code, away_code, max_tries = 3) {
  url = glue("{BASE}/en/games/{game_id}-{home_code}-{away_code}")
  for (att in seq_len(max_tries)) {
    r = tryCatch(GET(url, user_agent(USER_AGENT), add_headers(RSC = "1"), timeout(45)),
                 error = function(e) NULL)
    if (!is.null(r) && status_code(r) == 200) {
      txt = content(r, "text", encoding = "UTF-8")
      if (nchar(txt) > 0) { Sys.sleep(POLITE_DELAY); return(txt) }
    }
    if (!is.null(r)) message("  ! HTTP ", status_code(r), " on ", url)
    Sys.sleep(POLITE_DELAY * att)
  }
  NULL
}

#' *PARSE ONE GAME'S BOX SCORE FROM THE RSC PAYLOAD*
# Structure: "gameDetails":{"c":[ {team}, {team} ]}; each team = {"Id":"T_<orgId>","Score":N,
# "Periods":[...],"Children":[{"Id":"P_<personId>","Stats":{AS,BS,DR,OR,REB,FG2M,FG2A,FG3M,FG3A,
# FTM,FTA,PF,PTS,ST,TO,TP,...}}]}. A roster list maps personId -> first/last name. teamA (c[0]) = home.
parse_boxscore = function(txt, game_id, gdate, home, away, home_code, away_code) {
  if (is.null(txt)) return(NULL)
  
  # personId -> "First Last"
  nm = str_match_all(txt, '"personId":(\\d+),"firstName":"([^"]*)","lastName":"([^"]*)"')[[1]]
  name_of = if (nrow(nm)) setNames(str_squish(paste(nm[, 3], nm[, 4])), nm[, 2]) else character(0)
  
  # the two team nodes (home first) and the players, by position
  tpos = str_locate_all(txt, '"Id":"T_\\d+","Score":\\d+')[[1]]
  if (nrow(tpos) < 2) return(NULL)                        # not played / no box score
  pm   = str_match_all(txt, '"Id":"P_(\\d+)","Stats":\\{([^{}]*)\\}')[[1]]
  if (nrow(pm) == 0) return(NULL)
  ppos = str_locate_all(txt, '"Id":"P_\\d+","Stats":\\{')[[1]][, 1]
  
  rows = map_dfr(seq_len(nrow(pm)), function(i) {
    st = tryCatch(fromJSON(paste0("{", pm[i, 3], "}")), error = function(e) NULL)
    if (is.null(st)) return(NULL)
    side_home = ppos[i] < tpos[2, 1]                      # before the 2nd team node = home side
    num = function(k) { v = st[[k]]; if (is.null(v) || length(v) == 0) NA_real_ else as.numeric(v) }
    tibble(
      PLAYER = clean_name(name_of[pm[i, 2]] %||% ""),
      TEAM   = if (side_home) home else away,
      CODE   = if (side_home) home_code else away_code,
      MIN = mmss_to_min(st$TP %||% NA), PTS = num("PTS"),
      `2PM` = num("FG2M"), `2PA` = num("FG2A"), `3PM` = num("FG3M"), `3PA` = num("FG3A"),
      FTM = num("FTM"), FTA = num("FTA"),
      DREB = num("DR"), OREB = num("OR"), REB = num("REB"),
      AST = num("AS"), STL = num("ST"), TOV = num("TO"), BLK = num("BS"), PF = num("PF")
    )
  })
  if (nrow(rows) == 0) return(NULL)
  
  matchup = paste0(gdate, ", ", home_code, " vs ", away_code)
  players = rows %>%
    mutate(GAME_ID = game_id, SEASON = season, LEAGUE = league, MATCHUP = matchup,
           TEAM = clean_name(TEAM)) %>%
    filter(!is.na(MIN) & MIN > 0) %>%                     # drop DNPs
    select(GAME_ID, SEASON, LEAGUE, PLAYER, TEAM, MATCHUP, MIN, PTS,
           `2PM`, `2PA`, `3PM`, `3PA`, FTM, FTA, DREB, OREB, REB, AST, STL, TOV, BLK, PF)
  
  teams = rows %>%
    group_by(TEAM, CODE) %>%
    summarise(across(c(PTS, `2PM`, `2PA`, `3PM`, `3PA`, FTM, FTA, DREB, OREB, REB, AST, STL, BLK, TOV, PF),
                     ~sum(.x, na.rm = TRUE)), .groups = "drop") %>%
    mutate(MATCHUP = matchup, TEAM = clean_name(TEAM)) %>%
    select(TEAM, CODE, MATCHUP, PTS, `2PM`, `2PA`, `3PM`, `3PA`, FTM, FTA,
           DREB, OREB, REB, AST, STL, TOV, BLK, PF)
  
  list(players = players, teams = teams)
}

# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#' *EXTRACT MATCH ID'S*  (from BCL-fixtures.json: gameId, date, teams, team codes)
fixtures = fromJSON("scrapers/BCL-fixtures.json") %>%
  as_tibble() %>%
  filter(!is.na(gameId) & gameId != "") %>%
  mutate(date = as_date(date)) %>%
  arrange(date)

# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#' *GAMES ALREADY SAVED*
# Only games that are not in the .csv files yet get downloaded. On Mondays (and on manual runs
# with "full refresh" ticked) the yml file sets FULL_REFRESH=true and every game is downloaded again.
full_refresh = Sys.getenv("FULL_REFRESH") == "true"
old_players = tibble(GAME_ID = character(), SEASON = character(), MATCHUP = character())
old_teams   = tibble(MATCHUP = character())
if (!full_refresh && file.exists("data/BCL-players.csv") && file.exists("data/BCL-teams.csv")) {
  try({
    old_players = read_csv("data/BCL-players.csv", col_types = cols(GAME_ID = "c"), show_col_types = FALSE) %>%
      filter(SEASON == season)
    old_teams = read_csv("data/BCL-teams.csv", show_col_types = FALSE) %>%
      filter(MATCHUP %in% old_players$MATCHUP)
  }, silent = TRUE)
}
fixtures = fixtures %>% filter(!as.character(gameId) %in% old_players$GAME_ID)
message(sprintf("%d game(s) to try.", nrow(fixtures)))

# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#' *LOOP OVER GAMES AND GET BOXSCORES*
PP = list(); TT = list()
for (i in seq_len(nrow(fixtures))) {
  if (is.na(fixtures$date[i]) || fixtures$date[i] >= today()) break   # stop at first future game
  txt = fetch_rsc(fixtures$gameId[i], fixtures$homeCode[i], fixtures$awayCode[i])
  out = tryCatch(parse_boxscore(txt, fixtures$gameId[i], fixtures$date[i],
                                fixtures$home[i], fixtures$away[i],
                                fixtures$homeCode[i], fixtures$awayCode[i]),
                 error = function(e) NULL)
  if (is.null(out) || nrow(out$players) == 0) { message("  - no box score yet: ", fixtures$gameId[i]); next }
  message(sprintf("  + %s  %s %d-%d  (%d players)", fixtures$gameId[i], fixtures$homeCode[i],
                  sum(out$teams$PTS[out$teams$CODE == fixtures$homeCode[i]]),
                  sum(out$teams$PTS[out$teams$CODE == fixtures$awayCode[i]]), nrow(out$players)))
  PP[[length(PP) + 1L]] = out$players
  TT[[length(TT) + 1L]] = out$teams
}
rm(list = setdiff(ls(), c("PP", "TT", "old_players", "old_teams")))

# old games + new games:
players = bind_rows(old_players, bind_rows(PP) %>% mutate(across(any_of("GAME_ID"), as.character)))
teams   = bind_rows(old_teams, bind_rows(TT))

# write files in .csv format (only if there is something to write, so a bad run keeps the old files)
if (nrow(players) > 0) {
  write_csv(players, "data/BCL-players.csv")
  write_csv(teams,   "data/BCL-teams.csv")
}