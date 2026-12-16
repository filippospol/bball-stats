# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#
# This script extracts box-score data for the FIBA Europe Cup.
# Source: the official fiba.basketball site (the competition lives under an event path there, not on
# its own domain like the Champions League, but it is the SAME FIBA platform). Its box score is
# server-rendered and returned as a Next.js RSC flight payload when you request a game page with the
# header RSC: 1. Match ids + team codes come from scrapers/FIBA-fixtures.json (see FIBA-fixtures-generator.js).
# NB: the app keys this competition as code "FIBA" (its logo & "Europe Cup" entry already exist);
# it is a different competition from "EC" (EuroCup, a separate file).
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
league = "FIBA Europe Cup" ; season = "2026-27"
BASE   = "https://www.fiba.basketball"
EVENT  = "fiba-europe-cup-26-27"   # season's event slug; change it next season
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
  url = glue("{BASE}/en/events/{EVENT}/games/{game_id}-{home_code}-{away_code}")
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

  # Team ("TM") line: rebounds/turnovers/fouls charged to the team, not to any player
  # (deadball rebounds, shot-clock/8-second violations, bench/coach technicals). FIBA lists
  # these as a separate team row, so the official team total = player sum + this line. The run
  # appears once per team, home then away (c[0]=home). If it's ever absent the adjustments are 0
  # and the team totals fall back to the player sum.
  tm = str_match_all(txt, '"T_OR":(\\d+),"T_DR":(\\d+),"T_REB":(\\d+),"T_PF":(\\d+),"T_TO":(\\d+)')[[1]]
  tm_row = function(i) if (nrow(tm) >= i) as.numeric(tm[i, 2:6]) else c(0, 0, 0, 0, 0)  # OR,DR,REB,PF,TO
  th = tm_row(1); ta = tm_row(2)
  tm_add = tibble(CODE  = c(home_code, away_code),
                  aOREB = c(th[1], ta[1]), aDREB = c(th[2], ta[2]), aREB = c(th[3], ta[3]),
                  aPF   = c(th[4], ta[4]), aTOV  = c(th[5], ta[5]))

  teams = rows %>%
    group_by(TEAM, CODE) %>%
    summarise(across(c(PTS, `2PM`, `2PA`, `3PM`, `3PA`, FTM, FTA, DREB, OREB, REB, AST, STL, BLK, TOV, PF),
                     ~sum(.x, na.rm = TRUE)), .groups = "drop") %>%
    left_join(tm_add, by = "CODE") %>%                       # add the team-charged line
    mutate(OREB = OREB + coalesce(aOREB, 0), DREB = DREB + coalesce(aDREB, 0),
           REB  = REB  + coalesce(aREB, 0),  TOV  = TOV  + coalesce(aTOV, 0),
           PF   = PF   + coalesce(aPF, 0),
           MATCHUP = matchup, TEAM = clean_name(TEAM)) %>%
    select(TEAM, CODE, MATCHUP, PTS, `2PM`, `2PA`, `3PM`, `3PA`, FTM, FTA,
           DREB, OREB, REB, AST, STL, TOV, BLK, PF)

  list(players = players, teams = teams)
}

# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#' *EXTRACT MATCH ID'S*  (from FIBA-fixtures.json: gameId, date, teams, team codes)
fixtures = fromJSON("scrapers/FIBA-fixtures.json") %>%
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
if (!full_refresh && file.exists("data/FIBA-players.csv") && file.exists("data/FIBA-teams.csv")) {
  try({
    old_players = read_csv("data/FIBA-players.csv", col_types = cols(GAME_ID = "c"), show_col_types = FALSE) %>%
      filter(SEASON == season)
    old_teams = read_csv("data/FIBA-teams.csv", show_col_types = FALSE) %>%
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
  write_csv(players, "data/FIBA-players.csv")
  write_csv(teams,   "data/FIBA-teams.csv")
}
