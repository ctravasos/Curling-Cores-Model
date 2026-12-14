# World Curling (CURLIT) live-scoring API: used for mixed doubles.
#
# Results:  https://livescores.worldcurling.org/curlitsse/Result/Results?season=2627&competition=WMDCC&eventId=1&sessionId=N
#           one session per call; ends marked "X" were not played (concession).
# Schedule: https://livescores.worldcurling.org/{comp}/aspnet/summary.aspx?EventID=1 (HTML) gives session dates.
#
# The API only serves recent seasons and has no athlete names, so mixed doubles
# pairs are rated by country (NOC) within the data we have. Pairs are fairly
# stable within a season; that's the known limitation.

library(jsonlite)

WCF_API  <- "https://livescores.worldcurling.org/curlitsse/Result/Results?season=%s&competition=%s&eventId=%d&sessionId=%d"
WCF_SUM  <- "https://livescores.worldcurling.org/%s/aspnet/summary.aspx?EventID=%d"
WCF_DIR  <- "data/raw/wcf"

# Competitions to pull: season code, competition code, event ID, display name,
# format ("mixed" = mixed doubles, "team" = 4-player), pool for 4-player.
# Add rows here as new events appear on livescores.worldcurling.org.
# (WMDQE26 is the same event as 2627 WMDQE, so it's left out.)
WCF_COMPS <- data.frame(
  season = c("2526",  "2526",  "2627",  "2627",  "2627", "2627", "2627", "2627", "2627", "2627"),
  comp   = c("WMDQE", "WMDCC", "WMDQE", "WMDCC", "ECC",  "ECC",  "WMCC", "WWCC", "WUNI", "WUNI"),
  event  = c(1L,      1L,      1L,      1L,      1L,     2L,     1L,     1L,     1L,     2L),
  name   = c("World Mixed Doubles Qualification Event 2025",
             "World Mixed Doubles Championship 2026",
             "World Mixed Doubles Qualification Event 2026",
             "World Mixed Doubles Championship 2027",
             "European Curling Championships 2026",
             "European Curling Championships 2026",
             "World Men's Curling Championship 2027",
             "World Women's Curling Championship 2027",   # schedule not published yet: appears automatically
             "World University Games 2027", "World University Games 2027"),
  format = c("mixed", "mixed", "mixed", "mixed", "team", "team", "team", "team", "team", "team"),
  pool   = c(NA,      NA,      NA,      NA,      "men",  "women", "men",  "women", "men",  "women"),
  stringsAsFactors = FALSE)
WCF_MIXED <- WCF_COMPS[WCF_COMPS$format == "mixed", ]
WCF_TEAM  <- WCF_COMPS[WCF_COMPS$format == "team", ]

WCF_TEAMS_URL <- "https://livescores.worldcurling.org/%s/aspnet/teams.aspx?EventID=%d"

# 4-player: NOC -> skip name from the event's teams page (cached).
wcf_skips <- function(comp, event, season, refresh = FALSE) {
  f <- file.path(WCF_DIR, sprintf("%s_%s_%d_skips.rds", season, comp, event))
  if (file.exists(f) && !refresh) return(readRDS(f))
  h <- wcf_get(sprintf(WCF_TEAMS_URL, tolower(comp), event))
  if (is.null(h)) return(NULL)
  rows <- regmatches(h, gregexpr("<tr[^>]*>.*?</tr>", h, perl = TRUE))[[1]]
  cells <- lapply(rows, function(r) {
    td <- regmatches(r, gregexpr("<td[^>]*>.*?</td>", r, perl = TRUE))[[1]]
    trimws(gsub("&nbsp;", " ", gsub("<[^>]+>", "", td)))
  })
  cells <- Filter(function(c) length(c) >= 3 && grepl("^[A-Z]{3}$", c[2]) && nzchar(c[3]), cells)
  if (!length(cells)) return(NULL)
  out <- data.frame(noc = vapply(cells, `[`, "", 2), skip = vapply(cells, `[`, "", 3),
                    stringsAsFactors = FALSE)
  saveRDS(out, f)
  out
}

# Surname key for matching WCF skips ("WRANAA Isabella", "ZARDINI LACEDELLI Giulia")
# to Grand Slam team names ("Wrana", "Zardini Lacedelli", "Y. Schwaller").
name_key <- function(x) {
  x <- iconv(x, "UTF-8", "ASCII//TRANSLIT", sub = "")
  x <- toupper(gsub("[^A-Za-z ]", "", x))
  x <- gsub("AA", "A", gsub("OE", "O", gsub("AE", "A", gsub("UE", "U", x))))
  gsub(" ", "", x)
}
wcf_surname <- function(skip) {
  # WCF writes the surname in capitals first: "ZARDINI LACEDELLI Giulia"
  w <- strsplit(skip, " ")[[1]]
  sur <- w[grepl("^[A-ZÀ-Þ-]{2,}$", w)]
  if (!length(sur)) sur <- w[1]
  paste(sur, collapse = " ")
}

wcf_get <- function(url) {
  txt <- tryCatch(suppressWarnings(readLines(url, warn = FALSE, encoding = "UTF-8")),
                  error = function(e) NULL)
  if (is.null(txt)) return(NULL)
  paste(txt, collapse = "\n")
}

# Session dates from the HTML schedule. Returns data.frame(session, date) or NULL.
wcf_session_dates <- function(comp, event, season) {
  h <- wcf_get(sprintf(WCF_SUM, tolower(comp), event))
  if (is.null(h)) return(NULL)
  m <- regmatches(h, gregexpr("SessionID=([0-9]+)&SessionName=[^\"]*\">[^<]*</a>[^<]*</td><td>[A-Za-z]{3} ([0-9]{1,2} [A-Za-z]{3})<br>([0-9:]+)", h))[[1]]
  if (!length(m)) return(NULL)
  sid  <- as.integer(sub(".*SessionID=([0-9]+)&.*", "\\1", m))
  dm   <- sub(".*<td>[A-Za-z]{3} ([0-9]{1,2} [A-Za-z]{3})<br>.*", "\\1", m)
  tm   <- sub(".*<br>([0-9:]+)$", "\\1", m)
  # Season "2627" runs Sep 2026 - Aug 2027: months Sep-Dec are the first year
  y1 <- 2000L + as.integer(substr(season, 1, 2)); y2 <- y1 + 1L
  mon <- match(sub("^[0-9]+ ", "", dm), month.abb)
  yr  <- ifelse(mon >= 9, y1, y2)
  d <- data.frame(session = sid, date = as.Date(sprintf("%d-%02d-%02d", yr, mon,
                  as.integer(sub(" .*", "", dm)))), time = tm)
  d[!duplicated(d$session), ]
}

# Download every session of a competition into WCF_DIR (cached; unfinished
# sessions are re-downloaded when refresh_unfinished = TRUE).
wcf_download_comp <- function(season, comp, event, max_session = 80, pause = 0.25,
                              refresh_unfinished = TRUE) {
  dir.create(WCF_DIR, recursive = TRUE, showWarnings = FALSE)
  misses <- 0L
  for (s in seq_len(max_session)) {
    f <- file.path(WCF_DIR, sprintf("%s_%s_%d_%d.json", season, comp, event, s))
    if (file.exists(f)) {
      x <- tryCatch(fromJSON(f, simplifyVector = FALSE), error = function(e) list())
      done <- length(x) && all(vapply(x, function(g) g$status %in% c("official", "final"), logical(1)))
      if (done || !refresh_unfinished) { misses <- 0L; next }
    }
    txt <- wcf_get(sprintf(WCF_API, season, comp, event, s))
    Sys.sleep(pause)
    if (is.null(txt) || !startsWith(trimws(txt), "[") || trimws(txt) == "[]") {
      misses <- misses + 1L
      if (misses >= 15) break      # men & women share session numbers, so gaps are normal
      next
    }
    misses <- 0L
    writeLines(txt, f, useBytes = TRUE)
  }
  dates <- wcf_session_dates(comp, event, season)
  if (!is.null(dates)) saveRDS(dates, file.path(WCF_DIR, sprintf("%s_%s_%d_dates.rds", season, comp, event)))
  invisible(TRUE)
}

# ---------------------------------------------------------------- Line-ups
# Stone/Stones returns a "Line-ups" stat per game: 4-player rows Fourth/Third/
# Second/Lead/Alternate (rowInfo "S" = skip, "V" = vice), mixed doubles rows
# Female/Male. Values look like "{SURNAME I|SURNAME Firstname}". Only the
# current season is served; older games come back empty.
WCF_STONES <- "https://livescores.worldcurling.org/curlitsse/Stone/Stones?season=%s&competition=%s&eventId=%d&sessionId=%d&gameId=%d&endId=1"

wcf_parse_person <- function(v) {
  if (is.null(v) || !nzchar(v)) return(NA_character_)
  full <- sub("^\\{[^|]*\\|", "", sub("\\}$", "", v))
  trimws(full)
}

# Download (cached) line-ups for every game of a competition. Finished games are
# cached for good; scheduled games are re-checked each run (line-ups appear
# shortly before the game).
wcf_download_lineups <- function(season, comp, event, pause = 0.2) {
  fs <- list.files(WCF_DIR, pattern = sprintf("^%s_%s_%d_[0-9]+\\.json$", season, comp, event), full.names = TRUE)
  out_f <- file.path(WCF_DIR, sprintf("%s_%s_%d_lineups.rds", season, comp, event))
  have <- if (file.exists(out_f)) readRDS(out_f) else NULL
  rows <- list(); fetched <- character(0)
  for (f in fs) {
    sess <- as.integer(sub(".*_([0-9]+)\\.json$", "\\1", f))
    for (g in fromJSON(f, simplifyVector = FALSE)) {
      sess <- g$sessionID %||% sess
      key <- sprintf("%s_%s_%d_%d-%d", season, comp, event, sess, g$gameID)
      done <- (g$status %||% "") %in% c("official", "final")
      if (!is.null(have) && key %in% have$match_id && done) next
      if (key %in% fetched) next
      fetched <- c(fetched, key)
      txt <- wcf_get(sprintf(WCF_STONES, season, comp, event, sess, g$gameID))
      Sys.sleep(pause)
      if (is.null(txt) || !startsWith(trimws(txt), "{")) next
      x <- tryCatch(fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL)
      lu <- Filter(function(s) identical(s$statName, "Line-ups"), x$stats %||% list())
      if (!length(lu)) next
      # Who actually threw (catches mid-game substitutions); first end only here
      throwers <- vapply(x$stones %||% list(), function(s)
        paste(toupper(s$lastName %||% ""), s$firstName %||% ""), "")
      for (r in lu[[1]]$rows) for (side in c("a", "b")) {
        v <- if (side == "a") r$rowValueRed else r$rowValueYellow
        info <- if (side == "a") r$rowInfoRed else r$rowInfoYellow
        nm <- wcf_parse_person(v)
        if (is.na(nm)) next
        rows[[length(rows) + 1]] <- data.frame(
          match_id = key, side = side, team_noc = if (side == "a") g$homeTeam$noc else g$awayTeam$noc,
          player = nm, position = toupper(r$rowTitle %||% ""), role = info %||% "",
          stringsAsFactors = FALSE)
      }
    }
  }
  new <- do.call(rbind, rows)
  if (!is.null(new)) {
    all <- rbind(if (!is.null(have)) have[!have$match_id %in% new$match_id, ], new)
    saveRDS(all, out_f)
  }
  invisible(TRUE)
}

wcf_read_lineups <- function(comps = WCF_COMPS) {
  do.call(rbind, lapply(seq_len(nrow(comps)), function(i) {
    f <- file.path(WCF_DIR, sprintf("%s_%s_%d_lineups.rds", comps$season[i], comps$comp[i], comps$event[i]))
    if (file.exists(f)) readRDS(f) else NULL
  }))
}

wcf_update <- function(comps = WCF_COMPS) {
  for (i in seq_len(nrow(comps))) {
    wcf_download_comp(comps$season[i], comps$comp[i], comps$event[i])
    wcf_download_lineups(comps$season[i], comps$comp[i], comps$event[i])
    if (comps$format[i] == "team") wcf_skips(comps$comp[i], comps$event[i], comps$season[i], refresh = TRUE)
  }
}

# Parse cached files into games + ends tables (same shape as gsoc_clean output,
# so the same model code can be used). Team identity = NOC.
# Defaults to mixed doubles; pass comps = WCF_TEAM for the 4-player events.
wcf_parse_all <- function(comps = WCF_MIXED, dir = WCF_DIR) {
  games <- list(); ends <- list(); seen_ids <- character(0)
  for (i in seq_len(nrow(comps))) {
    pre <- sprintf("%s_%s_%d_", comps$season[i], comps$comp[i], comps$event[i])
    fs <- list.files(dir, pattern = paste0("^", pre, "[0-9]+\\.json$"), full.names = TRUE)
    df <- file.path(dir, paste0(pre, "dates.rds"))
    dates <- if (file.exists(df)) readRDS(df) else NULL
    for (f in fs) {
      sess <- as.integer(sub(".*_([0-9]+)\\.json$", "\\1", f))
      for (g in fromJSON(f, simplifyVector = FALSE)) {
        h <- g$homeTeam; a <- g$awayTeam
        if (is.null(h$noc) || is.null(a$noc)) next
        sess <- g$sessionID %||% sess   # API echoes the nearest session for missing ones
        id <- sprintf("%s%d-%d", pre, sess, g$gameID)
        if (id %in% seen_ids) next
        seen_ids <- c(seen_ids, id)
        e <- g$ends[names(g$ends) != ""]
        en <- as.integer(names(e))
        ph <- trimws(vapply(e, function(x) x$h %||% "", "")); pa <- trimws(vapply(e, function(x) x$a %||% "", ""))
        # Only digits are played ends. "X" = conceded, "/" = not needed (already won), " " = not played
        played <- grepl("^[0-9]+$", ph) & grepl("^[0-9]+$", pa)
        status <- g$status %||% ""
        done <- status %in% c("official", "final")
        lsfe_h <- isTRUE(h$lsfe); lsfe_a <- isTRUE(a$lsfe)
        d <- if (!is.null(dates)) dates$date[dates$session == sess] else as.Date(NA)
        tm <- if (!is.null(dates)) dates$time[dates$session == sess] else ""
        # Session missing from the schedule page: use the nearest session's date
        if (!length(d) && !is.null(dates) && nrow(dates)) {
          d <- dates$date[which.min(abs(dates$session - sess))]; tm <- ""
        }
        games[[length(games) + 1]] <- data.frame(
          match_id = id, date = if (length(d)) d[1] else as.Date(NA), time = if (length(tm)) tm[1] else "",
          event = comps$name[i],
          group = if (comps$format[i] == "mixed") "Mixed Doubles" else if (comps$pool[i] == "women") "Women" else "Men",
          stage = g$gamesTitle %||% "",
          session = sess, sheet = g$sheet %||% "",
          status = if (done) "Match Completed" else if (status == "scheduled") "Match Yet to Begin" else "In Progress",
          completed = done,
          team_a_id = h$noc, team_b_id = a$noc, team_a = h$teamShortName, team_b = a$teamShortName,
          score_a = suppressWarnings(as.integer(h$total)), score_b = suppressWarnings(as.integer(a$total)),
          hammer_a_e1 = if (lsfe_h != lsfe_a) lsfe_h else NA,
          pp_a = h$ppE1 %||% NA_integer_, pp_b = a$ppE1 %||% NA_integer_,
          n_reg_ends = if (comps$format[i] == "mixed") 8L else 10L, has_linescore = done && any(played),
          stringsAsFactors = FALSE)
        if (done && any(played)) {
          n_reg <- if (comps$format[i] == "mixed") 8L else 10L
          ends[[length(ends) + 1]] <- data.frame(
            match_id = id, end = en[played],
            extra = en[played] > n_reg,
            pts_a = as.integer(ph[played]), pts_b = as.integer(pa[played]),
            played = TRUE)
        }
      }
    }
  }
  games <- do.call(rbind, games); ends <- do.call(rbind, ends)
  if (is.null(games)) return(list(games = NULL, ends = NULL))
  games$pool <- ifelse(games$group == "Mixed Doubles", "mixed", tolower(games$group))
  if (is.null(ends)) return(list(games = games, ends = NULL))
  # concession flag: game finished before its last regulation end, with ends
  # marked X. A "/" last end is a win that didn't need the end, not a concession.
  last_end <- tapply(ends$end, ends$match_id, max)
  games$conceded_game <- games$has_linescore & last_end[games$match_id] < games$n_reg_ends
  ends$conceded_game <- games$conceded_game[match(ends$match_id, games$match_id)]
  mixed_ids <- games$match_id[games$pool == "mixed"]
  ends <- rbind(add_hammer_md(ends[ends$match_id %in% mixed_ids, ], games),
                add_hammer(ends[!ends$match_id %in% mixed_ids, ], games))
  list(games = games, ends = ends)
}

# Olympic mixed doubles from the Grand Slam feed: final scores only (no
# linescores, placeholder line-ups), teams named by NOC code. Used for the
# mixed doubles Elo, not the end/concession models. GBR plays as Scotland at
# World Curling events, so map it to SCO.
NOC_MAP <- c(GBR = "SCO")
NOC_NAME <- c(SWE = "Sweden", KOR = "Korea", SCO = "Scotland", NOR = "Norway", CAN = "Canada",
              CZE = "Czechia", USA = "United States", SUI = "Switzerland", ITA = "Italy",
              EST = "Estonia", JPN = "Japan", CHN = "China", AUS = "Australia", GER = "Germany")

olympic_md_games <- function(d) {
  og <- d$games[grepl("Olympic", d$games$event) & grepl("doubles", d$games$group, ignore.case = TRUE) &
                d$games$completed, ]
  if (!nrow(og)) return(NULL)
  noc <- function(x) { x <- toupper(trimws(x)); ifelse(x %in% names(NOC_MAP), NOC_MAP[x], x) }
  a <- noc(og$team_a); b <- noc(og$team_b)
  nm <- function(x) ifelse(x %in% names(NOC_NAME), NOC_NAME[x], x)
  data.frame(match_id = paste0("OG-", og$match_id), date = og$date, time = "",
             event = og$event, group = "Mixed Doubles", stage = og$stage, session = NA_integer_,
             sheet = "", status = "Match Completed", completed = TRUE,
             team_a_id = a, team_b_id = b, team_a = nm(a), team_b = nm(b),
             score_a = og$score_a, score_b = og$score_b,
             hammer_a_e1 = og$hammer_a_e1, pp_a = NA_integer_, pp_b = NA_integer_,
             n_reg_ends = 8L, has_linescore = FALSE, pool = "mixed", conceded_game = NA,
             stringsAsFactors = FALSE)
}

# Mixed doubles hammer rule: the team that scores gives up hammer (same as
# 4-player), but a BLANK end also passes hammer to the other team.
add_hammer_md <- function(ends, games) {
  out <- lapply(split(ends, ends$match_id), function(e) {
    e <- e[order(e$end), ]
    h0 <- games$hammer_a_e1[games$match_id == e$match_id[1]]
    e$hammer_a <- NA
    if (length(h0) && !is.na(h0)) {
      h <- h0
      for (i in seq_len(nrow(e))) {
        e$hammer_a[i] <- h
        if (e$pts_a[i] > 0) h <- FALSE else if (e$pts_b[i] > 0) h <- TRUE else h <- !h
      }
    }
    e
  })
  do.call(rbind, out)
}
