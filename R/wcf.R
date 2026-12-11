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

# Competitions to pull: season code, competition code, event ID, display name.
# Add rows here as new mixed doubles events appear.
WCF_COMPS <- data.frame(
  season = c("2526",  "2526",  "2627"),
  comp   = c("WMDQE", "WMDCC", "WMDCC"),
  event  = c(1L, 1L, 1L),
  name   = c("World Mixed Doubles Qualification Event 2025",
             "World Mixed Doubles Championship 2026",
             "World Mixed Doubles Championship 2027"),
  stringsAsFactors = FALSE)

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
      if (misses >= 6) break       # sessions are contiguous; stop after a run of empties
      next
    }
    misses <- 0L
    writeLines(txt, f, useBytes = TRUE)
  }
  dates <- wcf_session_dates(comp, event, season)
  if (!is.null(dates)) saveRDS(dates, file.path(WCF_DIR, sprintf("%s_%s_%d_dates.rds", season, comp, event)))
  invisible(TRUE)
}

wcf_update <- function(comps = WCF_COMPS) {
  for (i in seq_len(nrow(comps)))
    wcf_download_comp(comps$season[i], comps$comp[i], comps$event[i])
}

# Parse cached files into games + ends tables (same shape as gsoc_clean output,
# so the same model code can be used). Team identity = NOC.
wcf_parse_all <- function(comps = WCF_COMPS, dir = WCF_DIR) {
  games <- list(); ends <- list()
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
        id <- sprintf("%s%d-%d", pre, sess, g$gameID)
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
        games[[length(games) + 1]] <- data.frame(
          match_id = id, date = if (length(d)) d[1] else as.Date(NA), time = if (length(tm)) tm[1] else "",
          event = comps$name[i], group = "Mixed Doubles", stage = g$gamesTitle %||% "",
          session = sess, sheet = g$sheet %||% "",
          status = if (done) "Match Completed" else if (status == "scheduled") "Match Yet to Begin" else "In Progress",
          completed = done,
          team_a_id = h$noc, team_b_id = a$noc, team_a = h$teamShortName, team_b = a$teamShortName,
          score_a = suppressWarnings(as.integer(h$total)), score_b = suppressWarnings(as.integer(a$total)),
          hammer_a_e1 = if (lsfe_h != lsfe_a) lsfe_h else NA,
          pp_a = h$ppE1 %||% NA_integer_, pp_b = a$ppE1 %||% NA_integer_,
          n_reg_ends = 8L, has_linescore = done && any(played),
          stringsAsFactors = FALSE)
        if (done && any(played)) {
          ends[[length(ends) + 1]] <- data.frame(
            match_id = id, end = en[played],
            extra = en[played] > 8,
            pts_a = as.integer(ph[played]), pts_b = as.integer(pa[played]),
            played = TRUE)
        }
      }
    }
  }
  games <- do.call(rbind, games); ends <- do.call(rbind, ends)
  games$pool <- "mixed"
  # concession flag: game finished before end 8 with ends marked X (a "/" last end is a win, not a concession)
  last_end <- tapply(ends$end, ends$match_id, max)
  games$conceded_game <- games$has_linescore & last_end[games$match_id] < 8
  ends$conceded_game <- games$conceded_game[match(ends$match_id, games$match_id)]
  ends <- add_hammer_md(ends, games)
  list(games = games, ends = ends)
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
