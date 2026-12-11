# Grand Slam of Curling (GSOC) data: fetch + parse
#
# Source: https://www.thegrandslamofcurling.com/curling/live/json/{match_id}.json
# Match IDs are sequential from ~Oct 2024. The JSON includes end-by-end scores,
# who had hammer in the first end (lsfe), and line-ups with player IDs.
#
# Quirks found while probing:
#  - Slam games are 8 ends plus an extra end ("EE").
#  - Conceded games show trailing 0-0 ends, so they look the same as blanks.
#    We infer the concession from the score state (see infer_ends_played()).
#  - Olympics/Worlds games in this feed only have totals, stuffed into "EE".
#    Those are flagged no_linescore and kept for ratings only.
#  - Some 2024 games have lsfe FALSE for both teams (hammer unknown).

library(jsonlite)

GSOC_URL <- "https://www.thegrandslamofcurling.com/curling/live/json/%d.json"
RAW_DIR  <- "data/raw/gsoc"

# Download one match's JSON to the raw cache. Returns TRUE if the file exists afterwards.
# Raw files are never re-downloaded unless refresh = TRUE (keeps us polite to the site).
gsoc_download <- function(id, refresh = FALSE, dir = RAW_DIR) {
  f <- file.path(dir, sprintf("%d.json", id))
  if (file.exists(f) && !refresh) return(TRUE)
  txt <- tryCatch(
    suppressWarnings(readLines(sprintf(GSOC_URL, id), warn = FALSE, encoding = "UTF-8")),
    error = function(e) NULL
  )
  if (is.null(txt) || !startsWith(trimws(txt[1]), "{")) return(FALSE)
  writeLines(txt, f, useBytes = TRUE)
  TRUE
}

# Download a range of IDs, skipping files we already have.
gsoc_download_range <- function(ids, pause = 0.3, refresh = FALSE) {
  dir.create(RAW_DIR, recursive = TRUE, showWarnings = FALSE)
  ok <- logical(length(ids))
  for (i in seq_along(ids)) {
    had <- file.exists(file.path(RAW_DIR, sprintf("%d.json", ids[i])))
    ok[i] <- gsoc_download(ids[i], refresh = refresh)
    if (!had || refresh) Sys.sleep(pause)
    if (i %% 100 == 0) message(sprintf("  %d / %d", i, length(ids)))
  }
  invisible(ids[ok])
}

# Incremental update for scheduled rebuilds:
#  1. re-download cached games that weren't finished (upcoming / in progress)
#     and are recent enough to still change
#  2. probe new IDs past the highest cached one until `stop_after` misses in a row
gsoc_update <- function(start_id = 1L, stop_after = 40L, refresh_days = 21, pause = 0.3) {
  dir.create(RAW_DIR, recursive = TRUE, showWarnings = FALSE)
  fs <- list.files(RAW_DIR, pattern = "\\.json$", full.names = TRUE)
  ids <- as.integer(sub("\\.json$", "", basename(fs)))

  stale <- ids[vapply(fs, function(f) {
    m <- tryCatch(fromJSON(f)$match_detail, error = function(e) NULL)
    if (is.null(m)) return(TRUE)
    d <- as.Date(m$matchdate_local, format = "%m/%d/%Y")
    !isTRUE(m$is_completed) && !is.na(d) && d >= Sys.Date() - refresh_days
  }, logical(1))]
  message("Refreshing ", length(stale), " unfinished games")
  for (id in stale) { gsoc_download(id, refresh = TRUE); Sys.sleep(pause) }

  id <- if (length(ids)) max(ids) + 1L else start_id
  misses <- 0L; new <- 0L
  while (misses < stop_after) {
    if (gsoc_download(id)) { misses <- 0L; new <- new + 1L } else misses <- misses + 1L
    id <- id + 1L
    Sys.sleep(pause)
  }
  message("Downloaded ", new, " new games")
  invisible(new)
}

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# Parse one raw match file into a list with $game (1 row), $ends, $lineups.
gsoc_parse <- function(file) {
  x <- fromJSON(file)
  m <- x$match_detail
  t <- x$teams$team
  if (is.null(t) || nrow(t) != 2) return(NULL)

  ends_a <- t$score$ends[[1]]
  ends_b <- t$score$ends[[2]]
  sa <- ends_a$score; sa[is.na(sa)] <- 0L
  sb <- ends_b$score; sb[is.na(sb)] <- 0L
  end_id <- ends_a$id

  reg <- end_id != "EE"
  has_linescore <- sum(sa[reg]) + sum(sb[reg]) > 0

  game <- data.frame(
    match_id      = m$match_id,
    date          = as.Date(m$matchdate_local, format = "%m/%d/%Y"),
    event         = m$series$name %||% NA_character_,
    parent        = m$series$parent_series_name %||% NA_character_,
    group         = m$group %||% NA_character_,
    stage         = m$stage %||% NA_character_,
    draw          = m$match_draw %||% "",
    time          = m$start_time_local %||% "",
    sheet         = m$venue$sheet %||% "",
    status        = m$matchstatus %||% NA_character_,
    completed     = isTRUE(m$is_completed),
    team_a_id     = t$id[1],   team_b_id     = t$id[2],
    team_a        = t$name[1], team_b        = t$name[2],
    score_a       = t$score$total[1], score_b = t$score$total[2],
    # NA when neither or both flagged
    hammer_a_e1   = if (sum(t$lsfe, na.rm = TRUE) == 1) isTRUE(t$lsfe[1]) else NA,
    n_reg_ends    = sum(reg),
    has_linescore = has_linescore,
    stringsAsFactors = FALSE
  )

  ends <- if (has_linescore) data.frame(
    match_id = m$match_id,
    end      = ifelse(end_id == "EE", sum(reg) + 1L, suppressWarnings(as.integer(end_id))),
    extra    = end_id == "EE",
    pts_a    = sa,
    pts_b    = sb
  ) else NULL

  lineups <- do.call(rbind, lapply(1:2, function(k) {
    s <- t$squad[[k]]
    if (is.null(s) || !is.data.frame(s) || nrow(s) == 0) return(NULL)
    data.frame(
      match_id      = m$match_id,
      side          = c("a", "b")[k],
      team_id       = t$id[k],
      player_id     = s$id,
      player        = s$name,
      position      = s$position %||% NA_character_,
      is_substitute = s$is_substitute %||% NA,
      stringsAsFactors = FALSE
    )
  }))

  list(game = game, ends = ends, lineups = lineups)
}

# Parse every cached file and bind into three tables.
gsoc_parse_all <- function(dir = RAW_DIR) {
  files <- list.files(dir, pattern = "\\.json$", full.names = TRUE)
  parsed <- lapply(files, function(f) tryCatch(gsoc_parse(f), error = function(e) NULL))
  parsed <- Filter(Negate(is.null), parsed)
  list(
    games   = do.call(rbind, lapply(parsed, `[[`, "game")),
    ends    = do.call(rbind, lapply(parsed, `[[`, "ends")),
    lineups = do.call(rbind, lapply(parsed, `[[`, "lineups"))
  )
}

# Build clean analysis tables from the raw parse.
# Drops: incomplete games, test/demo events, mixed doubles, placeholder line-ups
# ("Player 1": the Olympics/Worlds/Brier/Scotties in this feed), games without
# a usable line-up for both sides, and alternates from 5-player line-ups.
EXCLUDE_EVENTS <- c("Test Series", "Test Series Website", "Indian Grand Slam of Curling, 2024")

gsoc_clean <- function(d) {
  games <- d$games[d$games$completed & !d$games$event %in% EXCLUDE_EVENTS &
                   !grepl("doubles", d$games$group, ignore.case = TRUE), ]
  lu <- usable_lineups(d$lineups[d$lineups$match_id %in% games$match_id, ])
  games <- games[games$match_id %in% lu$match_id, ]

  games$pool <- ifelse(grepl("^Women", games$group, ignore.case = TRUE), "women", "men")

  ends <- d$ends[d$ends$match_id %in% games$match_id[games$has_linescore], ]
  ends <- infer_ends_played(ends, games)
  ends <- add_hammer(ends, games)
  games <- merge(games, unique(ends[, c("match_id", "conceded_game")]),
                 by = "match_id", all.x = TRUE)
  list(games = games, ends = ends, lineups = lu)
}

# Line-ups that can be rated: drops placeholder players ("Player 1"), drops
# alternates (FIFTH/ALTERNATE) when 4 others remain, and keeps only games where
# both sides have 3+ players.
usable_lineups <- function(lu) {
  lu <- lu[!grepl("^Player [0-9]+$", lu$player), ]
  alt <- lu$position %in% c("FIFTH", "ALTERNATE")
  key <- paste(lu$match_id, lu$side)
  n_core <- ave(!alt, key, FUN = sum)
  lu <- lu[!(alt & n_core >= 4), ]

  key <- paste(lu$match_id, lu$side)
  n <- table(key)
  lu <- lu[key %in% names(n)[n >= 3], ]
  sides <- table(lu$match_id[!duplicated(paste(lu$match_id, lu$side))])
  lu[lu$match_id %in% as.integer(names(sides)[sides == 2]), ]
}

# Work out which ends were actually played, and whether the game was conceded.
#
# Trailing 0-0 ends are ambiguous (blank or never played). Rule:
#  - Find the last end where anyone scored (last_scored).
#  - If the score is tied after last_scored, play continued (tied games
#    aren't conceded), so it's a real blank and we keep going.
#  - Otherwise, any 0-0 ends after last_scored are treated as not played,
#    i.e. a concession after last_scored, unless last_scored is the final
#    regulation end.
# Known limitation: a genuine blank in the last end(s) by a team leading,
# e.g. blanking the 8th to win, gets read as a concession. It's harmless for
# winner/total/margin, since the final score is the same either way.
infer_ends_played <- function(ends, games) {
  out <- lapply(split(ends, ends$match_id), function(e) {
    e <- e[order(e$end), ]
    g <- games[games$match_id == e$match_id[1], ]
    n_reg <- g$n_reg_ends
    scored <- which(e$pts_a + e$pts_b > 0)
    last_scored <- if (length(scored)) max(e$end[scored]) else 0L

    cum_diff <- cumsum(e$pts_a - e$pts_b)
    diff_at_last <- if (last_scored > 0) cum_diff[e$end == last_scored] else 0

    played_through <- if (last_scored >= n_reg) last_scored
                      else if (diff_at_last == 0) n_reg
                      else last_scored
    e$played <- e$end <= played_through & !(e$extra & e$pts_a + e$pts_b == 0)
    e$conceded_game <- played_through < n_reg
    e
  })
  do.call(rbind, out)
}

# Add the hammer holder at the start of each end.
# Rule: the team that scores gives up hammer; a blank keeps hammer with the same team.
add_hammer <- function(ends, games) {
  out <- lapply(split(ends, ends$match_id), function(e) {
    e <- e[order(e$end), ]
    h0 <- games$hammer_a_e1[games$match_id == e$match_id[1]]
    e$hammer_a <- NA
    if (!is.na(h0)) {
      h <- h0
      for (i in seq_len(nrow(e))) {
        e$hammer_a[i] <- h
        if (e$pts_a[i] > 0) h <- FALSE else if (e$pts_b[i] > 0) h <- TRUE
      }
    }
    e
  })
  do.call(rbind, out)
}
