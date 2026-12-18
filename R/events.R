# Tournaments for the website: each event + division with all its games (done and
# upcoming), the teams in it, and the playoff format, so the browser can price
# every game and simulate outrights.
#
# Format is inferred from the event's own playoff games:
#   n QF games -> 2*n teams play QFs; n SF games -> 2*n semifinalists
#   qualify = semifinalists + QF games (each QF eliminates one team);
#   byes    = semifinalists - QF games
#   e.g. 2 QF + 2 SF -> 6 qualify, 2 byes; 4 QF + 2 SF -> 8 qualify, 0 byes.
# Pools are read from "Session A/B" style labels (mixed doubles) or Tier groups.

STAGE_MAP <- function(stage) {
  s <- tolower(stage)
  ifelse(grepl("quarter", s), "qf",
  ifelse(grepl("semi", s), "sf",
  ifelse(grepl("bronze", s), "bronze",
  ifelse(grepl("final|gold", s), "f",
  ifelse(grepl("tie", s), "tb",
  ifelse(grepl("qualif|page|playoff", s), "po", "rr"))))))
}

infer_format <- function(stage_codes, n_teams) {
  n_qf <- sum(stage_codes == "qf"); n_sf <- sum(stage_codes == "sf")
  if (n_sf == 0) n_sf <- 2
  semis <- 2 * n_sf
  qualify <- semis + n_qf
  byes <- max(0, semis - n_qf)
  list(qualify = min(qualify, n_teams), byes = byes)
}

# d: gsoc_parse_all(); wt / wm: wcf_parse_all() for 4-player and mixed doubles;
# fits: fit_everything(). Returns a list of events, each list(id, name, division,
# format_key, start, end, status, format, teams = [...], games = [...], seeds).
#
# Line-ups: every game uses its own confirmed line-up when the feed has one. A
# team's event line-up is its most recent confirmed one in the event; before any
# is published (upcoming World Curling events) it's projected:
#   4-player: the Grand Slam team of the skip on the event's teams page
#   mixed doubles: the country's most recent pair
build_events <- function(d, wt, wm, fits, today = Sys.Date(), keep_days = 45) {
  events <- list()
  M_team <- fits$team; M_mixed <- fits$mixed
  gl <- usable_lineups(d$lineups)
  gsoc_lu <- data.frame(match_id = as.character(gl$match_id), side = gl$side,
                        player_id = as.character(gl$player_id))
  wcf_lu <- fits$wcf_lineups[, c("match_id", "side", "player_id")]

  # ---------------- Grand Slam (4-player): one event per series x division
  g <- d$games
  g <- g[!g$event %in% EXCLUDE_EVENTS & !grepl("doubles|^Group|^$", g$group, ignore.case = TRUE) &
         !is.na(g$date) & g$group != "", ]
  # Only Slam-style events where line-ups are real (not the championships' "Player 1" placeholders)
  lu_ok <- gl[gl$match_id %in% g$match_id, ]
  # Some events split round robin and playoffs across two series names in the
  # same week (e.g. "GSOC Masters" + "P&H Masters"). Join series that share a
  # parent and overlap in time; name the event after its round-robin series.
  g$event <- merge_split_events(g)
  key <- paste(g$event, g$group, sep = " | ")
  for (k in unique(key)) {
    eg <- g[key == k, ]
    if (max(eg$date) < today - keep_days) next            # old event: skip
    if (!any(eg$match_id %in% lu_ok$match_id)) next        # no real line-ups (e.g. Olympics in this feed)
    eg$match_id <- as.character(eg$match_id)
    events[[length(events) + 1]] <- event_from_games(eg, gsoc_lu, M_team, "team",
      division = sub(" Tier ", " · Tier ", eg$group[1]), today = today)
  }

  # ---------------- World Curling 4-player: one event per competition x division
  if (!is.null(wt$games)) {
    proj <- project_team_lineups(fits, wt)
    wkey <- paste(wt$games$event, wt$games$group, sep = " | ")
    for (k in unique(wkey)) {
      eg <- wt$games[wkey == k, ]
      if (max(eg$date, na.rm = TRUE) < today - keep_days) next
      events[[length(events) + 1]] <- event_from_games(eg, wcf_lu, M_team, "team",
        division = eg$group[1], today = today, projected = proj)
    }
  }

  # ---------------- Mixed doubles (World Curling): one event per competition
  mg <- wm$games
  proj_md <- project_md_lineups(fits, wm)
  for (ev in unique(mg$event)) {
    eg <- mg[mg$event == ev, ]
    if (max(eg$date, na.rm = TRUE) < today - keep_days) next
    events[[length(events) + 1]] <- event_from_games(eg, wcf_lu, M_mixed, "mixed",
      division = "Mixed Doubles", today = today, projected = proj_md)
  }
  Filter(Negate(is.null), events)
}

# Until a country's line-up is confirmed for an event, assume it sends its
# strongest group: the four highest-rated active players of that country and
# gender (4-player), or its best woman + best man (mixed doubles).
# "Active" = played within ACTIVE_DAYS of the event.
ACTIVE_DAYS <- 400   # ~ one season + an off-season: who is actually competing now

best_four <- function(meta, ratings, noc, gender, before, n = 4) {
  p <- meta[!is.na(meta$noc) & meta$noc == noc & !is.na(meta$gender) & meta$gender == gender &
            !is.na(meta$last_game) & meta$last_game >= before - ACTIVE_DAYS, ]
  if (!nrow(p)) return(character(0))
  r <- ratings[p$player_id]; r[is.na(r)] <- INIT_RATING
  head(p$player_id[order(-r)], n)
}

project_team_lineups <- function(fits, wt) {
  out <- list()
  if (is.null(wt$games)) return(out)
  for (k in unique(paste(wt$games$event, wt$games$group, sep = "|"))) {
    eg <- wt$games[paste(wt$games$event, wt$games$group, sep = "|") == k, ]
    gender <- if (tolower(eg$group[1]) == "women") "W" else "M"
    start <- min(eg$date, na.rm = TRUE)
    for (noc in unique(c(eg$team_a_id, eg$team_b_id))) {
      ids <- best_four(fits$players, fits$team$ratings, noc, gender, start)
      if (length(ids)) out[[paste(eg$event[1], tolower(eg$group[1]), noc, sep = "|")]] <- ids
    }
  }
  out
}

project_md_lineups <- function(fits, wm) {
  out <- list()
  if (is.null(wm$games)) return(out)
  # mixed doubles rating where they have one, else their 4-player rating (the seed)
  r <- fits$mixed$seed; r[names(fits$mixed$ratings)] <- fits$mixed$ratings
  for (ev in unique(wm$games$event)) {
    eg <- wm$games[wm$games$event == ev, ]
    start <- min(eg$date, na.rm = TRUE)
    for (noc in unique(c(eg$team_a_id, eg$team_b_id))) {
      ids <- c(best_four(fits$players, r, noc, "W", start, 1), best_four(fits$players, r, noc, "M", start, 1))
      if (length(ids) == 2) out[[paste(ev, noc, sep = "|")]] <- ids
    }
  }
  out
}

merge_split_events <- function(g) {
  ev <- g$event
  for (p in unique(na.omit(g$parent))) {
    ser <- unique(g$event[!is.na(g$parent) & g$parent == p])
    if (length(ser) < 2) next
    rng <- t(sapply(ser, function(s) range(g$date[g$event == s])))
    for (i in seq_along(ser)) for (j in seq_along(ser)) if (i < j) {
      overlap <- rng[i, 1] <= rng[j, 2] + 1 && rng[j, 1] <= rng[i, 2] + 1
      if (!overlap) next
      rr_i <- sum(g$event == ser[i] & grepl("round robin", g$stage, TRUE))
      rr_j <- sum(g$event == ser[j] & grepl("round robin", g$stage, TRUE))
      main <- if (rr_i >= rr_j) ser[i] else ser[j]
      ev[g$event %in% c(ser[i], ser[j])] <- main
    }
  }
  ev
}

event_from_games <- function(eg, lineups, M, fmt_key, division, today, projected = NULL) {
  eg <- eg[order(eg$date, eg$match_id), ]
  eg$code <- STAGE_MAP(eg$stage)
  is_tbd <- function(x) grepl("^TBD|: TBD|^Winner|^Loser", x)

  # Teams = everyone in the round robin (playoff slots are TBD until known)
  rr <- eg[eg$code == "rr" & !is_tbd(eg$team_a) & !is_tbd(eg$team_b), ]
  if (!nrow(rr)) return(NULL)
  team_ids <- unique(c(rr$team_a_id, rr$team_b_id))
  name_of <- setNames(c(rr$team_a, rr$team_b), c(rr$team_a_id, rr$team_b_id))

  # Line-up for each team: its latest confirmed line-up in this event, else projected
  lu_ev <- lineups[lineups$match_id %in% eg$match_id, ]
  side_of <- function(gid, tid) if (eg$team_a_id[match(gid, eg$match_id)] == tid) "a" else "b"
  lineup_of <- function(tid) {
    gid <- eg$match_id[eg$team_a_id == tid | eg$team_b_id == tid]
    gid <- rev(gid[order(eg$date[match(gid, eg$match_id)])])
    for (x in gid) {
      p <- lu_ev$player_id[lu_ev$match_id == x & lu_ev$side == side_of(x, tid)]
      if (length(p)) return(list(ids = as.character(p), projected = FALSE))
    }
    pk <- if (fmt_key == "mixed") paste(eg$event[1], tid, sep = "|") else paste(eg$event[1], tolower(eg$group[1]), tid, sep = "|")
    p <- projected[[pk]]
    if (length(p)) return(list(ids = as.character(p), projected = TRUE))
    list(ids = character(0), projected = FALSE)
  }
  # Team rating = mean of the line-up. Mixed doubles players with no doubles
  # games use their 4-player rating (the seed). No line-up known at all: a
  # below-average default (teams we know nothing about are mostly weaker).
  rating_of <- function(lu) {
    if (!length(lu)) return(INIT_RATING - 100)
    if (fmt_key == "mixed") {
      r <- M$ratings[lu]; s <- M$seed[lu]
      r[is.na(r)] <- s[is.na(r)]; r[is.na(r)] <- INIT_RATING
      return(team_rating(lu, setNames(r, lu), n_games = M$n_games, pos_w = c(1, 1, 1, 1), shrink_k = MD_SHRINK_K))
    }
    team_rating(lu, M$ratings, n_games = M$n_games, ordered = TRUE)
  }
  ord <- function(ids) if (fmt_key == "mixed" || is.null(M$slot_map)) as.character(ids) else order_lineup(ids, M$slot_map)

  # Pools: mixed doubles session names "Session A1"/"B1" etc. Each team only plays its pool.
  pool_of <- setNames(rep("all", length(team_ids)), team_ids)
  sess_pool <- sub(".*Session ([A-Z])[0-9]+.*", "\\1", rr$stage)
  if (all(grepl("Session [A-Z][0-9]+", rr$stage)) && length(unique(sess_pool)) > 1) {
    for (i in seq_len(nrow(rr))) { pool_of[rr$team_a_id[i]] <- sess_pool[i]; pool_of[rr$team_b_id[i]] <- sess_pool[i] }
  }

  fmt <- infer_format(eg$code, length(team_ids))
  n_pools <- length(unique(pool_of))
  if (n_pools > 1) {
    # World Curling pool format (e.g. mixed doubles worlds): top 3 per pool, pool
    # winners get byes to the semis, 2nd/3rd cross over in qualification games.
    fmt <- list(qualify = 3L * n_pools, byes = n_pools)
  } else if (!any(eg$code %in% c("qf", "sf", "f"))) {
    # Playoffs not scheduled yet: Slam default (6 qualify, top 2 byes), 8 for 16+ teams
    fmt <- if (length(team_ids) >= 16) list(qualify = 8L, byes = 0L) else list(qualify = 6L, byes = 2L)
  }

  teams <- lapply(team_ids, function(tid) {
    lu <- lineup_of(tid)
    list(id = as.character(tid), name = unname(name_of[as.character(tid)]),
         rating = round(rating_of(ord(lu$ids)), 1), lineup = I(ord(lu$ids)), projected = lu$projected,
         group = unname(pool_of[as.character(tid)]))
  })
  team_by_id <- setNames(teams, vapply(teams, function(t) t$id, ""))

  games <- lapply(seq_len(nrow(eg)), function(i) {
    x <- eg[i, ]
    tbd <- is_tbd(x$team_a) || is_tbd(x$team_b)
    done <- isTRUE(x$completed) && !is.na(x$score_a) && !is.na(x$score_b)
    lu_a <- lu_b <- character(0)
    if (!tbd) {
      lu <- lu_ev[lu_ev$match_id == x$match_id, ]
      lu_a <- ord(lu$player_id[lu$side == "a"]); lu_b <- ord(lu$player_id[lu$side == "b"])
      # No line-up for this game yet: use the team's event line-up
      if (!length(lu_a)) lu_a <- team_by_id[[as.character(x$team_a_id)]]$lineup %||% character(0)
      if (!length(lu_b)) lu_b <- team_by_id[[as.character(x$team_b_id)]]$lineup %||% character(0)
    }
    list(id = as.character(x$match_id), date = format(x$date), time = x$time %||% "",
         stage = x$stage, code = x$code, draw = x$draw %||% "", sheet = x$sheet %||% "",
         status = x$status, done = done, tbd = tbd,
         a = list(id = as.character(x$team_a_id), name = x$team_a, lineup = I(as.character(lu_a))),
         b = list(id = as.character(x$team_b_id), name = x$team_b, lineup = I(as.character(lu_b))),
         score = if (done) c(x$score_a, x$score_b) else NULL,
         hammer_a = if (is.na(x$hammer_a_e1)) NULL else x$hammer_a_e1,
         winner = if (done && x$score_a != x$score_b)
                    as.character(if (x$score_a > x$score_b) x$team_a_id else x$team_b_id) else NULL)
  })

  start <- min(eg$date); end <- max(eg$date)
  # A stale "In Progress" record can linger after an event ends: >2 days past = final
  status <- if (all(eg$completed) || end < today - 2) "final" else if (any(eg$completed)) "live" else "upcoming"

  # Seeds: once the playoff slots are filled in, use the real qualifiers so the
  # outrights don't re-rank the round robin. Bye teams (first seen in a SF) come
  # first, then QF teams; within each, by round-robin wins.
  seeds <- NULL
  po <- eg[eg$code %in% c("qf", "sf", "f") &
           !vapply(seq_len(nrow(eg)), function(i) is_tbd(eg$team_a[i]) || is_tbd(eg$team_b[i]), TRUE), ]
  if (nrow(po)) {
    rr_done <- rr[rr$completed & !is.na(rr$score_a), ]
    w <- table(factor(ifelse(rr_done$score_a > rr_done$score_b, rr_done$team_a_id, rr_done$team_b_id),
                      levels = team_ids))
    qf_t <- unique(c(po$team_a_id[po$code == "qf"], po$team_b_id[po$code == "qf"]))
    sf_t <- unique(c(po$team_a_id[po$code == "sf"], po$team_b_id[po$code == "sf"]))
    bye_t <- setdiff(sf_t, qf_t)
    by_w <- function(x) x[order(-as.numeric(w[as.character(x)]))]
    s <- as.character(c(by_w(bye_t), by_w(qf_t)))
    if (length(s) >= fmt$qualify) seeds <- s
  }

  list(id = gsub("[^a-z0-9]+", "-", tolower(paste(eg$event[1], division))),
       name = eg$event[1], division = division, format_key = fmt_key,
       # Regulation ends: 8 for Slams and mixed doubles, 10 for World Curling 4-player
       ends = as.integer(names(sort(table(eg$n_reg_ends), decreasing = TRUE))[1] %||% 8L),
       start = format(start), end = format(end), status = status,
       format = fmt, teams = teams, games = games, seeds = seeds)
}
