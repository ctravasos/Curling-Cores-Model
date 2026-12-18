# Fit everything: individual player Elo across every source, then the end and
# concession models for each format. Used by run.R (the website) and Curling.Rmd.
#
# Ratings are always per person; a team (club team, country, mixed doubles
# pair) is the average of the players in its confirmed line-up.
#   4-player: Grand Slam + World Curling 4-player games, one pool per gender.
#   Mixed doubles: World Curling mixed doubles games, own pool, each player's
#   starting rating seeded from their 4-player rating (doubles is a different
#   game, but good team curlers are usually good doubles curlers).
# Games with no line-up (e.g. World Curling before this season, Olympic mixed
# doubles in the Grand Slam feed) can't be rated per person and are left out of
# the Elo. The PDF result-book history will fill that gap.

# World Curling line-ups -> registry IDs. Drops alternates when 4 others are
# listed (4-player) and empty "-" slots.
wcf_lineups_to_ids <- function(wlu, reg) {
  if (is.null(wlu) || !nrow(wlu)) return(NULL)
  wlu <- wlu[!is.na(wlu$player) & !wlu$player %in% c("-", ""), ]
  wlu$player_id <- unname(reg$wcf_map[wlu$player])
  alt <- wlu$position == "ALTERNATE"
  key <- paste(wlu$match_id, wlu$side)
  n_core <- ave(!alt, key, FUN = sum)
  wlu <- wlu[!(alt & n_core >= 4), ]
  wlu[, c("match_id", "side", "player_id", "player", "position", "role")]
}

# Common columns for stacking games from different sources
GAME_COLS <- c("match_id", "date", "event", "group", "stage", "completed", "team_a_id", "team_b_id",
               "team_a", "team_b", "score_a", "score_b", "hammer_a_e1", "n_reg_ends",
               "has_linescore", "pool", "conceded_game")

fill_scores_from_ends <- function(games, ends) {
  if (is.null(ends) || !nrow(ends)) return(games)
  tot <- aggregate(cbind(pts_a, pts_b) ~ match_id, ends, sum)
  i <- match(games$match_id, tot$match_id)
  miss <- (is.na(games$score_a) | is.na(games$score_b)) & !is.na(i)
  games$score_a[miss] <- tot$pts_a[i[miss]]; games$score_b[miss] <- tot$pts_b[i[miss]]
  games
}

# Results-book (CURLIT PDF) games -> the same shape as World Curling live-API
# games, so both feed the Elo the same way. Line-up slots 4/3/2/1/A/F/M map to
# FOURTH/THIRD/SECOND/LEAD/ALTERNATE/FEMALE/MALE.
SLOT_POS <- c("4" = "FOURTH", "3" = "THIRD", "2" = "SECOND", "1" = "LEAD", A = "ALTERNATE",
              F = "FEMALE", M = "MALE")
curlit_as_wcf <- function(cb, live_games) {
  if (is.null(cb) || is.null(cb$games)) return(NULL)
  g <- cb$games
  # Same event in both sources (this season): keep the live API copy
  if (!is.null(live_games) && nrow(live_games)) {
    dup <- paste(g$date, g$team_a_id, g$team_b_id) %in% paste(live_games$date, live_games$team_a_id, live_games$team_b_id) |
           paste(g$date, g$team_b_id, g$team_a_id) %in% paste(live_games$date, live_games$team_a_id, live_games$team_b_id)
    g <- g[!dup, ]
  }
  g$team_a_id <- ifelse(g$team_a_id == "GBR", "SCO", g$team_a_id)   # Britain plays as Scotland at Worlds
  g$team_b_id <- ifelse(g$team_b_id == "GBR", "SCO", g$team_b_id)
  lu <- cb$lineups[cb$lineups$match_id %in% g$match_id, ]
  lu <- data.frame(match_id = lu$match_id, side = lu$side, team_noc = lu$team_noc, player = lu$player,
                   position = unname(SLOT_POS[lu$slot]), role = lu$role, stringsAsFactors = FALSE)
  list(games = g, ends = cb$ends[cb$ends$match_id %in% g$match_id, ], lineups = lu)
}

# Each player's country (most recent World Curling NOC) and gender (from the
# pool they play in: men / women 4-player, or the F / M slot in mixed doubles).
player_meta <- function(wcf_ids, games_all) {
  x <- merge(wcf_ids, games_all[, c("match_id", "date", "team_a_id", "team_b_id", "pool")], by = "match_id")
  x$noc <- ifelse(x$side == "a", x$team_a_id, x$team_b_id)
  x$gender <- ifelse(x$position == "FEMALE" | x$pool == "women", "W",
              ifelse(x$position == "MALE" | x$pool == "men", "M", NA))
  x <- x[order(x$date, decreasing = TRUE), ]
  latest <- x[!duplicated(x$player_id), ]
  g <- tapply(x$gender, x$player_id, function(v) { v <- v[!is.na(v)]; if (length(v)) names(sort(table(v), decreasing = TRUE))[1] else NA })
  data.frame(player_id = latest$player_id, noc = latest$noc, gender = unname(g[latest$player_id]),
             last_wcf = latest$date, stringsAsFactors = FALSE)
}

# cl: gsoc_clean() output; d: gsoc_parse_all(); wt / wm: wcf_parse_all() for
# 4-player and mixed doubles; wlu: wcf_read_lineups(); cb: curlit_parse_all().
fit_everything <- function(cl, d, wt, wm, wlu, cb = NULL) {
  live_all <- rbind(if (!is.null(wt$games)) wt$games[, c("date", "team_a_id", "team_b_id")],
                    if (!is.null(wm$games)) wm$games[, c("date", "team_a_id", "team_b_id")])
  ca <- curlit_as_wcf(cb, live_all)
  if (!is.null(ca)) {
    wlu <- rbind(wlu, ca$lineups[, names(wlu)])
    ct <- ca$games[ca$games$pool != "mixed", ]; cm <- ca$games[ca$games$pool == "mixed", ]
    cols <- intersect(names(ct), c(GAME_COLS, "time", "session", "sheet", "status"))
    add <- function(w, x) {
      if (!nrow(x)) return(w)
      x$status <- "Match Completed"; x$time <- ""; x$sheet <- ""; x$session <- NA_integer_
      keep <- intersect(names(w$games %||% x), names(x))
      ce <- ca$ends[ca$ends$match_id %in% x$match_id, ]
      ce$conceded_game <- x$conceded_game[match(ce$match_id, x$match_id)]
      ce$hammer_a <- NA
      # hammer by end: blank keeps it in 4-player, passes it in mixed doubles
      ce <- if (all(x$pool == "mixed")) add_hammer_md(ce, x) else add_hammer(ce, x)
      ecols <- if (is.null(w$ends)) names(ce) else intersect(names(w$ends), names(ce))
      list(games = rbind(if (!is.null(w$games)) w$games[, keep], x[, keep]),
           ends = rbind(if (!is.null(w$ends)) w$ends[, ecols], ce[, ecols]))
    }
    wt <- add(wt, ct); wm <- add(wm, cm)
  }
  reg <- build_registry(usable_lineups(d$lineups), wlu)
  wcf_ids <- wcf_lineups_to_ids(wlu, reg)

  # ---------------- 4-player
  gs <- cl$games; gs$conceded_game <- gs$conceded_game %||% NA
  team_games <- gs[, GAME_COLS]
  team_lu <- data.frame(match_id = as.character(cl$lineups$match_id), side = cl$lineups$side,
                        player_id = as.character(cl$lineups$player_id), position = cl$lineups$position)
  team_games$match_id <- as.character(team_games$match_id)
  if (!is.null(wt$games)) {
    wtg <- fill_scores_from_ends(wt$games[wt$games$completed, ], wt$ends)
    wtg <- wtg[!is.na(wtg$score_a) & wtg$match_id %in% wcf_ids$match_id, ]
    team_games <- rbind(team_games, wtg[, GAME_COLS])
    team_lu <- rbind(team_lu, wcf_ids[wcf_ids$match_id %in% wtg$match_id, c("match_id", "side", "player_id", "position")])
  }
  team_lu <- add_slots(team_lu)                       # throwing slot 4..1 for position weights
  elo_t <- lapply(split(team_games, team_games$pool), run_elo, lineups = team_lu)
  ratings_t <- unlist(unname(lapply(elo_t, `[[`, "ratings")))
  n_t       <- unlist(unname(lapply(elo_t, `[[`, "n_games")))
  hist_t    <- do.call(rbind, lapply(elo_t, `[[`, "history"))

  # End + concession models: every 4-player game with a linescore (Grand Slams,
  # 8 ends, and World Curling events, 10 ends). ends_left in the concession model
  # covers both lengths; the matchup level lets stronger fields score differently.
  e_all <- cl$ends; e_all$match_id <- as.character(e_all$match_id)
  if (!is.null(wt$ends)) {
    ecols <- intersect(names(e_all), names(wt$ends))
    e_all <- rbind(e_all[, ecols], wt$ends[wt$ends$match_id %in% team_games$match_id, ecols])
  }
  g_ls <- team_games[team_games$has_linescore %in% TRUE, ]
  e_all <- e_all[e_all$match_id %in% g_ls$match_id, ]
  end_model_t <- fit_end_model(build_end_data(e_all, g_ls, hist_t))
  concede_t <- fit_concede_model(build_concede_data(e_all, g_ls))
  end_model_t <- apply_engine_calibration(end_model_t, concede_t, TRUE, team_games, hist_t)
  g8 <- gs[gs$n_reg_ends == 8, ]

  M <- list(ratings = ratings_t, n_games = n_t, history = hist_t,
            end_model = end_model_t, concede_model = concede_t,
            games = team_games, lineups = team_lu, gsoc_games = gs, gsoc_lineups = cl$lineups,
            fitted = Sys.time(), blank_keeps = TRUE)

  # ---------------- Mixed doubles
  mg <- fill_scores_from_ends(wm$games[wm$games$completed & wm$games$has_linescore, ], wm$ends)
  mg <- mg[!is.na(mg$score_a), ]
  md_lu <- wcf_ids[wcf_ids$match_id %in% mg$match_id, c("match_id", "side", "player_id")]
  rated <- mg[mg$match_id %in% md_lu$match_id, ]
  # Mixed doubles rating = MD_WEIGHT x doubles performance + (1 - MD_WEIGHT) x
  # 4-player rating (user's spec: 4-player counts half as much as doubles, so
  # 2/3 vs 1/3). Doubles performance is an Elo on doubles games only, starting
  # at 1500 (average) for everyone, so a player with no doubles games gets a
  # third of their 4-player edge, not all of it.
  # Mixed doubles: no position weights; smaller new-player boost (tested: better calibrated)
  elo_md <- run_elo(rated, md_lu, k = MD_K_FACTOR, blend = list(other = ratings_t, w = MD_WEIGHT),
                    pos_update = FALSE, prov_c = MD_PROV_C, shrink_k = MD_SHRINK_K)
  perf <- elo_md$ratings
  all_ids <- union(names(ratings_t), names(perf))
  p_all <- setNames(rep(INIT_RATING, length(all_ids)), all_ids); p_all[names(perf)] <- perf
  t_all <- setNames(rep(INIT_RATING, length(all_ids)), all_ids)
  t_all[intersect(all_ids, names(ratings_t))] <- ratings_t[intersect(all_ids, names(ratings_t))]
  blended <- MD_WEIGHT * p_all + (1 - MD_WEIGHT) * t_all
  seed_md <- blended                                # every player's doubles rating (incl. no doubles games)
  elo_m <- list(ratings = blended, n_games = elo_md$n_games, history = elo_md$history)

  # End + concession models use every mixed doubles game with a linescore (they
  # need a rating gap, so games without line-ups get a 0 gap: same as even teams)
  hist_m <- elo_m$history
  no_lu <- mg[!mg$match_id %in% rated$match_id, ]
  if (nrow(no_lu)) hist_m <- rbind(hist_m, data.frame(match_id = no_lu$match_id, date = no_lu$date,
                                  rating_a = INIT_RATING, rating_b = INIT_RATING, exp_a = 0.5,
                                  n_exp_a = 0, n_exp_b = 0))
  me <- wm$ends[wm$ends$match_id %in% mg$match_id, ]
  end_model_m <- fit_end_model(build_end_data(me, mg, hist_m, levels = END_LEVELS_MD))
  concede_m <- fit_concede_model(build_concede_data(me, mg, blank_keeps = FALSE))
  end_model_m <- apply_engine_calibration(end_model_m, concede_m, FALSE, mg, hist_m)

  Mm <- list(ratings = elo_m$ratings, perf = perf, n_games = elo_m$n_games, history = elo_m$history,
             end_model = end_model_m, concede_model = concede_m,
             games = rated, lineups = md_lu, n_linescore_games = nrow(mg),
             fitted = Sys.time(), blank_keeps = FALSE, seed = seed_md, md_weight = MD_WEIGHT)

  # Player country + gender. Grand Slam-only players: gender from their Slam
  # pool; country from Slam teammates who do have one (majority).
  games_all <- rbind(team_games[, c("match_id", "date", "team_a_id", "team_b_id", "pool")],
                     rated[, c("match_id", "date", "team_a_id", "team_b_id", "pool")])
  meta <- player_meta(wcf_ids, games_all)
  gl <- data.frame(match_id = as.character(cl$lineups$match_id), side = cl$lineups$side,
                   player_id = as.character(cl$lineups$player_id))
  gl$pool <- gs$pool[match(gl$match_id, as.character(gs$match_id))]
  slam_gender <- tapply(gl$pool, gl$player_id, function(v) if (mean(v == "women") > 0.5) "W" else "M")
  miss <- setdiff(names(slam_gender), meta$player_id)
  if (length(miss)) meta <- rbind(meta, data.frame(player_id = miss, noc = NA_character_,
                                  gender = unname(slam_gender[miss]), last_wcf = as.Date(NA)))
  meta$gender[is.na(meta$gender)] <- slam_gender[meta$player_id[is.na(meta$gender)]]
  # Country from teammates: most common NOC among their Slam teammates
  key <- paste(gl$match_id, gl$side)
  noc_of <- setNames(meta$noc, meta$player_id)
  for (pid in meta$player_id[is.na(meta$noc)]) {
    mates <- gl$player_id[key %in% key[gl$player_id == pid] & gl$player_id != pid]
    n <- noc_of[mates]; n <- n[!is.na(n)]
    if (length(n) >= 2) { t <- sort(table(n), decreasing = TRUE); if (t[1] / length(n) >= 0.6) meta$noc[meta$player_id == pid] <- names(t)[1] }
  }
  # Last game anywhere (for "active" filtering)
  last_any <- tapply(c(as.character(team_games$date[match(team_lu$match_id, team_games$match_id)]),
                       as.character(rated$date[match(md_lu$match_id, rated$match_id)])),
                     c(team_lu$player_id, md_lu$player_id), max)
  meta$last_game <- as.Date(last_any[meta$player_id])

  M$slot_map <- latest_slots(team_lu, team_games)
  list(team = M, mixed = Mm, registry = reg, wcf_lineups = wcf_ids, players = meta, wt = wt, wm = wm)
}

MD_PROV_C <- 0.5; MD_SHRINK_K <- 15
MD_WEIGHT <- 2/3     # mixed doubles rating: 2/3 doubles performance + 1/3 4-player (user spec)

# Back-compat for Curling.Rmd: 4-player from Grand Slam only
fit_all <- function(cl) {
  games <- cl$games; ends <- cl$ends; lineups <- cl$lineups
  elo <- lapply(split(games, games$pool), run_elo, lineups = lineups)
  ratings <- unlist(unname(lapply(elo, `[[`, "ratings")))
  n_games <- unlist(unname(lapply(elo, `[[`, "n_games")))
  history <- do.call(rbind, lapply(elo, `[[`, "history"))
  g8 <- games[games$n_reg_ends == 8, ]
  end_model <- fit_end_model(build_end_data(ends, g8, history))
  concede_model <- fit_concede_model(build_concede_data(ends[ends$match_id %in% g8$match_id, ], games))
  list(ratings = ratings, n_games = n_games, history = history,
       end_model = end_model, concede_model = concede_model,
       games = games, lineups = lineups, fitted = Sys.time(), blank_keeps = TRUE)
}
