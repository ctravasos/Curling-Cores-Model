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

# cl: gsoc_clean() output; d: gsoc_parse_all(); wt / wm: wcf_parse_all() for
# 4-player and mixed doubles; wlu: wcf_read_lineups().
fit_everything <- function(cl, d, wt, wm, wlu) {
  reg <- build_registry(usable_lineups(d$lineups), wlu)
  wcf_ids <- wcf_lineups_to_ids(wlu, reg)

  # ---------------- 4-player
  gs <- cl$games; gs$conceded_game <- gs$conceded_game %||% NA
  team_games <- gs[, GAME_COLS]
  team_lu <- data.frame(match_id = as.character(cl$lineups$match_id), side = cl$lineups$side,
                        player_id = as.character(cl$lineups$player_id))
  team_games$match_id <- as.character(team_games$match_id)
  if (!is.null(wt$games)) {
    wtg <- fill_scores_from_ends(wt$games[wt$games$completed, ], wt$ends)
    wtg <- wtg[!is.na(wtg$score_a) & wtg$match_id %in% wcf_ids$match_id, ]
    team_games <- rbind(team_games, wtg[, GAME_COLS])
    team_lu <- rbind(team_lu, wcf_ids[wcf_ids$match_id %in% wtg$match_id, c("match_id", "side", "player_id")])
  }
  elo_t <- lapply(split(team_games, team_games$pool), run_elo, lineups = team_lu)
  ratings_t <- unlist(unname(lapply(elo_t, `[[`, "ratings")))
  n_t       <- unlist(unname(lapply(elo_t, `[[`, "n_games")))
  hist_t    <- do.call(rbind, lapply(elo_t, `[[`, "history"))

  # End + concession models: 8-end Grand Slam games (largest, cleanest sample)
  g8 <- gs[gs$n_reg_ends == 8, ]; g8$match_id <- as.character(g8$match_id)
  e8 <- cl$ends; e8$match_id <- as.character(e8$match_id)
  end_model_t <- fit_end_model(build_end_data(e8, g8, hist_t))
  concede_t <- fit_concede_model(build_concede_data(e8[e8$match_id %in% g8$match_id, ], g8))

  M <- list(ratings = ratings_t, n_games = n_t, history = hist_t,
            end_model = end_model_t, concede_model = concede_t,
            games = team_games, lineups = team_lu, gsoc_games = gs, gsoc_lineups = cl$lineups,
            fitted = Sys.time(), blank_keeps = TRUE)

  # ---------------- Mixed doubles
  mg <- fill_scores_from_ends(wm$games[wm$games$completed & wm$games$has_linescore, ], wm$ends)
  mg <- mg[!is.na(mg$score_a), ]
  md_lu <- wcf_ids[wcf_ids$match_id %in% mg$match_id, c("match_id", "side", "player_id")]
  rated <- mg[mg$match_id %in% md_lu$match_id, ]
  # Seed each player's doubles rating from their 4-player rating
  elo_m <- run_elo(rated, md_lu, seed = ratings_t)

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

  Mm <- list(ratings = elo_m$ratings, n_games = elo_m$n_games, history = elo_m$history,
             end_model = end_model_m, concede_model = concede_m,
             games = rated, lineups = md_lu, n_linescore_games = nrow(mg),
             fitted = Sys.time(), blank_keeps = FALSE, seed = ratings_t)

  list(team = M, mixed = Mm, registry = reg, wcf_lineups = wcf_ids)
}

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
