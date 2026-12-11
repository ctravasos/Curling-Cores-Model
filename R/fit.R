# Fit everything from the cleaned tables: player Elo, end model, concession model.
# Used by run.R (the website) and mirrors the steps in Curling.Rmd.

# 4-player (Grand Slam): player-level Elo
fit_all <- function(cl) {
  games <- cl$games; ends <- cl$ends; lineups <- cl$lineups

  elo <- lapply(split(games, games$pool), run_elo, lineups = lineups)
  ratings <- unlist(unname(lapply(elo, `[[`, "ratings")))
  n_games <- unlist(unname(lapply(elo, `[[`, "n_games")))
  history <- do.call(rbind, lapply(elo, `[[`, "history"))

  g8 <- games[games$n_reg_ends == 8, ]
  end_data <- build_end_data(ends, g8, history)
  end_model <- fit_end_model(end_data)

  cd <- build_concede_data(ends[ends$match_id %in% g8$match_id, ], games)
  concede_model <- fit_concede_model(cd)

  list(ratings = ratings, n_games = n_games, history = history,
       end_model = end_model, concede_model = concede_model,
       games = games, lineups = lineups, fitted = Sys.time(), blank_keeps = TRUE)
}

# Mixed doubles (World Curling): no athlete names in the feed, so each country
# pair is one "player" in the Elo, keyed by NOC.
fit_mixed <- function(md) {
  games <- md$games[md$games$completed & md$games$has_linescore, ]
  # Score from the ends when the total is missing
  tot <- aggregate(cbind(pts_a, pts_b) ~ match_id, md$ends, sum)
  i <- match(games$match_id, tot$match_id)
  miss <- is.na(games$score_a) | is.na(games$score_b)
  games$score_a[miss] <- tot$pts_a[i[miss]]; games$score_b[miss] <- tot$pts_b[i[miss]]
  games <- games[!is.na(games$score_a), ]

  pseudo_lu <- rbind(
    data.frame(match_id = games$match_id, side = "a", player_id = games$team_a_id),
    data.frame(match_id = games$match_id, side = "b", player_id = games$team_b_id))
  elo <- run_elo(games, pseudo_lu)

  ends <- md$ends[md$ends$match_id %in% games$match_id, ]
  end_data <- build_end_data(ends, games, elo$history, levels = END_LEVELS_MD)
  end_model <- fit_end_model(end_data)

  cd <- build_concede_data(ends, games, blank_keeps = FALSE)
  concede_model <- fit_concede_model(cd)

  list(ratings = elo$ratings, n_games = elo$n_games, history = elo$history,
       end_model = end_model, concede_model = concede_model,
       games = games, fitted = Sys.time(), blank_keeps = FALSE,
       names = setNames(c(games$team_a, games$team_b), c(games$team_a_id, games$team_b_id)))
}
