# Fit everything from the cleaned tables: player Elo, end model, concession model.
# Used by build.R (the website) and mirrors the steps in Curling.Rmd.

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
       games = games, lineups = lineups, fitted = Sys.time())
}
