# price_game(): the main user-facing function.
#
# Pregame:  price_game("Gushue", "Mouat")                      # hammer unknown -> 50/50 blend
#           price_game("Gushue", "Mouat", hammer = "Gushue")
# Live:     price_game("Gushue", "Mouat", end = 6, score_a = 3, score_b = 2, hammer = "Mouat")
#
# Teams are looked up by name in the most recent line-up on file, or you can
# pass player IDs directly with players_a / players_b (e.g. when there's a substitute).

source("R/engine.R")
source("R/ratings.R")
source("R/models.R")

load_model <- function(path = "data/processed/model.rds") {
  readRDS(path)
}

# Most recent line-up (player IDs) for a team name, matched case-insensitively.
latest_lineup <- function(team, M) {
  g <- M$games[tolower(M$games$team_a) == tolower(team) | tolower(M$games$team_b) == tolower(team), ]
  if (!nrow(g)) stop("No games found for team '", team, "'. Check spelling, or see list_teams().")
  g <- g[order(g$date, g$match_id, decreasing = TRUE), ][1, ]
  side <- if (tolower(g$team_a) == tolower(team)) "a" else "b"
  lu <- M$lineups[M$lineups$match_id == g$match_id & M$lineups$side == side, ]
  lu$player_id[!isTRUE(lu$is_substitute) | is.na(lu$is_substitute)]
}

list_teams <- function(M = MODEL, since = Sys.Date() - 365) {
  g <- M$games[M$games$date >= since, ]
  sort(unique(c(g$team_a, g$team_b)))
}

price_game <- function(team_a, team_b, end = 1, score_a = 0, score_b = 0,
                       hammer = NA, ends_total = 8,
                       players_a = NULL, players_b = NULL,
                       M = MODEL, print = TRUE) {
  pa <- players_a %||% latest_lineup(team_a, M)
  pb <- players_b %||% latest_lineup(team_b, M)
  ra <- team_rating(pa, M$ratings)
  rb <- team_rating(pb, M$ratings)

  lvl <- (ra + rb) / 2 - INIT_RATING
  dist_a <- make_end_dist(M$end_model, ra - rb, lvl)   # when A has hammer
  dist_b <- make_end_dist(M$end_model, rb - ra, lvl)   # when B has hammer
  conc   <- make_concede_fn(M$concede_model)

  run <- function(h_a) simulate_final(ends_total,
           list(end = end, a = score_a, b = score_b, hammer_a = h_a),
           dist_a, dist_b, concede = conc)

  if (is.na(hammer)) {
    final <- 0.5 * run(TRUE) + 0.5 * run(FALSE)   # hammer not yet decided
    hdesc <- "hammer TBD (50/50)"
  } else {
    h_a <- tolower(hammer) == tolower(team_a)
    final <- run(h_a)
    hdesc <- paste(if (h_a) team_a else team_b, "has hammer")
  }

  pr <- price_from_final(final, team_a, team_b)
  pr$ratings <- c(ra, rb)
  if (print) {
    cat(sprintf("\n%s (%.0f) vs %s (%.0f)\n", team_a, ra, team_b, rb))
    cat(sprintf("%s  |  Score %d-%d  |  %s\n",
                if (end == 1 && score_a == 0 && score_b == 0) "Pregame" else paste("Before end", end),
                score_a, score_b, hdesc))
    print_price(pr, team_a)
  }
  invisible(pr)
}
