# Export everything the website needs into one JSON file.
# The browser re-runs the pricing engine (site/static/js/engine.js), so the file
# only holds the small fitted pieces, not prices:
#   - per format (4-player "team", "mixed" doubles): end model coefficients,
#     concession lookup table, hammer rule
#   - player ratings + team list (4-player), country ratings (mixed doubles)
#   - events: every recent / current / upcoming tournament with its games and format

library(jsonlite)

model_json <- function(M) {
  cf <- coef(M$end_model)
  lv <- M$end_model$levels_all %||% END_LEVELS
  coef_list <- lapply(rownames(cf), function(l) unname(cf[l, c("(Intercept)", "edge100")]))
  names(coef_list) <- rownames(cf)
  # Levels without coefficients: the multinom baseline (first level) gets 0.
  baseline <- setdiff(lv, rownames(cf))
  tab <- concede_table(M$concede_model)
  list(levels = lv, baseline = baseline[1], coef = coef_list,
       concede = list(min_end = M$concede_model$min_end,
                      min_deficit = M$concede_model$min_deficit,
                      tab = lapply(1:2, function(h) lapply(1:dim(tab)[2], function(l) round(tab[, l, h], 6)))),
       ends_total = 8L, init_rating = INIT_RATING, max_score = MAX_SCORE,
       blank_keeps = isTRUE(M$blank_keeps), n_games = nrow(M$games),
       data_through = format(max(M$games$date, na.rm = TRUE)))
}

# 4-player teams list (Ratings page + "Price a game" pickers)
team_list <- function(M, today) {
  g <- M$games[order(M$games$date, M$games$match_id), ]
  long <- rbind(
    data.frame(match_id = g$match_id, date = g$date, pool = g$pool, side = "a",
               team_id = g$team_a_id, team = g$team_a, won = g$score_a > g$score_b),
    data.frame(match_id = g$match_id, date = g$date, pool = g$pool, side = "b",
               team_id = g$team_b_id, team = g$team_b, won = g$score_b > g$score_a))
  long <- long[order(long$date, long$match_id), ]
  last <- long[!duplicated(long$team_id, fromLast = TRUE), ]

  # Teams get a new ID when they rebrand (e.g. Tabata -> Nihira). Drop a team
  # if a team that played more recently shares 3+ of its players.
  lu_of <- function(t) M$lineups$player_id[M$lineups$match_id == t$match_id & M$lineups$side == t$side]
  last <- last[order(last$date, last$match_id, decreasing = TRUE), ]
  keep <- logical(nrow(last)); seen <- list()
  for (i in seq_len(nrow(last))) {
    p <- lu_of(last[i, ])
    keep[i] <- !any(vapply(seen, function(s) sum(p %in% s) >= 3, logical(1)))
    if (keep[i]) seen[[length(seen) + 1]] <- p
  }
  last <- last[keep, ]

  yr <- long[long$date >= today - 365, ]
  lapply(seq_len(nrow(last)), function(i) {
    t <- last[i, ]
    lu <- lu_of(t)
    rec <- yr[yr$team_id == t$team_id, ]
    list(id = as.character(t$team_id), name = t$team, pool = t$pool,
         rating = round(team_rating(lu, M$ratings), 1),
         lineup = lu, w = sum(rec$won), l = sum(!rec$won), last_game = format(t$date))
  })
}

# Mixed doubles: one entry per country pair
mixed_list <- function(Mm, today) {
  g <- Mm$games
  ids <- names(Mm$ratings)
  yr <- g[g$date >= today - 365, ]
  lapply(ids, function(id) {
    w <- sum((yr$team_a_id == id & yr$score_a > yr$score_b) | (yr$team_b_id == id & yr$score_b > yr$score_a))
    n <- sum(yr$team_a_id == id | yr$team_b_id == id)
    last <- max(g$date[g$team_a_id == id | g$team_b_id == id])
    list(id = id, name = unname(Mm$names[id]), pool = "mixed",
         rating = round(unname(Mm$ratings[id]), 1), lineup = list(),
         w = w, l = n - w, last_game = format(last))
  })
}

export_site_data <- function(M, Mm, d, md, path = "site/data/model.json", today = Sys.Date()) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)

  events <- build_events(d, md, M, Mm, today = today)

  # Players referenced anywhere (team line-ups + event line-ups)
  teams <- c(team_list(M, today), mixed_list(Mm, today))
  ids <- unique(c(unlist(lapply(teams, `[[`, "lineup")),
                  unlist(lapply(events, function(e) lapply(e$teams, `[[`, "lineup")))))
  all_lu <- d$lineups[, c("player_id", "player", "position")]
  all_lu <- all_lu[!duplicated(all_lu$player_id, fromLast = TRUE), ]
  players <- lapply(ids, function(id) {
    r <- M$ratings[as.character(id)]
    ng <- M$n_games[as.character(id)]
    list(name = all_lu$player[all_lu$player_id == id][1],
         position = all_lu$position[all_lu$player_id == id][1],
         rating = round(if (is.na(r)) INIT_RATING else r, 1),
         games = unname(if (is.na(ng)) 0L else ng))
  })
  names(players) <- as.character(ids)

  out <- list(
    updated = format(Sys.time(), "%Y-%m-%d %H:%M %Z"),
    models = list(team = model_json(M), mixed = model_json(Mm)),
    players = players, teams = teams, events = events)
  write_json(out, path, auto_unbox = TRUE, digits = NA, null = "null")
  invisible(path)
}
