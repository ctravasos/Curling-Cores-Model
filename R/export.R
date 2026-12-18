# Export everything the website needs into one JSON file.
# The browser re-runs the pricing engine (site/static/js/engine.js), so the file
# only holds the small fitted pieces, not prices:
#   - per format (4-player "team", "mixed" doubles): end model coefficients,
#     concession lookup table, hammer rule
#   - players: every person's 4-player and mixed doubles Elo
#   - teams: 4-player club teams (latest line-up) and mixed doubles pairs
#   - events: every recent / current / upcoming tournament, games, format, line-ups

library(jsonlite)

`%|NA|%` <- function(a, b) if (length(a) == 0 || is.na(a)) b else a

model_json <- function(M) {
  cf <- coef(M$end_model)
  lv <- M$end_model$levels_all %||% END_LEVELS
  # Coefficients by term name, per end result: {"-2": {"(Intercept)": .., "edge100": .., "sd": ..}, ...}
  coef_list <- lapply(rownames(cf), function(l) as.list(cf[l, ]))
  names(coef_list) <- rownames(cf)
  baseline <- setdiff(lv, rownames(cf))
  tab <- concede_table(M$concede_model)
  list(levels = lv, baseline = baseline[1], coef = coef_list, edge_scale = M$end_model$edge_scale %||% 1,
       edge_scale10 = M$end_model$edge_scale10 %||% M$end_model$edge_scale %||% 1,
       spread_tau = M$end_model$spread_tau %||% 0,
       margin_shrink = M$end_model$margin_shrink %||% 0, margin_shrink10 = M$end_model$margin_shrink10 %||% 0,
       concede = list(min_end = M$concede_model$min_end,
                      min_deficit = M$concede_model$min_deficit,
                      tab = lapply(1:2, function(h) lapply(1:dim(tab)[2], function(l) round(tab[, l, h], 6)))),
       ends_total = 8L, init_rating = INIT_RATING, max_score = MAX_SCORE,
       blank_keeps = isTRUE(M$blank_keeps), n_games = nrow(M$games),
       # Team rating weights (same as R team_rating): line-up ordered fourth/third/second/lead
       pos_w = if (isTRUE(M$blank_keeps)) POS_W else c(1, 1, 1, 1),
       shrink_k = if (isTRUE(M$blank_keeps)) SHRINK_K else MD_SHRINK_K,
       data_through = format(max(M$games$date, na.rm = TRUE)))
}

# 4-player club teams (Grand Slam team IDs), latest line-up each
team_list <- function(M, today) {
  g <- M$gsoc_games; lus <- M$gsoc_lineups
  g <- g[order(g$date, g$match_id), ]
  long <- rbind(
    data.frame(match_id = g$match_id, date = g$date, pool = g$pool, side = "a",
               team_id = g$team_a_id, team = g$team_a, won = g$score_a > g$score_b),
    data.frame(match_id = g$match_id, date = g$date, pool = g$pool, side = "b",
               team_id = g$team_b_id, team = g$team_b, won = g$score_b > g$score_a))
  long <- long[order(long$date, long$match_id), ]
  last <- long[!duplicated(long$team_id, fromLast = TRUE), ]

  # Teams get a new ID when they rebrand (e.g. Tabata -> Nihira). Drop a team
  # if a team that played more recently shares 3+ of its players.
  lu_of <- function(t) as.character(lus$player_id[lus$match_id == t$match_id & lus$side == t$side])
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
    lu <- order_lineup(lu_of(t), M$slot_map %||% character(0))
    rec <- yr[yr$team_id == t$team_id, ]
    list(id = as.character(t$team_id), name = t$team, pool = t$pool,
         rating = round(team_rating(lu, M$ratings, n_games = M$n_games, ordered = TRUE), 1),
         lineup = I(as.character(lu)), w = sum(rec$won), l = sum(!rec$won), last_game = format(t$date))
  })
}

# Mixed doubles pairs: one entry per distinct (country, pair), latest first.
# Named "Country (Surname / Surname)".
mixed_list <- function(Mm, reg, today) {
  g <- Mm$games; lu <- Mm$lineups
  if (is.null(g) || !nrow(g)) return(list())
  surname <- function(id) { n <- reg$names[id]; ifelse(is.na(n), id, sub(".* ", "", n)) }
  rows <- list()
  for (side in c("a", "b")) {
    x <- lu[lu$side == side, ]
    pairs <- tapply(x$player_id, x$match_id, function(p) paste(sort(p), collapse = "+"))
    gi <- match(names(pairs), g$match_id)
    rows[[side]] <- data.frame(match_id = names(pairs), pair = unname(pairs),
      noc = if (side == "a") g$team_a_id[gi] else g$team_b_id[gi],
      country = if (side == "a") g$team_a[gi] else g$team_b[gi],
      date = g$date[gi],
      won = if (side == "a") g$score_a[gi] > g$score_b[gi] else g$score_b[gi] > g$score_a[gi])
  }
  long <- do.call(rbind, rows); long <- long[order(long$date, decreasing = TRUE), ]
  uniq <- long[!duplicated(long$pair), ]
  lapply(seq_len(nrow(uniq)), function(i) {
    u <- uniq[i, ]; ids <- strsplit(u$pair, "+", fixed = TRUE)[[1]]
    rec <- long[long$pair == u$pair & long$date >= today - 365, ]
    list(id = paste0("md:", u$pair), name = sprintf("%s (%s)", u$country, paste(surname(ids), collapse = " / ")),
         country = u$country, noc = u$noc, pool = "mixed",
         rating = round(team_rating(ids, Mm$ratings, init = INIT_RATING, n_games = Mm$n_games,
                                    pos_w = c(1, 1, 1, 1), shrink_k = MD_SHRINK_K), 1),
         lineup = I(as.character(ids)), w = sum(rec$won), l = sum(!rec$won), last_game = format(u$date))
  })
}

export_site_data <- function(fits, d, wt, wm, path = "site/data/model.json", today = Sys.Date()) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  M <- fits$team; Mm <- fits$mixed; reg <- fits$registry

  events <- build_events(d, wt, wm, fits, today = today)
  teams <- c(team_list(M, today), mixed_list(Mm, reg, today))

  # Players: everyone with a rating in either format (Individuals tab), plus
  # anyone referenced by a team or event. Country / gender from fits$players.
  ids <- unique(c(names(M$ratings), names(Mm$ratings),
                  unlist(lapply(teams, `[[`, "lineup")),
                  unlist(lapply(events, function(e) lapply(e$teams, `[[`, "lineup"))),
                  unlist(lapply(events, function(e) lapply(e$games, function(g) c(g$a$lineup, g$b$lineup))))))
  ids <- as.character(ids[!is.na(ids)])
  pos <- c(setNames(as.character(d$lineups$position), as.character(d$lineups$player_id)),
           setNames(fits$wcf_lineups$position, fits$wcf_lineups$player_id))
  pos <- pos[!duplicated(names(pos), fromLast = TRUE)]
  meta <- fits$players; mi <- match(ids, meta$player_id)
  players <- lapply(seq_along(ids), function(i) {
    id <- ids[i]
    nm <- reg$names[id]; if (is.na(nm)) nm <- id
    list(name = unname(nm), position = unname(pos[id]),
         noc = if (is.na(mi[i])) NULL else meta$noc[mi[i]] %|NA|% NULL,
         gender = if (is.na(mi[i])) NULL else meta$gender[mi[i]] %|NA|% NULL,
         last = if (is.na(mi[i]) || is.na(meta$last_game[mi[i]])) NULL else format(meta$last_game[mi[i]]),
         rating = round(team_rating(id, M$ratings), 1),          # 4-player (1500 if unrated)
         rating_md = round(team_rating(id, Mm$ratings, init = team_rating(id, Mm$seed, init = INIT_RATING)), 1),
         games = unname(M$n_games[id]) %|NA|% 0L, games_md = unname(Mm$n_games[id]) %|NA|% 0L)
  })
  names(players) <- ids

  out <- list(
    updated = format(Sys.time(), "%Y-%m-%d %H:%M %Z"),
    models = list(team = model_json(M), mixed = model_json(Mm)),
    players = players, teams = teams, events = events)
  write_json(out, path, auto_unbox = TRUE, digits = NA, null = "null")
  invisible(path)
}
