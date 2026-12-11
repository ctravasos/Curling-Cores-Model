# Export everything the website needs into one JSON file.
# The browser re-runs the pricing engine (site/static/js/engine.js), so the file
# only holds the small fitted pieces, not prices:
#   - end model coefficients (multinomial logit on rating edge)
#   - concession lookup table
#   - player ratings, current team line-ups, upcoming games

library(jsonlite)

export_site_data <- function(M, d, path = "site/data/model.json", today = Sys.Date()) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)

  # --- end model: P(level) = softmax(a + b * edge/100), baseline level = 0
  cf <- coef(M$end_model)
  coef_list <- lapply(rownames(cf), function(l) unname(cf[l, c("(Intercept)", "edge100")]))
  names(coef_list) <- rownames(cf)
  baseline <- setdiff(END_LEVELS, rownames(cf))

  # --- concession table, nested as tab[hammer][ends_left][deficit]
  tab <- concede_table(M$concede_model)
  tab_list <- lapply(1:2, function(h) lapply(1:dim(tab)[2], function(l) round(tab[, l, h], 6)))

  # --- teams: latest line-up per team ID, rating = mean of that line-up
  g <- M$games[order(M$games$date, M$games$match_id), ]
  long <- rbind(
    data.frame(match_id = g$match_id, date = g$date, pool = g$pool, side = "a",
               team_id = g$team_a_id, team = g$team_a, won = g$score_a > g$score_b),
    data.frame(match_id = g$match_id, date = g$date, pool = g$pool, side = "b",
               team_id = g$team_b_id, team = g$team_b, won = g$score_b > g$score_a))
  long <- long[order(long$date, long$match_id), ]
  last <- long[!duplicated(long$team_id, fromLast = TRUE), ]

  # Teams get a new ID when they rebrand (e.g. Tirinzoni -> Paetz). Drop a team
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

  rating_of <- function(ids) {
    r <- M$ratings[as.character(ids)]; r[is.na(r)] <- INIT_RATING; mean(r)
  }
  yr <- long[long$date >= today - 365, ]
  teams <- lapply(seq_len(nrow(last)), function(i) {
    t <- last[i, ]
    lu <- M$lineups[M$lineups$match_id == t$match_id & M$lineups$side == t$side, ]
    rec <- yr[yr$team_id == t$team_id, ]
    list(id = t$team_id, name = t$team, pool = t$pool,
         rating = round(rating_of(lu$player_id), 1),
         lineup = lu$player_id, w = sum(rec$won), l = sum(!rec$won),
         last_game = format(t$date))
  })

  # --- upcoming / in-progress games with usable line-ups
  up <- d$games[!d$games$completed & !is.na(d$games$date) & d$games$date >= today - 1 &
                !d$games$event %in% EXCLUDE_EVENTS &
                !grepl("doubles", d$games$group, ignore.case = TRUE), ]
  up_lu <- usable_lineups(d$lineups[d$lineups$match_id %in% up$match_id, ])
  up <- up[up$match_id %in% up_lu$match_id, ]
  up <- up[order(up$date, up$match_id), ]
  raw_meta <- lapply(up$match_id, function(id) {
    m <- fromJSON(file.path(RAW_DIR, sprintf("%d.json", id)))$match_detail
    list(time = m$start_time_local %||% "", tz = m$gmtoffset %||% "",
         draw = m$match_draw %||% "", sheet = m$venue$sheet %||% "")
  })
  upcoming <- lapply(seq_len(nrow(up)), function(i) {
    x <- up[i, ]; lu <- up_lu[up_lu$match_id == x$match_id, ]
    c(list(id = x$match_id, date = format(x$date), event = x$event, stage = x$stage,
           status = x$status,
           pool = if (grepl("^Women", x$group, ignore.case = TRUE)) "women" else "men",
           hammer_a = if (is.na(x$hammer_a_e1)) NULL else x$hammer_a_e1,
           a = list(team_id = x$team_a_id, name = x$team_a, lineup = lu$player_id[lu$side == "a"]),
           b = list(team_id = x$team_b_id, name = x$team_b, lineup = lu$player_id[lu$side == "b"])),
      raw_meta[[i]])
  })

  # --- players: everyone in a team line-up or upcoming game
  ids <- unique(c(unlist(lapply(teams, `[[`, "lineup")), up_lu$player_id))
  all_lu <- rbind(M$lineups[, c("player_id", "player", "position")],
                  up_lu[, c("player_id", "player", "position")])
  all_lu <- all_lu[!duplicated(all_lu$player_id, fromLast = TRUE), ]
  players <- lapply(ids, function(id) {
    r <- M$ratings[as.character(id)]
    list(name = all_lu$player[all_lu$player_id == id][1],
         position = all_lu$position[all_lu$player_id == id][1],
         rating = round(if (is.na(r)) INIT_RATING else r, 1),
         games = unname(if (is.na(M$n_games[as.character(id)])) 0L else M$n_games[as.character(id)]))
  })
  names(players) <- as.character(ids)

  out <- list(
    updated = format(Sys.time(), "%Y-%m-%d %H:%M %Z"),
    data_through = format(max(M$games$date)),
    n_games = nrow(M$games),
    model = list(levels = END_LEVELS, baseline = baseline, coef = coef_list,
                 concede = list(min_end = M$concede_model$min_end,
                                min_deficit = M$concede_model$min_deficit,
                                tab = tab_list),
                 ends_total = 8L, init_rating = INIT_RATING, max_score = MAX_SCORE),
    players = players, teams = teams, upcoming = upcoming)
  write_json(out, path, auto_unbox = TRUE, digits = NA, null = "null")
  invisible(path)
}
