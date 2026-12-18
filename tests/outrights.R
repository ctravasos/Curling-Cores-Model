# Outright accuracy on past tournaments, out of sample.
#
# For each completed tournament (4-player: Grand Slams + World Curling events;
# mixed doubles: World Curling) since TEST_FROM, simulate the whole event from
# the start with the website's engine, using ratings as they stood BEFORE the
# event (each team's pregame rating in its first game there, from the
# walk-forward Elo) and end / concession models fit on games before the event's
# season. Then score:
#   - probability given to the actual winner (log score), vs uniform
#   - rank of the actual winner among the model's favourites
#   - playoff qualifiers: Brier score of P(make playoffs) vs who actually did
# Run from the project root: Rscript tests/outrights.R

for (f in c("gsoc", "wcf", "curlit", "players", "engine", "ratings", "models", "fit", "events", "export"))
  source(file.path("R", paste0(f, ".R")))

TEST_FROM <- as.Date(Sys.getenv("OUT_FROM", "2022-09-01"))
inp <- readRDS("data/processed/accuracy_inputs.rds"); fits <- inp$fits; cl <- inp$cl

season_of_date <- function(d) { y <- as.integer(format(d, "%Y")); ifelse(as.integer(format(d, "%m")) >= 9, y, y - 1L) }

# Training models per season (cached from the same logic as tests/accuracy.R)
e4 <- cl$ends; e4$match_id <- as.character(e4$match_id)
if (!is.null(fits$wt$ends)) { ec <- intersect(names(e4), names(fits$wt$ends)); e4 <- rbind(e4[, ec], fits$wt$ends[, ec]) }
tg <- fits$team$games; tg$match_id <- as.character(tg$match_id); h4 <- fits$team$history
mg <- fits$mixed$games; me <- fits$wm$ends; hm <- fits$mixed$history

fit_train <- function(games, ends, hist, blank_keeps, levels = END_LEVELS) {
  g <- games[games$has_linescore %in% TRUE, ]; e <- ends[ends$match_id %in% g$match_id, ]
  em <- fit_end_model(build_end_data(e, g, hist, levels = levels))
  cm <- fit_concede_model(build_concede_data(e, g, blank_keeps = blank_keeps))
  em <- apply_engine_calibration(em, cm, blank_keeps, games, hist, since = as.Date("2021-01-01"))
  list(end_model = em, concede_model = cm, blank_keeps = blank_keeps, games = g)
}

# Tournaments: event x division with a final played
all_games <- rbind(
  transform(tg[, c("match_id", "date", "event", "group", "stage", "team_a_id", "team_b_id", "score_a", "score_b", "n_reg_ends", "pool")], fmt = "team"),
  transform(mg[, c("match_id", "date", "event", "group", "stage", "team_a_id", "team_b_id", "score_a", "score_b", "n_reg_ends", "pool")], fmt = "mixed"))
all_games <- all_games[!is.na(all_games$date) & all_games$date >= TEST_FROM & !is.na(all_games$score_a), ]
all_games$code <- STAGE_MAP(all_games$stage)
all_games$key <- paste(all_games$event, all_games$group, season_of_date(all_games$date), sep = " | ")
hist_all <- rbind(h4[, c("match_id", "rating_a", "rating_b")], hm[, c("match_id", "rating_a", "rating_b")])
hist_all$match_id <- as.character(hist_all$match_id)

models <- list(); tours <- list()
for (k in unique(all_games$key)) {
  eg <- all_games[all_games$key == k, ]; eg <- eg[order(eg$date, eg$match_id), ]
  fin <- eg[eg$code == "f", ]
  rr <- eg[eg$code == "rr", ]
  if (!nrow(fin) || nrow(rr) < 10) next
  winner <- if (fin$score_a[1] > fin$score_b[1]) fin$team_a_id[1] else fin$team_b_id[1]
  teams <- unique(c(rr$team_a_id, rr$team_b_id))
  if (!winner %in% teams || length(teams) < 6) next
  eg <- merge(eg, hist_all, by = "match_id", all.x = TRUE); eg <- eg[order(eg$date, eg$match_id), ]
  rating <- vapply(teams, function(t) {
    i <- which(eg$team_a_id == t | eg$team_b_id == t)[1]
    if (is.na(i) || is.na(eg$rating_a[i])) NA_real_ else if (eg$team_a_id[i] == t) eg$rating_a[i] else eg$rating_b[i]
  }, 0)
  if (any(is.na(rating))) next
  # Playoff field = teams appearing in any playoff game
  po_t <- unique(c(eg$team_a_id[eg$code %in% c("qf", "sf", "f", "po")], eg$team_b_id[eg$code %in% c("qf", "sf", "f", "po")]))
  fmt_ev <- infer_format(eg$code, length(teams))
  s <- season_of_date(min(eg$date)); fk <- eg$fmt[1]; mk <- paste(fk, s, sep = "_")
  if (is.null(models[[mk]])) {
    s0 <- as.Date(sprintf("%d-09-01", s))
    models[[mk]] <- if (fk == "team") model_json(fit_train(tg[tg$date < s0, ], e4, h4, TRUE))
                    else model_json(fit_train(mg[mg$date < s0, ], me[me$match_id %in% mg$match_id, ], hm, FALSE, END_LEVELS_MD))
    message("fitted ", mk)
  }
  # Round-robin schedule only (playoffs are simulated from the bracket)
  sched <- lapply(seq_len(nrow(rr)), function(i) list(a = rr$team_a_id[i], b = rr$team_b_id[i], stage = "rr", winner = NULL))
  tours[[length(tours) + 1]] <- list(key = k, fmt = fk, model = mk, ends = eg$n_reg_ends[1], format = fmt_ev,
    teams = lapply(seq_along(teams), function(i) list(id = teams[i], name = teams[i], rating = unname(rating[i]))),
    games = sched, winner = winner, playoffs = po_t)
}
message(length(tours), " tournaments")
inp_json <- "data/processed/outrights_cases.json"
jsonlite::write_json(list(models = models, tours = tours), inp_json, auto_unbox = TRUE, digits = NA, null = "null")
stopifnot(system2("node", c("tests/outrights.js", shQuote(inp_json), shQuote("data/processed/outrights.json"))) == 0)
