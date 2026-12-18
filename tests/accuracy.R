# Accuracy tests on historical data, out of sample.
#
# Rolling seasons: for each test season the end and concession models are refit
# on games BEFORE that season only, and every game is predicted with its pregame
# rating from the walk-forward Elo (ratings built from earlier games only). Mixed
# doubles uses 4-player ratings frozen at the season start, so no future
# information leaks in through the 1/3 4-player part of the doubles rating.
#
# Scores what the site publishes, each against a simple baseline:
#   moneyline  pregame (hammer unknown 50/50, and hammer known)  vs coin flip, hammer-only, Elo
#   spread     favourite -1.5 / -2.5 cover probability           vs historical cover rate
#   totals     over/under around the usual line                   vs historical over rate
#   full final-margin and total distributions (ranked probability score)
#   live       win probability after every end                   vs the same engine with no ratings
#
# Predictions run in Node with the website's engine (web/static/js/engine.js).
# Run from the project root:   Rscript tests/accuracy.R        (REFIT=1 rebuilds from raw data)
# Output: data/processed/accuracy.json and a printed report.

for (f in c("gsoc", "wcf", "curlit", "players", "engine", "ratings", "models", "fit", "events", "export"))
  source(file.path("R", paste0(f, ".R")))

# Seasons starting Sept 1 of these years. Override: ACC_SEASONS=2022:2026
TEST_SEASONS <- eval(parse(text = Sys.getenv("ACC_SEASONS", "2022:2026")))
season_start <- function(y) as.Date(sprintf("%d-09-01", y))

# ---------------------------------------------------------------- inputs
cache <- "data/processed/accuracy_inputs.rds"
if (file.exists(cache) && !identical(Sys.getenv("REFIT"), "1")) {
  inp <- readRDS(cache)
} else if (file.exists("data/processed/_build_cache.rds") && !identical(Sys.getenv("REFIT"), "1")) {
  b <- readRDS("data/processed/_build_cache.rds")
  inp <- list(cl = gsoc_clean(b$d), fits = b$fits); saveRDS(inp, cache)
} else {
  message("Building inputs from raw data ...")
  d <- gsoc_parse_all(); cl <- gsoc_clean(d)
  wt <- wcf_parse_all(WCF_TEAM); wm <- wcf_parse_all(WCF_MIXED); wlu <- wcf_read_lineups()
  cb <- curlit_parse_all()
  inp <- list(cl = cl, fits = fit_everything(cl, d, wt, wm, wlu, cb)); saveRDS(inp, cache)
}
cl <- inp$cl; fits <- inp$fits

# 4-player: games, line-ups, linescores (Slams + World Curling), pregame ratings
tg <- fits$team$games; tg$match_id <- as.character(tg$match_id)
tl <- fits$team$lineups
e4 <- cl$ends; e4$match_id <- as.character(e4$match_id)
if (!is.null(fits$wt$ends)) {
  ec <- intersect(names(e4), names(fits$wt$ends))
  e4 <- rbind(e4[, ec], fits$wt$ends[, ec])
}
e4 <- e4[e4$match_id %in% tg$match_id, ]
h4 <- fits$team$history; h4$match_id <- as.character(h4$match_id)

# Mixed doubles
mg <- fits$mixed$games; ml <- fits$mixed$lineups
me <- fits$wm$ends; me <- me[me$match_id %in% mg$match_id, ]

# ---------------------------------------------------------------- helpers
fit_train <- function(games, ends, hist, blank_keeps, levels = END_LEVELS) {
  g <- games[games$has_linescore %in% TRUE, ]
  e <- ends[ends$match_id %in% g$match_id, ]
  em <- fit_end_model(build_end_data(e, g, hist, levels = levels))
  cm <- fit_concede_model(build_concede_data(e, g, blank_keeps = blank_keeps))
  em <- apply_engine_calibration(em, cm, blank_keeps, games, hist, since = as.Date("2021-01-01"))
  list(end_model = em, concede_model = cm, blank_keeps = blank_keeps, games = g)
}

linescores <- function(ends, ids) {
  e <- ends[ends$match_id %in% ids & ends$played %in% TRUE, ]
  e <- e[order(e$match_id, e$end), ]
  split(e[, c("pts_a", "pts_b")], e$match_id)
}

# Historical baselines from the training games, by number of ends
baselines <- function(g, hist) {
  g <- merge(g, hist[, c("match_id", "rating_a", "rating_b")], by = "match_id")
  g <- g[!is.na(g$score_a) & !is.na(g$score_b) & g$score_a != g$score_b, ]
  hk <- g[!is.na(g$hammer_a_e1), ]
  out <- list(hammer_win = mean((hk$score_a > hk$score_b) == hk$hammer_a_e1))
  for (n in unique(g$n_reg_ends)) {
    x <- g[g$n_reg_ends == n, ]
    tot <- x$score_a + x$score_b; m <- x$score_a - x$score_b
    fav <- ifelse(x$rating_a >= x$rating_b, m, -m)
    out[[as.character(n)]] <- list(
      n = nrow(x), mean_total = mean(tot),
      total_hist = as.numeric(table(factor(pmin(tot, 30), levels = 0:30))) / nrow(x),
      margin_hist = as.numeric(table(factor(pmax(pmin(c(m, -m), 25), -25), levels = -25:25))) / (2 * nrow(x)),
      cover = list(`1.5` = mean(fav > 1.5), `2.5` = mean(fav > 2.5)))
  }
  out
}

mk_case <- function(x, ls, fmt, y) {
  if (is.null(ls) || !nrow(ls) || sum(ls$pts_a) != x$score_a || sum(ls$pts_b) != x$score_b) return(NULL)
  src <- if (grepl("^[0-9]+$", x$match_id)) "Grand Slam" else "World Curling"
  stg <- if (STAGE_MAP(x$stage %||% "") %in% c("qf", "sf", "f", "bronze", "po", "tb")) "playoffs" else "round robin"
  list(id = x$match_id, fmt = fmt, season = y, pool = x$pool, src = src, stage = stg,
       ends = x$n_reg_ends, ra = x$rating_a, rb = x$rating_b,
       h = if (is.na(x$hammer_a_e1)) NULL else x$hammer_a_e1, elo = x$exp_a,
       ls = unname(lapply(seq_len(nrow(ls)), function(j) c(ls$pts_a[j], ls$pts_b[j]))),
       sa = x$score_a, sb = x$score_b, conc = isTRUE(x$conceded_game))
}

# ---------------------------------------------------------------- per test season
models <- list(); base <- list(); cases <- list()
for (y in TEST_SEASONS) {
  s0 <- season_start(y); s1 <- season_start(y + 1)
  message("Season ", y, "-", (y + 1) %% 100, ": fitting on games before ", s0)

  # 4-player
  tr <- tg[tg$date < s0, ]
  te <- tg[tg$date >= s0 & tg$date < s1 & tg$has_linescore %in% TRUE & !is.na(tg$score_a), ]
  M4 <- fit_train(tr, e4, h4, TRUE)
  key <- paste0("team_", y); models[[key]] <- model_json(M4); base[[key]] <- baselines(tr, h4)
  te <- merge(te, h4[, c("match_id", "rating_a", "rating_b", "exp_a")], by = "match_id")
  ls4 <- linescores(e4, te$match_id)
  for (i in seq_len(nrow(te))) cases[[length(cases) + 1]] <- mk_case(te[i, ], ls4[[te$match_id[i]]], "team", y)

  # Mixed doubles, with 4-player ratings frozen at the season start
  other <- unlist(unname(lapply(split(tr, tr$pool), function(g) run_elo(g, tl)$ratings)))
  hm <- run_elo(mg, ml, k = MD_K_FACTOR, blend = list(other = other, w = MD_WEIGHT),
                pos_update = FALSE, prov_c = MD_PROV_C, shrink_k = MD_SHRINK_K)$history
  hm$match_id <- as.character(hm$match_id)
  mtr <- mg[mg$date < s0, ]
  mte <- mg[mg$date >= s0 & mg$date < s1 & !is.na(mg$score_a), ]
  Mm <- fit_train(mtr, me, hm, FALSE, END_LEVELS_MD)
  key <- paste0("mixed_", y); models[[key]] <- model_json(Mm); base[[key]] <- baselines(mtr, hm)
  mte <- merge(mte, hm[, c("match_id", "rating_a", "rating_b", "exp_a")], by = "match_id")
  lsm <- linescores(me, mte$match_id)
  for (i in seq_len(nrow(mte))) cases[[length(cases) + 1]] <- mk_case(mte[i, ], lsm[[mte$match_id[i]]], "mixed", y)
}
cases <- Filter(Negate(is.null), cases)
message(length(cases), " test games")

inp_json <- "data/processed/accuracy_cases.json"   # kept so the scoring step can be rerun alone: node tests/accuracy.js data/processed/accuracy_cases.json data/processed/accuracy.json
out_json <- "data/processed/accuracy.json"
jsonlite::write_json(list(models = models, base = base, cases = cases), inp_json,
                     auto_unbox = TRUE, digits = NA, null = "null")
stopifnot(system2("node", c("tests/accuracy.js", shQuote(inp_json), shQuote(out_json))) == 0)
