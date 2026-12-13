# Backtest: how good are the pregame win probabilities?
#
# run_elo() already records each game's PREGAME expectation (exp_a) before it
# updates ratings, so its history is an honest out-of-sample prediction for that
# game. We score those predictions with:
#   - log loss  (lower = better; 0.693 = coin flip)
#   - Brier score (lower = better; 0.25 = coin flip)
#   - calibration: predicted vs actual win rate in probability bins
# and grid-search the Elo settings that matter, separately per format.
#
# Notes
#  - Only games after a warm-up period are scored (ratings start at 1500 for
#    everyone, so early predictions are uninformative).
#  - exp_a includes the first-end hammer bonus when hammer is known; the site's
#    pregame price blends hammer 50/50, so this is slightly sharper than the
#    published pregame number, but it's the right target for tuning the ratings.

score_preds <- function(p, y) {
  p <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  c(n = length(y), log_loss = -mean(y * log(p) + (1 - y) * log(1 - p)),
    brier = mean((p - y)^2), accuracy = mean((p > 0.5) == (y == 1)))
}

calibration_table <- function(p, y, breaks = seq(0, 1, 0.1)) {
  bin <- cut(pmax(p, 1 - p), breaks = seq(0.5, 1, 0.05), include.lowest = TRUE)
  fav_won <- ifelse(p >= 0.5, y, 1 - y)
  agg <- aggregate(cbind(n = 1, predicted = pmax(p, 1 - p), actual = fav_won) ~ bin, FUN = sum,
                   data = data.frame(bin, p, fav_won))
  agg$predicted <- round(agg$predicted / agg$n, 3); agg$actual <- round(agg$actual / agg$n, 3)
  agg
}

# Predictions for one setting. games/lineups as for run_elo; warmup = date before
# which games update ratings but aren't scored.
backtest_elo <- function(games, lineups, warmup, ..., by_pool = TRUE) {
  pools <- if (by_pool) split(games, games$pool) else list(all = games)
  h <- do.call(rbind, lapply(pools, function(g) run_elo(g, lineups, ...)$history))
  h <- merge(h, games[, c("match_id", "score_a", "score_b")], by = "match_id")
  h <- h[h$date >= warmup & h$score_a != h$score_b, ]
  list(pred = h$exp_a, y = as.numeric(h$score_a > h$score_b), date = h$date)
}

# Grid search over K, block decay and hammer bonus. Returns the grid with scores.
tune_elo <- function(games, lineups, warmup, k = c(12, 16, 20, 24, 32, 40),
                     block_decay = c(0.35, 0.5, 0.7, 1), hammer = c(40, 70, 100), ...) {
  grid <- expand.grid(k = k, block_decay = block_decay, hammer = hammer)
  old <- BLOCK_DECAY; on.exit(assign("BLOCK_DECAY", old, envir = globalenv()))
  res <- lapply(seq_len(nrow(grid)), function(i) {
    assign("BLOCK_DECAY", grid$block_decay[i], envir = globalenv())
    b <- backtest_elo(games, lineups, warmup, k = grid$k[i], hammer_elo = grid$hammer[i], ...)
    score_preds(b$pred, b$y)
  })
  cbind(grid, do.call(rbind, res))
}
