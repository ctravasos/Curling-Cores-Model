# Fitted models that feed the engine.
#  1. End model: P(signed end result from the hammer team's view | rating edge)
#  2. Concession model: P(trailing team concedes before end k | deficit, ends left, hammer)

library(nnet)

END_LEVELS    <- c("-3", "-2", "-1", "0", "1", "2", "3", "4")        # 4-player: -3 = steal 3+, 4 = 4+
END_LEVELS_MD <- c("-3", "-2", "-1", "0", "1", "2", "3", "4", "5")   # mixed doubles: bigger ends, 5 = 5+

# Build the end-level training table: one row per played end with known hammer.
# `history` comes from run_elo() and holds pregame ratings for each game.
build_end_data <- function(ends, games, history, levels = END_LEVELS) {
  e <- ends[ends$played & !is.na(ends$hammer_a), ]
  e <- merge(e, history[, c("match_id", "rating_a", "rating_b")], by = "match_id")
  e <- merge(e, games[, c("match_id", "n_reg_ends")], by = "match_id")
  e <- e[order(e$match_id, e$end), ]

  # Score difference from the hammer team's view at the START of the end
  e$cum_a <- ave(e$pts_a, e$match_id, FUN = function(x) c(0, head(cumsum(x), -1)))
  e$cum_b <- ave(e$pts_b, e$match_id, FUN = function(x) c(0, head(cumsum(x), -1)))
  e$diff_h <- ifelse(e$hammer_a, e$cum_a - e$cum_b, e$cum_b - e$cum_a)
  e$edge   <- ifelse(e$hammer_a, e$rating_a - e$rating_b, e$rating_b - e$rating_a)
  e$level  <- (e$rating_a + e$rating_b) / 2 - INIT_RATING   # how strong the matchup is overall
  e$ten    <- as.numeric(e$n_reg_ends >= 10)                 # 10-end format (Worlds / Olympics) scores more per end

  x <- ifelse(e$hammer_a, e$pts_a - e$pts_b, e$pts_b - e$pts_a)
  lv <- as.integer(levels)
  x <- pmin(pmax(x, min(lv)), max(lv))
  e$result <- factor(as.character(x), levels = levels)
  e$ends_left <- e$n_reg_ends - e$end + 1
  e
}

# End model: multinomial on the hammer team's rating edge and the matchup's
# average level (both per 100 points). Level lets stronger matchups score
# differently, so pregame totals vary between games.
fit_end_model <- function(end_data) {
  end_data$edge100 <- end_data$edge / 100
  end_data$level100 <- (end_data$level %||% 0) / 100
  end_data$ten <- end_data$ten %||% 0
  f <- if (length(unique(end_data$ten)) > 1) result ~ edge100 + level100 + ten else result ~ edge100 + level100
  m <- multinom(f, data = end_data, trace = FALSE, maxit = 300)
  m$levels_all <- levels(end_data$result)
  m
}

# Returns a function(k, diff_h) usable by simulate_final(), for a fixed edge.
make_end_dist <- function(model, edge, level = 0, ends_total = 8L) {
  edge <- edge * (model$edge_scale %||% 1)          # calibration (see calibrate_edge_scale)
  p <- predict(model, newdata = data.frame(edge100 = edge / 100, level100 = level / 100,
                                           ten = as.numeric(ends_total >= 10)), type = "probs")
  lv <- model$levels_all %||% END_LEVELS
  p <- p[lv]; p[is.na(p)] <- 0; names(p) <- lv
  p <- p / sum(p)
  function(k, diff_h) p
}

# Calibrate the engine to the Elo ratings. The backtest shows the Elo expected
# score is well calibrated, but the end model's mapping from rating gap to end
# results can make the engine's GAME win probability too timid (4-player) or too
# confident (mixed doubles). Find the factor s so that, scaling the gap by s,
# the engine's pregame win probability (hammer 50/50) matches elo_expect() over
# a range of gaps.
calibrate_edge_scale <- function(end_model, concede_model, blank_keeps, ends_total = 8L,
                                 gaps = c(25, 50, 100, 150, 200, 300)) {
  conc <- make_concede_fn(concede_model)
  engine_p <- function(s, e) {
    m <- end_model; m$edge_scale <- s
    da <- make_end_dist(m, e); db <- make_end_dist(m, -e)
    f <- 0.5 * simulate_final(ends_total, list(end = 1, a = 0, b = 0, hammer_a = TRUE), da, db, conc, blank_keeps = blank_keeps) +
         0.5 * simulate_final(ends_total, list(end = 1, a = 0, b = 0, hammer_a = FALSE), da, db, conc, blank_keeps = blank_keeps)
    sum(f[row(f) > col(f)])
  }
  target <- elo_expect(gaps, 0)
  loss <- function(s) sum((vapply(gaps, function(e) engine_p(s, e), 0) - target)^2)
  optimize(loss, c(0.2, 4))$minimum
}

# Concession training table: one row per (game, end k >= 2) where the score
# is not tied going into end k. Outcome = game was conceded right before end k.
# blank_keeps: hammer rule for blanks (TRUE 4-player, FALSE mixed doubles).
# Uses games$conceded_game when present, so a game won without needing the last
# end (mixed doubles "/") isn't counted as a concession.
build_concede_data <- function(ends, games, blank_keeps = TRUE) {
  e <- ends[!ends$extra, ]
  e <- e[order(e$match_id, e$end), ]
  out <- lapply(split(e, e$match_id), function(g) {
    gi <- games[games$match_id == g$match_id[1], ]
    n_reg <- gi$n_reg_ends
    played_through <- max(g$end[g$played])
    conceded_game <- if (!is.null(gi$conceded_game) && !is.na(gi$conceded_game)) gi$conceded_game
                     else played_through < n_reg
    cum <- cumsum(g$pts_a - g$pts_b)
    ks <- 2:n_reg
    ks <- ks[ks <= played_through + 1]          # states actually reached
    if (!length(ks)) return(NULL)
    d <- cum[ks - 1]
    h <- rep(NA, length(ks))
    # hammer going into end k, derived from end k-1's hammer and result
    if (!all(is.na(g$hammer_a))) {
      prev <- ks - 1
      blank_next <- if (blank_keeps) g$hammer_a[prev] else !g$hammer_a[prev]
      h <- ifelse(g$pts_a[prev] > 0, FALSE, ifelse(g$pts_b[prev] > 0, TRUE, blank_next))
    }
    data.frame(match_id = g$match_id[1], k = ks, deficit = abs(d),
               ends_left = n_reg - ks + 1,
               trailer_hammer = ifelse(d < 0, h, !h),
               conceded = ks == played_through + 1 & played_through < n_reg & conceded_game)
  })
  out <- do.call(rbind, out)
  out[out$deficit > 0, ]
}

# Concession model. Two shape constraints keep it sensible where data is thin:
#  - no interaction term, so P(concede) always rises with the deficit and
#    falls with ends left (as long as the fitted signs are right, which we check)
#  - no concessions before the earliest end seen in the data (min_end)
fit_concede_model <- function(cd) {
  cd <- cd[!is.na(cd$trailer_hammer), ]
  m <- glm(conceded ~ deficit + ends_left + trailer_hammer,
           family = binomial, data = cd)
  b <- coef(m)
  if (b["deficit"] <= 0 || b["ends_left"] >= 0)
    warning("Concession model has unexpected signs: check the data. ",
            "deficit=", round(b["deficit"], 3), " ends_left=", round(b["ends_left"], 3))
  m$min_end <- if (any(cd$conceded)) min(cd$k[cd$conceded]) else Inf
  # Down-1 "concessions" are misread last-end blanks (see infer_ends_played), so floor at 2
  m$min_deficit <- if (any(cd$conceded)) max(2, min(cd$deficit[cd$conceded])) else Inf
  m
}

# Precomputes a lookup table (deficit x ends_left x hammer) so the engine
# doesn't call predict() thousands of times.
concede_table <- function(model, max_def = 30, max_left = 12) {
  grid <- expand.grid(deficit = 1:max_def, ends_left = 1:max_left,
                      trailer_hammer = c(FALSE, TRUE))
  p <- predict(model, newdata = grid, type = "response")
  array(p, c(max_def, max_left, 2))   # [deficit, ends_left, hammer + 1]
}

make_concede_fn <- function(model, max_def = 30, max_left = 12) {
  min_end <- model$min_end; min_def <- model$min_deficit
  tab <- concede_table(model, max_def, max_left)
  function(k, deficit, ends_left, trailer_hammer) {
    if (k < min_end || deficit < min_def) return(0)
    tab[min(deficit, max_def), min(max(ends_left, 1), max_left), trailer_hammer + 1L]
  }
}

# Table of observed vs. predicted concession rates by deficit and ends left.
concede_calibration <- function(model, cd) {
  cd <- cd[!is.na(cd$trailer_hammer), ]
  cd$pred <- predict(model, newdata = cd, type = "response")
  cd$pred[cd$k < model$min_end | cd$deficit < model$min_deficit] <- 0
  cd$deficit_bin <- pmin(cd$deficit, 6)
  agg <- aggregate(cbind(n = 1, observed = conceded, predicted = pred) ~ deficit_bin + ends_left,
                   data = cd, FUN = sum)
  agg$observed  <- round(agg$observed / agg$n, 3)
  agg$predicted <- round(agg$predicted / agg$n, 3)
  agg[order(agg$ends_left, agg$deficit_bin), ]
}
