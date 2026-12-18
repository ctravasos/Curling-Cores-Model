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

# Score-state features for the end model (hammer team's view). A team well ahead
# with hammer has much bigger ends (the trailing team has to gamble), which is
# what makes real game margins wider than independent ends would give.
STATE_CAP <- 4L
state_features <- function(diff_h, ends_left) {
  sd <- pmax(pmin(diff_h, STATE_CAP), -STATE_CAP)
  late <- as.numeric(ends_left <= 3)
  data.frame(sd = sd / 2, late = late, sd_late = late * sd / 2, sd_abs = abs(sd) / 2)
}

# End model: multinomial on the hammer team's rating edge and the matchup's
# average level (both per 100 points). Level lets stronger matchups score
# differently, so pregame totals vary between games.
fit_end_model <- function(end_data) {
  end_data$edge100 <- end_data$edge / 100
  end_data$level100 <- (end_data$level %||% 0) / 100
  end_data$ten <- end_data$ten %||% 0
  st <- state_features(end_data$diff_h, end_data$ends_left)
  end_data <- cbind(end_data, st)
  two_fmt <- length(unique(end_data$ten)) > 1
  end_data$edge_ten <- end_data$edge100 * end_data$ten     # rating gap is worth a different amount per end in 10-end games
  # sd_edge: does a lead play differently for the stronger team? (favourites protecting a lead)
  end_data$sd_edge <- end_data$sd * end_data$edge100
  rhs <- c("edge100", "level100", if (two_fmt) c("ten", "edge_ten"), "sd", "sd_abs", "late", "sd_late", "sd_edge")
  m <- multinom(reformulate(rhs, "result"), data = end_data, trace = FALSE, maxit = 400)
  m$levels_all <- levels(end_data$result)
  m
}

# Returns a function(k, diff_h) usable by simulate_final(), for a fixed edge.
make_end_dist <- function(model, edge, level = 0, ends_total = 8L) {
  # Calibration: the same rating gap is worth different win chances in 8-end
  # (Slam) and 10-end (World Curling) games, so each format has its own scale
  sc <- if (ends_total >= 10) (model$edge_scale10 %||% model$edge_scale %||% 1) else (model$edge_scale %||% 1)
  edge <- edge * sc
  lv <- model$levels_all %||% END_LEVELS
  tau <- model$spread_tau %||% 0
  cache <- new.env()
  # Distribution for end k given the hammer team's lead diff_h (cached per state)
  function(k, diff_h) {
    left <- ends_total - k + 1
    key <- paste(max(min(diff_h, STATE_CAP), -STATE_CAP), as.integer(left <= 3))
    if (!is.null(cache[[key]])) return(cache[[key]])
    ten <- as.numeric(ends_total >= 10)
    nd <- cbind(data.frame(edge100 = edge / 100, level100 = level / 100, ten = ten, edge_ten = ten * edge / 100),
                state_features(diff_h, left))
    nd$sd_edge <- nd$sd * nd$edge100
    p <- predict(model, newdata = nd, type = "probs")
    p <- p[lv]; p[is.na(p)] <- 0; names(p) <- lv
    if (tau != 0) p <- p * exp(tau * abs(as.integer(lv)))
    p <- p / sum(p)
    cache[[key]] <- p
    p
  }
}

# Joint calibration of edge_scale (who wins) and spread_tau (by how much) to
# history: by rating-gap band, match the actual favourite win rate and mean
# absolute margin. games: data.frame with rating_a, rating_b, score_a, score_b,
# n_reg_ends (training seasons only).
calibrate_engine <- function(end_model, concede_model, blank_keeps, games, ends_total = 8L) {
  g <- games[!is.na(games$score_a) & !is.na(games$rating_a) & games$n_reg_ends == ends_total, ]
  if (nrow(g) < 200) ends_total <- as.integer(names(sort(table(games$n_reg_ends), decreasing = TRUE))[1])
  g <- games[!is.na(games$score_a) & !is.na(games$rating_a) & games$n_reg_ends == ends_total, ]
  gap <- abs(g$rating_a - g$rating_b)
  fm <- ifelse(g$rating_a >= g$rating_b, g$score_a - g$score_b, g$score_b - g$score_a)
  bands <- list(c(0, 50), c(50, 125), c(125, 250), c(250, 600))
  tgt <- do.call(rbind, lapply(bands, function(b) {
    i <- gap >= b[1] & gap < b[2]
    if (sum(i) < 25) return(NULL)
    data.frame(gap = mean(gap[i]), n = sum(i), win = mean(fm[i] > 0), absm = mean(abs(fm[i])))
  }))
  conc <- make_concede_fn(concede_model)
  mm <- outer(0:MAX_SCORE, 0:MAX_SCORE, "-")
  engine <- function(s, tau, e) {
    m <- end_model; m$edge_scale <- s; m$spread_tau <- tau
    da <- make_end_dist(m, e, 0, ends_total); db <- make_end_dist(m, -e, 0, ends_total)
    f <- 0.5 * simulate_final(ends_total, list(end = 1, a = 0, b = 0, hammer_a = TRUE), da, db, conc, blank_keeps = blank_keeps) +
         0.5 * simulate_final(ends_total, list(end = 1, a = 0, b = 0, hammer_a = FALSE), da, db, conc, blank_keeps = blank_keeps)
    c(win = sum(f[mm > 0]) + 0.5 * sum(f[mm == 0]), absm = sum(f * abs(mm)))
  }
  # Win rates are on a 0-1 scale, margins on ~0-6: weight so both matter
  loss <- function(par) {
    r <- t(vapply(tgt$gap, function(e) engine(par[1], par[2], e), c(win = 0, absm = 0)))
    sum(tgt$n * ((r[, "win"] - tgt$win)^2 / 0.01 + (r[, "absm"] - tgt$absm)^2 / 1))
  }
  o <- optim(c(1, 0), loss, method = "L-BFGS-B", lower = c(0.2, -0.6), upper = c(4, 0.6))
  list(edge_scale = o$par[1], spread_tau = o$par[2], targets = tgt, ends = ends_total)
}

# Calibrate the engine to the Elo ratings. The backtest shows the Elo expected
# score is well calibrated, but the end model's mapping from rating gap to end
# results can make the engine's GAME win probability too timid (4-player) or too
# confident (mixed doubles). Find the factor s so that, scaling the gap by s,
# the engine's pregame win probability (hammer 50/50) matches elo_expect() over
# a range of gaps.
# slope: how much of the Elo gap actually shows up in results for this format
# (fitted from history by elo_slope(); 1 = Elo already calibrated).
calibrate_edge_scale <- function(end_model, concede_model, blank_keeps, ends_total = 8L,
                                 gaps = c(25, 50, 100, 150, 200, 300), slope = 1) {
  conc <- make_concede_fn(concede_model)
  engine_p <- function(s, e) {
    m <- end_model; m$edge_scale <- s; m$edge_scale10 <- s
    da <- make_end_dist(m, e, 0, ends_total); db <- make_end_dist(m, -e, 0, ends_total)
    f <- 0.5 * simulate_final(ends_total, list(end = 1, a = 0, b = 0, hammer_a = TRUE), da, db, conc, blank_keeps = blank_keeps) +
         0.5 * simulate_final(ends_total, list(end = 1, a = 0, b = 0, hammer_a = FALSE), da, db, conc, blank_keeps = blank_keeps)
    sum(f[row(f) > col(f)])
  }
  target <- elo_expect(slope * gaps, 0)
  loss <- function(s) sum((vapply(gaps, function(e) engine_p(s, e), 0) - target)^2)
  optimize(loss, c(0.1, 5))$minimum
}

# How well the Elo gap predicts results in a given format: logistic slope on the
# Elo logit (1 = calibrated, <1 = Elo over-confident). Shrunk toward 1 when the
# sample is small.
elo_slope <- function(games, hist, ends_total, since = as.Date("2019-01-01"), prior_n = 300) {
  g <- merge(games, hist[, c("match_id", "rating_a", "rating_b")], by = "match_id")
  g <- g[!is.na(g$score_a) & g$score_a != g$score_b & g$date >= since & g$n_reg_ends == ends_total, ]
  if (nrow(g) < 50) return(1)
  y <- as.numeric(g$score_a > g$score_b); x <- (g$rating_a - g$rating_b) / 400 * log(10)
  b <- unname(coef(glm(y ~ 0 + x, family = binomial)))
  (nrow(g) * b + prior_n * 1) / (nrow(g) + prior_n)
}

# Fit edge_scale + spread_tau and store them on the end model.
# Which calibration to use is decided by the out-of-sample accuracy tests
# (tests/accuracy.R). With the score-aware end model, the win-probability-only fit
# is best for both formats; the joint margin fit (spread_tau) damaged totals in
# testing, so it's off by default and kept only for experiments.
apply_engine_calibration <- function(end_model, concede_model, blank_keeps, games, hist,
                                     since = as.Date("2022-01-01"), joint = FALSE) {
  if (!joint) {
    s8 <- elo_slope(games, hist, 8L); s10 <- elo_slope(games, hist, 10L)
    end_model$edge_scale   <- calibrate_edge_scale(end_model, concede_model, blank_keeps, 8L, slope = s8)
    end_model$edge_scale10 <- if (any(games$n_reg_ends >= 10))
      calibrate_edge_scale(end_model, concede_model, blank_keeps, 10L, slope = s10) else end_model$edge_scale
    end_model$elo_slope <- c(`8` = s8, `10` = s10)
    end_model$spread_tau <- 0
    # 4-player only: in mixed doubles it fixed -1.5 but overshot -2.5 out of sample
    end_model$margin_shrink   <- if (blank_keeps) fit_margin_shrink(end_model, concede_model, blank_keeps, games, hist, 8L) else 0
    end_model$margin_shrink10 <- if (blank_keeps && any(games$n_reg_ends >= 10))
      fit_margin_shrink(end_model, concede_model, blank_keeps, games, hist, 10L) else 0
    return(end_model)
  }
  g <- merge(games, hist[, c("match_id", "rating_a", "rating_b")], by = "match_id")
  g <- g[g$date >= since, ]
  cal <- calibrate_engine(end_model, concede_model, blank_keeps, g)
  end_model$edge_scale <- cal$edge_scale; end_model$spread_tau <- cal$spread_tau
  end_model$calibration <- cal$targets
  end_model
}

# Fit the pregame margin shrink for one game length: by rating-gap band, match
# the favourite's actual -1.5 cover rate over the most recent `years` of
# training games of that length. 0 = no change.
fit_margin_shrink <- function(end_model, concede_model, blank_keeps, games, hist, ends_total, years = 2) {
  g <- merge(games, hist[, c("match_id", "rating_a", "rating_b")], by = "match_id")
  g <- g[g$n_reg_ends == ends_total & !is.na(g$score_a) & !is.na(g$rating_a) & !is.na(g$rating_b), ]
  if (!nrow(g)) return(0)
  g <- g[g$date >= max(g$date) - round(365.25 * years), ]
  if (nrow(g) < 300) return(0)
  conc <- make_concede_fn(concede_model)
  gap <- abs(g$rating_a - g$rating_b)
  fm <- ifelse(g$rating_a >= g$rating_b, g$score_a - g$score_b, g$score_b - g$score_a)
  band <- cut(gap, c(0, 75, 150, 250, Inf), include.lowest = TRUE)
  finals <- list(); targets <- numeric(0); ns <- numeric(0)
  for (bd in levels(band)) {
    i <- band == bd
    if (sum(i) < 40) next
    e <- mean(gap[i]); lvl <- mean((g$rating_a[i] + g$rating_b[i]) / 2) - INIT_RATING
    da <- make_end_dist(end_model, e, lvl, ends_total); db <- make_end_dist(end_model, -e, lvl, ends_total)
    finals[[length(finals) + 1]] <-
      0.5 * simulate_final(ends_total, list(end = 1, a = 0, b = 0, hammer_a = TRUE), da, db, conc, blank_keeps = blank_keeps) +
      0.5 * simulate_final(ends_total, list(end = 1, a = 0, b = 0, hammer_a = FALSE), da, db, conc, blank_keeps = blank_keeps)
    targets <- c(targets, mean(fm[i] > 1.5)); ns <- c(ns, sum(i))
  }
  if (!length(finals)) return(0)
  mm <- outer(0:MAX_SCORE, 0:MAX_SCORE, "-")
  loss <- function(w) sum(ns * (vapply(finals, function(f) sum(compress_margins(f, w)[mm > 1.5]), 0) - targets)^2)
  optimize(loss, c(0, 0.5))$minimum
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
