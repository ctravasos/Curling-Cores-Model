# State-table engine: exact backward induction over game states.
#
# State at the start of an end: (end k, score A, score B, who has hammer).
# Inputs:
#   end_dist(k, diff_hammer, ...) -> named prob vector over signed end results
#     from the HAMMER team's view: e.g. c("-2"=..., "-1"=..., "0"=..., "1"=..., ...)
#     (negative = steal by the non-hammer team, 0 = blank)
#   concede(k, diff) -> P(trailing team concedes before end k) [optional]
# Output: the full joint distribution of the final (score A, score B).
# From that we read moneyline, spread and total for any line.
#
# Forward propagation is used here: a distribution over states pushed end by end.
# It's equivalent to backward induction for getting the final-score distribution,
# and gives totals directly.

MAX_SCORE <- 25L   # cap per team; probability mass beyond this is negligible

# Simple placeholder end-scoring distribution: depends only on the rating gap.
# Replaced by the fitted model later. `edge` = hammer team strength minus
# opponent strength, on the Elo scale.
default_end_dist <- function(k, diff_hammer, edge = 0) {
  # Rough elite baseline (from research): hammer blanks ~15%, scores 1 ~28%,
  # scores 2 ~22%, 3 ~9%, 4+ ~4%, gives up a steal of 1 ~17%, 2+ ~5%
  base <- c(`-3` = 0.01, `-2` = 0.04, `-1` = 0.17, `0` = 0.15,
            `1` = 0.28, `2` = 0.22, `3` = 0.09, `4` = 0.04)
  # Tilt the distribution by edge (exponential tilt on signed points)
  pts <- as.integer(names(base))
  w <- base * exp(edge / 400 * 0.9 * pts)
  w / sum(w)
}

# Propagate the state distribution to the end of the game.
#   ends_total: number of regulation ends (8 or 10)
#   start: list(end = next end to be played, a = score A, b = score B, hammer_a = TRUE/FALSE)
#   end_dist_a / end_dist_b: function(k, diff_hammer) for when A or B has hammer
#   concede: function(k, lead_of_trailer_negative, ends_left, trailer_has_hammer) -> prob
#   max_extra: extra ends to simulate before stopping (mass left tied is split 50/50)
#   blank_keeps: TRUE for 4-player (a blank keeps hammer), FALSE for mixed doubles
#     (a blank passes hammer to the other team)
simulate_final <- function(ends_total, start, end_dist_a, end_dist_b,
                           concede = NULL, max_extra = 3L, blank_keeps = TRUE) {
  S <- MAX_SCORE + 1L
  # P[a+1, b+1, h] with h = 1 when A has hammer, h = 2 when B has hammer
  P <- array(0, c(S, S, 2))
  P[start$a + 1, start$b + 1, if (start$hammer_a) 1 else 2] <- 1
  final <- matrix(0, S, S)   # absorbed final scores

  last_end <- ends_total + max_extra
  for (k in start$end:last_end) {
    # Regulation over: absorb non-tied states
    if (k > ends_total) {
      for (a in 0:MAX_SCORE) for (b in 0:MAX_SCORE) if (a != b) {
        final[a + 1, b + 1] <- final[a + 1, b + 1] + sum(P[a + 1, b + 1, ])
        P[a + 1, b + 1, ] <- 0
      }
      if (sum(P) < 1e-12) break
    }
    # Concession before this end (regulation only)
    if (!is.null(concede) && k <= ends_total && k > 1) {
      for (a in 0:MAX_SCORE) for (b in 0:MAX_SCORE) if (a != b) for (h in 1:2) {
        m <- P[a + 1, b + 1, h]; if (m == 0) next
        trailer_hammer <- (a < b && h == 1) || (b < a && h == 2)
        pc <- concede(k, abs(a - b), ends_total - k + 1, trailer_hammer)
        if (pc > 0) {
          final[a + 1, b + 1] <- final[a + 1, b + 1] + m * pc
          P[a + 1, b + 1, h] <- m * (1 - pc)
        }
      }
    }
    # Play end k
    Pn <- array(0, c(S, S, 2))
    for (h in 1:2) {
      for (a in 0:MAX_SCORE) for (b in 0:MAX_SCORE) {
        m <- P[a + 1, b + 1, h]; if (m == 0) next
        dh <- if (h == 1) a - b else b - a
        dist <- if (h == 1) end_dist_a(k, dh) else end_dist_b(k, dh)
        pts <- as.integer(names(dist))
        for (j in seq_along(dist)) {
          p <- dist[[j]]; if (p == 0) next
          x <- pts[j]
          # Hammer team scores x > 0, or the other team steals -x, or blank (x == 0)
          if (h == 1) { na <- a + max(x, 0); nb <- b + max(-x, 0) }
          else        { nb <- b + max(x, 0); na <- a + max(-x, 0) }
          na <- min(na, MAX_SCORE); nb <- min(nb, MAX_SCORE)
          # Next hammer: scorer gives up hammer; blank keeps it (4-player) or passes it (doubles)
          nh <- if (x == 0) { if (blank_keeps) h else 3 - h } else if (x > 0) 3 - h else h
          Pn[na + 1, nb + 1, nh] <- Pn[na + 1, nb + 1, nh] + m * p
        }
      }
    }
    P <- Pn
  }
  # Leftover tied mass after max_extra: split the win 50/50 by nudging
  rem <- apply(P, c(1, 2), sum)
  if (sum(rem) > 0) for (a in 0:(MAX_SCORE - 1)) {
    m <- rem[a + 1, a + 1]
    final[a + 2, a + 1] <- final[a + 2, a + 1] + m / 2
    final[a + 1, a + 2] <- final[a + 1, a + 2] + m / 2
  }
  final
}

# Pregame margin calibration (mirror of compressMargins in engine.js): move a
# share w of every final score decided by 2+ to the score with the same total,
# the same winner and the smallest possible margin. Moneyline and totals are
# unchanged; only the margin (spread) distribution narrows.
compress_margins <- function(final, w) {
  if (is.null(w) || !w) return(final)
  S <- nrow(final); out <- final
  for (a in 0:(S - 1)) for (b in 0:(S - 1)) {
    p <- final[a + 1, b + 1]; m <- a - b; t <- a + b
    if (p == 0 || abs(m) <= 1) next
    tm <- if (t %% 2 == 1) 1 else 2
    na <- if (m > 0) (t + tm) / 2 else (t - tm) / 2; nb <- t - na
    out[a + 1, b + 1] <- out[a + 1, b + 1] - w * p
    out[na + 1, nb + 1] <- out[na + 1, nb + 1] + w * p
  }
  out
}
margin_shrink_for <- function(end_model, ends_total)
  if (ends_total >= 10) (end_model$margin_shrink10 %||% 0) else (end_model$margin_shrink %||% 0)

# Turn a probability into fair American odds.
to_american <- function(p) {
  ifelse(p <= 0 | p >= 1, NA_real_,
         ifelse(p >= 0.5, -100 * p / (1 - p), 100 * (1 - p) / p))
}

fmt_american <- function(p) {
  o <- round(to_american(p))
  ifelse(is.na(o), "  n/a", ifelse(o > 0, sprintf("%+d", o), sprintf("%d", o)))
}

# Summarise a final-score matrix into moneyline / spread / total tables.
price_from_final <- function(final, name_a = "A", name_b = "B",
                             spreads = c(-3.5, -2.5, -1.5, 1.5, 2.5, 3.5),
                             totals = seq(6.5, 14.5, 1)) {
  S <- nrow(final)
  ga <- matrix(0:(S - 1), S, S)          # A score
  gb <- matrix(0:(S - 1), S, S, byrow = TRUE)
  margin <- ga - gb
  total  <- ga + gb

  p_a <- sum(final[margin > 0])
  moneyline <- data.frame(team = c(name_a, name_b), prob = c(p_a, 1 - p_a))

  # Spread from A's view: A -1.5 covers if margin > 1.5
  spread <- data.frame(line = spreads,
                       prob = sapply(spreads, function(s) sum(final[margin + s > 0])))

  total_tab <- data.frame(line = totals,
                          over = sapply(totals, function(t) sum(final[total > t])))
  total_tab$under <- 1 - total_tab$over

  list(moneyline = moneyline, spread = spread, total = total_tab,
       exp_margin = sum(final * margin), exp_total = sum(final * total),
       final = final)
}

print_price <- function(pr, name_a = "A") {
  cat(sprintf("\nMONEYLINE          Prob   American\n"))
  for (i in 1:2) cat(sprintf("%-16s %5.1f%%   %6s\n", pr$moneyline$team[i],
                             100 * pr$moneyline$prob[i], fmt_american(pr$moneyline$prob[i])))
  cat(sprintf("\nSPREAD (%s)\n", name_a))
  for (i in seq_len(nrow(pr$spread))) cat(sprintf("%+5.1f            %5.1f%%   %6s\n",
      pr$spread$line[i], 100 * pr$spread$prob[i], fmt_american(pr$spread$prob[i])))
  cat("\nTOTAL     Over  American  |  Under  American\n")
  for (i in seq_len(nrow(pr$total))) cat(sprintf("%4.1f    %5.1f%%   %6s  |  %5.1f%%   %6s\n",
      pr$total$line[i], 100 * pr$total$over[i], fmt_american(pr$total$over[i]),
      100 * pr$total$under[i], fmt_american(pr$total$under[i])))
  cat(sprintf("\nExpected margin (%s): %+.2f   Expected total: %.2f\n",
              name_a, pr$exp_margin, pr$exp_total))
}
