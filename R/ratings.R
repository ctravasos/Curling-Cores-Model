# Player-level Elo.
# Team rating = mean of the players in the line-up. After each game every
# player on the team gets the same rating change.
# Ratings are fixed for the whole game, as agreed.
#
# Design choices (v1, keep simple):
#  - Separate rating pools by division (men / women), via the `pool` argument.
#  - Margin of victory multiplier, so a 9-2 win moves ratings more than 6-5.
#  - New players start at INIT_RATING.
#  - Expected score includes a first-end hammer bonus, so hammer luck isn't
#    credited as skill.

INIT_RATING <- 1500
K_FACTOR    <- 24
MD_K_FACTOR <- 40   # mixed doubles: fewer games per player, so ratings need to move faster (backtested: 40 beat 24)
HAMMER_ELO  <- 70   # ~ +10% win prob at even strength; refit later

elo_expect <- function(r_a, r_b) 1 / (1 + 10^((r_b - r_a) / 400))

mov_mult <- function(margin) log(abs(margin) + 1) / log(2)  # 1 for margin 1, ~1.58 for 2...

# Recency weighting in 4-year blocks (user's spec): a game's update size is
# scaled by BLOCK_DECAY ^ (number of full 4-year blocks since it was played).
#   last 4 years: 1   |   5-8 years ago: 0.5   |   9-12 years ago: 0.25
# Ages are measured from today, so weights shift as years pass (and the 12-year
# history window in R/curlit.R drops the oldest year each January).
BLOCK_YEARS <- 4
BLOCK_DECAY <- 0.5
game_weight <- function(date, today = Sys.Date()) {
  age <- as.numeric(today - date) / 365.25
  BLOCK_DECAY ^ pmax(0, floor(age / BLOCK_YEARS))
}

# Between-season regression toward the mean. Off by default: the block weights
# above handle recency. Kept as a knob for the backtest.
SEASON_DECAY <- 0

season_of <- function(d) {
  y <- as.integer(format(d, "%Y")); m <- as.integer(format(d, "%m"))
  ifelse(m >= 9, y, y - 1L)
}

# Throwing slot for each player in a line-up (4 = throws last stones ... 1 = lead).
# Sources label positions differently: World Curling uses FOURTH/THIRD/SECOND/LEAD;
# Grand Slam uses SKIP/THIRD/SECOND/LEAD plus FOURTH when the skip doesn't throw
# last, in which case the skip takes the highest free slot. Unknown -> NA.
assign_slots <- function(position) {
  pos <- toupper(position); slot <- rep(NA_integer_, length(pos))
  fixed <- c(FOURTH = 4L, THIRD = 3L, SECOND = 2L, LEAD = 1L)
  for (p in names(fixed)) { i <- which(pos == p); if (length(i)) slot[i[1]] <- fixed[[p]] }
  for (i in which(pos == "SKIP")) {
    free <- setdiff(4:1, slot[!is.na(slot)])
    if (length(free)) slot[i] <- free[1]
  }
  slot
}
add_slots <- function(lineups) {
  if (is.null(lineups$position)) { lineups$slot <- NA_integer_; return(lineups) }
  key <- paste(lineups$match_id, lineups$side)
  lineups$slot <- NA_integer_
  for (k in unique(key)) { i <- which(key == k); lineups$slot[i] <- assign_slots(lineups$position[i]) }
  lineups
}

# Team rating weights (tuned by backtest, see tests): by throwing slot, and by
# sample size (players with few games count less: weight (n+1)/(n+1+SHRINK_K)).
# Position weights rise exponentially from lead to last thrower (user's spec,
# 2026-12-18; backtest log loss 0.5630, same as the earlier flat 1/1/1.3/1.3). Players
# in heavier slots also own more of each result; a player's weight in the team grows
# with experience; new players' ratings catch up faster.
POS_W    <- c(1.04, 1.09, 1.16, 1.25) # lead, second, third, fourth thrower
SHRINK_K <- 20
POS_UPDATE <- TRUE            # updates shared by position weight (players in heavier slots move more)
PROV_C   <- 1                 # extra update speed for new players: K * (1 + PROV_C * 10 / (10 + n))

team_weights <- function(slots, n_games, pos_w = POS_W, shrink_k = SHRINK_K) {
  pw <- ifelse(is.na(slots), mean(pos_w), pos_w[pmax(1L, pmin(4L, slots))])
  sw <- if (shrink_k > 0) (n_games + 1) / (n_games + 1 + shrink_k) else 1
  pw * sw
}

# games:   data.frame with match_id, date, score_a, score_b, hammer_a_e1
# lineups: data.frame with match_id, side ("a"/"b"), player_id
# seed:    optional named numeric of starting ratings for new players; others start at init
# blend:   optional list(other = named ratings, w = weight). The rating used for
#          expectations is w * own + (1 - w) * other (e.g. mixed doubles = 2/3
#          doubles performance + 1/3 4-player). Updates go to `own`, scaled by 1/w so
#          the blended rating moves at the normal speed. Players missing from
#          `other` count as average there.
# Returns list(ratings = named numeric (final), history = per-game pregame ratings)
run_elo <- function(games, lineups, k = K_FACTOR, hammer_elo = HAMMER_ELO,
                    init = INIT_RATING, decay = SEASON_DECAY, seed = NULL, blend = NULL,
                    pos_w = POS_W, shrink_k = SHRINK_K, prov_c = PROV_C, pos_update = POS_UPDATE) {
  games <- games[order(games$date, games$match_id), ]
  r <- numeric(0)                      # named by player_id
  n_games <- integer(0)
  hist <- vector("list", nrow(games))
  lu_by_game <- split(lineups, lineups$match_id)

  get_r <- function(ids) {
    new <- setdiff(ids, names(r))
    if (length(new)) {
      s <- if (!is.null(seed)) seed[new] else rep(NA_real_, length(new))
      r[new] <<- ifelse(is.na(s), init, s); n_games[new] <<- 0L
    }
    r[ids]
  }

  cur_season <- if (nrow(games)) season_of(games$date[1]) else NA
  for (i in seq_len(nrow(games))) {
    g <- games[i, ]
    s <- season_of(g$date)
    if (!is.na(s) && !is.na(cur_season) && s > cur_season && length(r)) {
      r <- r + (init - r) * (1 - (1 - decay)^(s - cur_season))
      cur_season <- s
    }
    lu <- lu_by_game[[as.character(g$match_id)]]
    if (is.null(lu)) next
    pa <- as.character(lu$player_id[lu$side == "a"])
    pb <- as.character(lu$player_id[lu$side == "b"])
    if (length(pa) == 0 || length(pb) == 0) next
    sla <- if (!is.null(lu$slot)) lu$slot[lu$side == "a"] else rep(NA_integer_, length(pa))
    slb <- if (!is.null(lu$slot)) lu$slot[lu$side == "b"] else rep(NA_integer_, length(pb))

    eff <- function(ids) {
      own <- get_r(ids)
      if (is.null(blend)) return(own)
      o <- blend$other[ids]; o[is.na(o)] <- init     # no rating in the other format = average
      blend$w * own + (1 - blend$w) * o
    }
    get_r(c(pa, pb))
    wa <- team_weights(sla, n_games[pa], pos_w, shrink_k); wb <- team_weights(slb, n_games[pb], pos_w, shrink_k)
    ra <- sum(wa * eff(pa)) / sum(wa); rb <- sum(wb * eff(pb)) / sum(wb)
    h <- if (is.na(g$hammer_a_e1)) 0 else if (g$hammer_a_e1) hammer_elo else -hammer_elo
    e_a <- elo_expect(ra + h, rb)

    hist[[i]] <- data.frame(match_id = g$match_id, date = g$date,
                            rating_a = ra, rating_b = rb, exp_a = e_a,
                            n_exp_a = mean(n_games[pa]), n_exp_b = mean(n_games[pb]))

    if (g$score_a == g$score_b) next
    s_a <- as.numeric(g$score_a > g$score_b)
    delta <- k * game_weight(g$date) * mov_mult(g$score_a - g$score_b) * (s_a - e_a)
    if (!is.null(blend)) delta <- delta / blend$w
    # Each player's share of the update: by position (pos_update: players in weighted
    # positions own more of the result) and extra speed for new players (prov_c)
    ua <- ub <- 1
    if (pos_update) {
      pwa <- ifelse(is.na(sla), mean(pos_w), pos_w[pmax(1L, pmin(4L, sla))]); ua <- pwa / mean(pwa)
      pwb <- ifelse(is.na(slb), mean(pos_w), pos_w[pmax(1L, pmin(4L, slb))]); ub <- pwb / mean(pwb)
    }
    if (prov_c > 0) { ua <- ua * (1 + prov_c * 10 / (10 + n_games[pa])); ub <- ub * (1 + prov_c * 10 / (10 + n_games[pb])) }
    r[pa] <- r[pa] + delta * ua; r[pb] <- r[pb] - delta * ub
    n_games[pa] <- n_games[pa] + 1L; n_games[pb] <- n_games[pb] + 1L
  }
  # Bring ratings up to the current season so a team that last played in the
  # spring has had its off-season regression applied
  now_season <- season_of(Sys.Date())
  if (!is.na(cur_season) && now_season > cur_season && length(r))
    r <- r + (init - r) * (1 - (1 - decay)^(now_season - cur_season))
  list(ratings = r, n_games = n_games, history = do.call(rbind, hist))
}

# Team rating for a line-up; unknown players get init. With n_games, uses the same
# weights as run_elo: slot by position in the line-up when it's ordered
# fourth / third / second / lead (4 players), and experience weighting.
team_rating <- function(player_ids, ratings, init = INIT_RATING, n_games = NULL,
                        pos_w = POS_W, shrink_k = SHRINK_K, ordered = FALSE) {
  ids <- as.character(player_ids)
  if (!length(ids)) return(init)
  vals <- ratings[ids]; vals[is.na(vals)] <- init
  if (is.null(n_games)) return(mean(vals))
  ng <- n_games[ids]; ng[is.na(ng)] <- 0
  slots <- if (ordered && length(ids) == 4) 4:1 else rep(NA_integer_, length(ids))
  w <- team_weights(slots, ng, pos_w, shrink_k)
  sum(w * vals) / sum(w)
}

# Most recent throwing slot per player (for ordering line-ups 4-3-2-1)
latest_slots <- function(lineups, games) {
  x <- merge(lineups[!is.na(lineups$slot), c("match_id", "player_id", "slot")], games[, c("match_id", "date")], by = "match_id")
  x <- x[order(x$date, decreasing = TRUE), ]
  x <- x[!duplicated(x$player_id), ]
  setNames(x$slot, x$player_id)
}
order_lineup <- function(ids, slot_map) {
  ids <- as.character(ids); if (length(ids) < 2) return(ids)
  s <- slot_map[ids]; s[is.na(s)] <- 0
  ids[order(-s)]
}
