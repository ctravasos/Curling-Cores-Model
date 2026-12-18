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
                    init = INIT_RATING, decay = SEASON_DECAY, seed = NULL, blend = NULL) {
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

    eff <- function(ids) {
      own <- get_r(ids)
      if (is.null(blend)) return(own)
      o <- blend$other[ids]; o[is.na(o)] <- init     # no rating in the other format = average
      blend$w * own + (1 - blend$w) * o
    }
    ra <- mean(eff(pa)); rb <- mean(eff(pb))
    h <- if (is.na(g$hammer_a_e1)) 0 else if (g$hammer_a_e1) hammer_elo else -hammer_elo
    e_a <- elo_expect(ra + h, rb)

    hist[[i]] <- data.frame(match_id = g$match_id, date = g$date,
                            rating_a = ra, rating_b = rb, exp_a = e_a,
                            n_exp_a = mean(n_games[pa]), n_exp_b = mean(n_games[pb]))

    if (g$score_a == g$score_b) next
    s_a <- as.numeric(g$score_a > g$score_b)
    delta <- k * game_weight(g$date) * mov_mult(g$score_a - g$score_b) * (s_a - e_a)
    if (!is.null(blend)) delta <- delta / blend$w
    r[pa] <- r[pa] + delta; r[pb] <- r[pb] - delta
    n_games[pa] <- n_games[pa] + 1L; n_games[pb] <- n_games[pb] + 1L
  }
  # Bring ratings up to the current season so a team that last played in the
  # spring has had its off-season regression applied
  now_season <- season_of(Sys.Date())
  if (!is.na(cur_season) && now_season > cur_season && length(r))
    r <- r + (init - r) * (1 - (1 - decay)^(now_season - cur_season))
  list(ratings = r, n_games = n_games, history = do.call(rbind, hist))
}

# Team rating for a line-up (vector of player IDs); unknown players get init.
team_rating <- function(player_ids, ratings, init = INIT_RATING) {
  ids <- as.character(player_ids)
  vals <- ratings[ids]; vals[is.na(vals)] <- init
  mean(vals)
}
