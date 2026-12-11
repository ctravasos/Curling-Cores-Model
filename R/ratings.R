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
HAMMER_ELO  <- 70   # ~ +10% win prob at even strength; refit later

elo_expect <- function(r_a, r_b) 1 / (1 + 10^((r_b - r_a) / 400))

mov_mult <- function(margin) log(abs(margin) + 1) / log(2)  # 1 for margin 1, ~1.58 for 2...

# games:   data.frame with match_id, date, score_a, score_b, hammer_a_e1
# lineups: data.frame with match_id, side ("a"/"b"), player_id
# Returns list(ratings = named numeric (final), history = per-game pregame ratings)
run_elo <- function(games, lineups, k = K_FACTOR, hammer_elo = HAMMER_ELO,
                    init = INIT_RATING) {
  games <- games[order(games$date, games$match_id), ]
  r <- numeric(0)                      # named by player_id
  n_games <- integer(0)
  hist <- vector("list", nrow(games))

  get_r <- function(ids) {
    new <- setdiff(ids, names(r))
    if (length(new)) { r[new] <<- init; n_games[new] <<- 0L }
    r[ids]
  }

  for (i in seq_len(nrow(games))) {
    g <- games[i, ]
    lu <- lineups[lineups$match_id == g$match_id, ]
    pa <- as.character(lu$player_id[lu$side == "a"])
    pb <- as.character(lu$player_id[lu$side == "b"])
    if (length(pa) == 0 || length(pb) == 0) next

    ra <- mean(get_r(pa)); rb <- mean(get_r(pb))
    h <- if (is.na(g$hammer_a_e1)) 0 else if (g$hammer_a_e1) hammer_elo else -hammer_elo
    e_a <- elo_expect(ra + h, rb)

    hist[[i]] <- data.frame(match_id = g$match_id, date = g$date,
                            rating_a = ra, rating_b = rb, exp_a = e_a,
                            n_exp_a = mean(n_games[pa]), n_exp_b = mean(n_games[pb]))

    if (g$score_a == g$score_b) next
    s_a <- as.numeric(g$score_a > g$score_b)
    delta <- k * mov_mult(g$score_a - g$score_b) * (s_a - e_a)
    r[pa] <- r[pa] + delta; r[pb] <- r[pb] - delta
    n_games[pa] <- n_games[pa] + 1L; n_games[pb] <- n_games[pb] + 1L
  }
  list(ratings = r, n_games = n_games, history = do.call(rbind, hist))
}

# Team rating for a line-up (vector of player IDs); unknown players get init.
team_rating <- function(player_ids, ratings, init = INIT_RATING) {
  ids <- as.character(player_ids)
  vals <- ratings[ids]; vals[is.na(vals)] <- init
  mean(vals)
}
