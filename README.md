# Curling Model

**Live site: [ctravasos.github.io/Curling-Cores-Model](https://ctravasos.github.io/Curling-Cores-Model/)**

Fair prices for curling **moneylines, spreads, totals and tournament outrights**, pregame and live end by end, for
men's, women's and **mixed doubles**. Built from game results only; no sportsbook lines go in. A static site rebuilt
automatically several times a day.

## What's on the site

- **Tournaments**: pick an event (live, upcoming or recent). Each event page leads with **outrights**: every team's chance
  to make the playoffs, reach the semis and final, and win, as probability and fair American odds, from 10,000
  simulations of the rest of the event. Below that, every game by day with pregame prices (or the final score).
- **Price a game**: pick any two teams or open an upcoming game, set first-end hammer, then fill in the linescore
  end by end. Moneyline, spreads (±1.5 to ±3.5) and totals update to the state after each completed end, alongside
  the pregame price and the full final-margin distribution. The state is in the URL, so a priced game can be shared.
- **Ratings**: a Teams tab (club teams, mixed doubles pairs) and an Individuals tab: every player's Elo, filterable by
  country and pool. Tick up to four players (two for mixed doubles) to build a custom team, see its rating, and price
  it against any team.
- **International events**: until a country's line-up is confirmed, it's assumed to be the country's four
  highest-rated active players (best woman + best man in mixed doubles).

## How it works

1. **Individual Elo everywhere.** Every player has their own rating; a team (club team, country, mixed doubles pair) is
   the average of its confirmed line-up. Players are linked across the Grand Slam and World Curling feeds by name, so a
   rating follows a player from the Slams to the Worlds. Recency in 4-year blocks: the last 4 years count fully,
   5-8 years ago half, 9-12 years ago a quarter. Mixed doubles rating = 2/3 doubles results + 1/3 4-player rating. Every player on a side gets the same update, scaled by margin of victory; first-end hammer is
   in the expected score so the coin toss isn't credited as skill. All games count equally.
2. **End model.** Multinomial logit for the end result from the hammer team's side (steal 3+ … score 4+) given the
   rating gap.
3. **Concession model.** Logistic model for the trailing team shaking hands before each end, by deficit, ends left and
   hammer. About half of games end in a concession, so spreads and totals settle on the score at the handshake.
4. **Exact engine.** The state (end, both scores, hammer) is pushed forward end by end: a scorer gives up hammer; a
   blank keeps it in 4-player but passes it in mixed doubles; ties go to extra ends. The exact final-score distribution
   gives every price, as a probability and fair American odds.
5. **Outrights.** Remaining round-robin games are drawn from the engine's win probabilities (finished results locked in),
   standings decide the playoff field, and the bracket is played out. The format (how many qualify, byes, pools) is
   read from each event's schedule.
6. **Mixed doubles** has its own Elo, end model and concession model. The World Curling feed has no athlete names, so
   each country's pair is rated as one team.

The engine runs in the browser ([`web/static/js/engine.js`](web/static/js/engine.js)), a port of
[`R/engine.R`](R/engine.R); [`tests/parity.R`](tests/parity.R) checks both give the same prices on every build.

**Data**: [Grand Slam of Curling](https://www.thegrandslamofcurling.com) match JSON from October 2024 (end-by-end
linescores, first-end hammer, line-ups with player IDs), and the [World Curling](https://livescores.worldcurling.org)
live-scoring API (current season, with per-game line-ups), and the [CURLIT results books](https://curlit.com/results)
for history over a rolling 12-year window, currently 2014 on (World Championships, Olympics, European / Pan Continental, qualifiers, mixed
doubles), parsed for linescores, first-end hammer and full line-ups. About 4,700 4-player and 2,000 mixed doubles
games are rated, over 1,300 players.

## Files

| File | What it does |
|---|---|
| [`R/gsoc.R`](R/gsoc.R) | Grand Slam: downloads and parses games; infers concessions and hammer by end |
| [`R/wcf.R`](R/wcf.R) | World Curling mixed doubles: downloads sessions and schedules, parses games |
| [`R/curlit.R`](R/curlit.R) | World Curling results books (PDF): download, text-extract, parse games and line-ups |
| [`R/players.R`](R/players.R) | player registry: links World Curling names to Grand Slam player IDs |
| [`R/events.R`](R/events.R) | groups games into tournaments and reads each event's playoff format |
| [`R/ratings.R`](R/ratings.R) | player Elo |
| [`R/models.R`](R/models.R) | end model and concession model |
| [`R/engine.R`](R/engine.R) | exact final-score distribution, prices, American odds |
| [`R/fit.R`](R/fit.R), [`R/export.R`](R/export.R) | fit both formats; write `site/data/model.json` for the browser |
| [`web/`](web/) | the site: HTML, CSS, browser engine and app |
| [`run.R`](run.R) | `update`, `build`, `serve` |
| [`Curling.Rmd`](Curling.Rmd) | research notebook: data checks, model diagnostics, benchmarks |
| [`.github/workflows/deploy.yml`](.github/workflows/deploy.yml) | scheduled rebuild and deploy to GitHub Pages |

## Running locally

```bash
Rscript run.R update   # first run downloads ~1,800 Grand Slam games + mixed doubles (~15 min), then only new / unfinished
Rscript run.R build    # fits the model and renders the site into site/
Rscript run.R serve    # preview at http://localhost:8000
```

Needs R with `jsonlite` and `nnet` (plus `httpuv` for `serve`), `pdftotext` (poppler) for the results books, and
Node.js for the parity test.
