# Curling Model

**Live site: [ctravasos.github.io/Curling-Cores-Model](https://ctravasos.github.io/Curling-Cores-Model/)**

Fair prices for curling **moneylines, spreads and totals**, pregame and live end by end. Built from game results
only; no sportsbook lines go in. A static site rebuilt automatically several times a day.

## What's on the site

- **Games**: every upcoming Grand Slam game with confirmed line-ups, priced pregame (hammer not yet decided = 50/50 blend).
- **Price a game**: pick any two teams or open an upcoming game, set first-end hammer, then fill in the linescore
  end by end. Moneyline, spreads (±1.5 to ±3.5) and totals update to the state after each completed end, alongside
  the pregame price and the full final-margin distribution. The state is in the URL, so a priced game can be shared.
- **Ratings**: team and player Elo, men and women.

## How it works

1. **Player Elo.** A team's rating is the average of the four players in its line-up, so substitutes and roster
   changes carry over. Every player on a side gets the same update, scaled by margin of victory; first-end hammer is
   in the expected score so the coin toss isn't credited as skill. All games count equally.
2. **End model.** Multinomial logit for the end result from the hammer team's side (steal 3+ … score 4+) given the
   rating gap.
3. **Concession model.** Logistic model for the trailing team shaking hands before each end, by deficit, ends left and
   hammer. About half of games end in a concession, so spreads and totals settle on the score at the handshake.
4. **Exact engine.** The state (end, both scores, hammer) is pushed forward end by end: a scorer gives up hammer, a
   blank keeps it, ties go to extra ends. The exact final-score distribution gives every price, as a probability and
   fair American odds.

The engine runs in the browser ([`web/static/js/engine.js`](web/static/js/engine.js)), a port of
[`R/engine.R`](R/engine.R); [`tests/parity.R`](tests/parity.R) checks both give the same prices on every build.

**Data**: [Grand Slam of Curling](https://www.thegrandslamofcurling.com) match JSON from October 2024: end-by-end
linescores, first-end hammer and line-ups with player IDs.

## Files

| File | What it does |
|---|---|
| [`R/gsoc.R`](R/gsoc.R) | downloads and parses games; infers concessions and hammer by end |
| [`R/ratings.R`](R/ratings.R) | player Elo |
| [`R/models.R`](R/models.R) | end model and concession model |
| [`R/engine.R`](R/engine.R) | exact final-score distribution, prices, American odds |
| [`R/fit.R`](R/fit.R), [`R/export.R`](R/export.R) | fit everything; write `site/data/model.json` for the browser |
| [`web/`](web/) | the site: HTML, CSS, browser engine and app |
| [`run.R`](run.R) | `update`, `build`, `serve` |
| [`Curling.Rmd`](Curling.Rmd) | research notebook: data checks, model diagnostics, benchmarks |
| [`.github/workflows/deploy.yml`](.github/workflows/deploy.yml) | scheduled rebuild and deploy to GitHub Pages |

## Running locally

```bash
Rscript run.R update   # first run downloads ~1,800 games (~10 min), then only new / unfinished ones
Rscript run.R build    # fits the model and renders the site into site/
Rscript run.R serve    # preview at http://localhost:8000
```

Needs R with `jsonlite` and `nnet` (plus `httpuv` for `serve`), and Node.js for the parity test.
