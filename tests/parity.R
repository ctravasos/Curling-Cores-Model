# Parity test: R engine (R/engine.R) vs browser engine (web/static/js/engine.js),
# for both formats (4-player and mixed doubles). Prices ~200 random game states
# per format both ways; fails if any probability differs by > 1e-4 (the
# concession table is exported rounded to 6 dp).
# Also checks the outright simulation: win probabilities sum to 1 and a much
# stronger team is the favourite.
# Needs Node.js on PATH. Run from the project root: Rscript tests/parity.R

for (f in c("gsoc", "engine", "ratings", "models")) source(file.path("R", paste0(f, ".R")))
models <- list(team = readRDS("data/processed/model.rds"),
               mixed = readRDS("data/processed/model_mixed.rds"))
site_json <- normalizePath("site/data/model.json", "/")
engine_js <- normalizePath("web/static/js/engine.js", "/")

set.seed(1)
n <- as.integer(Sys.getenv("PARITY_N", "60"))   # states per format (more = slower; R predict is the bottleneck)
for (fmt in names(models)) {
  M <- models[[fmt]]
  conc <- make_concede_fn(M$concede_model)
  bk <- isTRUE(M$blank_keeps)
  cases <- data.frame(edge = round(runif(n, -300, 300), 1), mid = round(runif(n, 1350, 1850), 1),
                      ends = sample(c(8L, 10L), n, TRUE), end = sample(1:11, n, TRUE),
                      a = sample(0:9, n, TRUE), b = sample(0:9, n, TRUE),
                      hammer = sample(c("a", "b", "none"), n, TRUE))
  cases$end <- pmin(cases$end, cases$ends + 1L)
  xe <- cases$end == cases$ends + 1L
  cases$b[xe] <- cases$a[xe]                                  # extra end only when tied
  cases$a[cases$end == 1] <- 0; cases$b[cases$end == 1] <- 0

  r_price <- function(x) {
    ra <- x$mid + x$edge / 2; rb <- x$mid - x$edge / 2; lvl <- x$mid - INIT_RATING
    da <- make_end_dist(M$end_model, ra - rb, lvl, x$ends); db <- make_end_dist(M$end_model, rb - ra, lvl, x$ends)
    run <- function(h) simulate_final(x$ends, list(end = x$end, a = x$a, b = x$b, hammer_a = h), da, db, conc,
                                      blank_keeps = bk)
    f <- if (x$hammer == "a") run(TRUE) else if (x$hammer == "b") run(FALSE) else 0.5 * run(TRUE) + 0.5 * run(FALSE)
    if (x$end == 1 && x$a == 0 && x$b == 0) f <- compress_margins(f, margin_shrink_for(M$end_model, x$ends))
    pr <- price_from_final(f, spreads = c(-2.5, -1.5, 1.5), totals = c(9.5, 10.5))
    c(pr$moneyline$prob[1], pr$spread$prob, pr$total$over, pr$exp_margin, pr$exp_total)
  }
  R <- t(sapply(seq_len(n), function(i) r_price(cases[i, ])))

  js <- tempfile(fileext = ".js"); cj <- tempfile(fileext = ".json"); out <- tempfile(fileext = ".json")
  jsonlite::write_json(cases, cj)
  writeLines(sprintf('
const E = require(%s); const fs = require("fs");
const data = JSON.parse(fs.readFileSync(%s, "utf8")); const cases = JSON.parse(fs.readFileSync(%s, "utf8"));
const M = data.models[%s];
const res = cases.map((x) => {
  const pr = E.priceGame(M, { a: x.mid + x.edge / 2, b: x.mid - x.edge / 2 },
    { end: x.end, a: x.a, b: x.b, hammer: x.hammer === "none" ? null : x.hammer }, { endsTotal: x.ends });
  return [pr.pA, pr.spread(-2.5), pr.spread(-1.5), pr.spread(1.5), pr.over(9.5), pr.over(10.5), pr.expMargin, pr.expTotal];
});
fs.writeFileSync(%s, JSON.stringify(res));',
    deparse(engine_js), deparse(site_json), deparse(normalizePath(cj, "/")), deparse(fmt),
    deparse(normalizePath(out, "/", FALSE))), js)
  stopifnot(system2("node", js) == 0)
  J <- do.call(rbind, lapply(jsonlite::fromJSON(out, simplifyVector = FALSE), unlist))

  d <- max(abs(R - J))
  cat(sprintf("Parity [%s]: %d states, max abs difference = %.2e\n", fmt, n, d))
  if (d > 1e-4) {
    i <- which(abs(R - J) == d, arr.ind = TRUE)[1, ]
    print(cases[i[1], ]); print(rbind(R = R[i[1], ], JS = J[i[1], ]))
    stop("R and JS engines disagree for ", fmt)
  }
}

# Outright sanity check on a synthetic 12-team event
js <- tempfile(fileext = ".js")
writeLines(sprintf('
const E = require(%s); const fs = require("fs");
const data = JSON.parse(fs.readFileSync(%s, "utf8"));
const teams = Array.from({ length: 12 }, (_, i) => ({ id: "t" + i, name: "T" + i, rating: i === 0 ? 1900 : 1500 }));
const games = [];
for (let i = 0; i < 12; i++) for (let j = 1; j <= 5; j++) { const k = (i + j) %% 12; if (i < k) games.push({ a: "t" + i, b: "t" + k, stage: "rr", winner: null }); }
const o = E.simulateTournament(data.models.team, { teams, games, format: { qualify: 6, byes: 2 } }, 4000, E.mulberry32(1));
const s = Object.values(o).reduce((a, r) => a + r.win, 0);
const fav = Object.entries(o).sort((a, b) => b[1].win - a[1].win)[0][0];
console.log("Outright check: sum(win) = " + s.toFixed(4) + ", favourite = " + fav + " (" + (100 * o.t0.win).toFixed(1) + "%%)");
if (Math.abs(s - 1) > 1e-9 || fav !== "t0") process.exit(1);', deparse(engine_js), deparse(site_json)), js)
stopifnot(system2("node", js) == 0)
cat("OK\n")
