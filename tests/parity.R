# Parity test: R engine (R/engine.R) vs browser engine (web/static/js/engine.js).
# Prices ~200 random game states both ways and fails if any probability differs by > 1e-4 (concession table is exported rounded to 6 dp).
# Needs Node.js on PATH. Run from the project root: Rscript tests/parity.R

for (f in c("gsoc", "engine", "ratings", "models")) source(file.path("R", paste0(f, ".R")))
M <- readRDS("data/processed/model.rds")
conc <- make_concede_fn(M$concede_model)

set.seed(1)
n <- 200
cases <- data.frame(edge = round(runif(n, -300, 300), 1), end = sample(1:9, n, TRUE),
                    a = sample(0:9, n, TRUE), b = sample(0:9, n, TRUE),
                    hammer = sample(c("a", "b", "none"), n, TRUE))
cases$b[cases$end == 9] <- cases$a[cases$end == 9]          # extra end only when tied
cases$a[cases$end == 1] <- 0; cases$b[cases$end == 1] <- 0

r_price <- function(x) {
  ra <- 1500 + x$edge / 2; rb <- 1500 - x$edge / 2
  da <- make_end_dist(M$end_model, ra - rb); db <- make_end_dist(M$end_model, rb - ra)
  run <- function(h) simulate_final(8, list(end = x$end, a = x$a, b = x$b, hammer_a = h), da, db, conc)
  f <- if (x$hammer == "a") run(TRUE) else if (x$hammer == "b") run(FALSE) else 0.5 * run(TRUE) + 0.5 * run(FALSE)
  pr <- price_from_final(f, spreads = c(-2.5, -1.5, 1.5), totals = c(9.5, 10.5))
  c(pr$moneyline$prob[1], pr$spread$prob, pr$total$over, pr$exp_margin, pr$exp_total)
}
R <- t(sapply(seq_len(n), function(i) r_price(cases[i, ])))

js <- tempfile(fileext = ".js"); cj <- tempfile(fileext = ".json"); out <- tempfile(fileext = ".json")
jsonlite::write_json(cases, cj)
writeLines(sprintf('
const E = require(%s); const fs = require("fs");
const data = JSON.parse(fs.readFileSync(%s, "utf8")); const cases = JSON.parse(fs.readFileSync(%s, "utf8"));
const res = cases.map((x) => {
  const pr = E.priceGame(data, { a: 1500 + x.edge / 2, b: 1500 - x.edge / 2 },
    { end: x.end, a: x.a, b: x.b, hammer: x.hammer === "none" ? null : x.hammer });
  return [pr.pA, pr.spread(-2.5), pr.spread(-1.5), pr.spread(1.5), pr.over(9.5), pr.over(10.5), pr.expMargin, pr.expTotal];
});
fs.writeFileSync(%s, JSON.stringify(res));',
  deparse(normalizePath("web/static/js/engine.js", "/")), deparse(normalizePath("site/data/model.json", "/")),
  deparse(normalizePath(cj, "/")), deparse(normalizePath(out, "/", FALSE))), js)
stopifnot(system2("node", js) == 0)
J <- do.call(rbind, jsonlite::fromJSON(out, simplifyVector = FALSE) |> lapply(unlist))

d <- max(abs(R - J))
cat(sprintf("Parity: %d states, max abs difference = %.2e\n", n, d))
if (d > 1e-4) { i <- which(abs(R - J) == d, arr.ind = TRUE)[1, ]; print(cases[i[1], ]); print(rbind(R = R[i[1], ], JS = J[i[1], ])); stop("R and JS engines disagree") }
cat("OK\n")
