# Curling Model: build and preview the website.
#
#   Rscript run.R update     download new / unfinished games (Grand Slam + World Curling)
#   Rscript run.R build      fit the model and write the static site into site/
#   Rscript run.R serve      preview site/ at http://localhost:8000
#   Rscript run.R all        update + build
#
# Also works inside RStudio: source("run.R") then call update(), build(), serve().

for (f in c("gsoc", "wcf", "curlit", "players", "engine", "ratings", "models", "fit", "events", "export")) source(file.path("R", paste0(f, ".R")))

SITE_DIR <- "site"
WEB_DIR  <- "web"

update <- function() {
  if (!length(list.files(RAW_DIR, pattern = "\\.json$"))) {
    message("No cached games: downloading full history (one-time, ~10 min)")
    gsoc_download_range(1:1900)
  }
  gsoc_update()
  message("World Curling (mixed doubles + 4-player) ...")
  wcf_update()
  message("World Curling results books (history) ...")
  curlit_update()
}

build <- function() {
  message("Parsing ...")
  d  <- gsoc_parse_all()
  cl <- gsoc_clean(d)
  wt  <- wcf_parse_all(WCF_TEAM)      # World Curling 4-player
  wm  <- wcf_parse_all(WCF_MIXED)     # World Curling mixed doubles
  wlu <- wcf_read_lineups()
  cb  <- curlit_parse_all()           # results-book history (Worlds, Olympics, continentals)
  if (!is.null(cb)) message("  results books: ", nrow(cb$games), " games, ", length(unique(cb$lineups$player)), " players")
  message("Fitting individual Elo: ", nrow(cl$games), " Grand Slam + ",
          sum(wt$games$completed), " World Curling 4-player + ", sum(wm$games$completed), " mixed doubles games (live) ...")
  fits <- fit_everything(cl, d, wt, wm, wlu, cb)
  message("  ", fits$registry$matched, " World Curling players matched to Grand Slam players")
  dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
  saveRDS(fits$team, "data/processed/model.rds")
  saveRDS(fits$mixed, "data/processed/model_mixed.rds")

  # Copy web/ -> site/, then write the data file
  unlink(SITE_DIR, recursive = TRUE)
  dir.create(SITE_DIR)
  file.copy(list.files(WEB_DIR, full.names = TRUE), SITE_DIR, recursive = TRUE)
  export_site_data(fits, d, wt, wm, file.path(SITE_DIR, "data", "model.json"))
  curlit_diagnostics(cb, file.path(SITE_DIR, "data", "diagnostics.json"))
  # Cache-busting build ID in the HTML so browsers pick up new JS/CSS
  build_id <- format(Sys.time(), "%Y%m%d%H%M")
  for (f in list.files(SITE_DIR, pattern = "\\.html$", recursive = TRUE, full.names = TRUE)) {
    x <- readLines(f, warn = FALSE, encoding = "UTF-8")
    writeLines(gsub("{{BUILD}}", build_id, x, fixed = TRUE), f, useBytes = TRUE)
  }
  file.create(file.path(SITE_DIR, ".nojekyll"))
  message("Site written to ", SITE_DIR, "/")
}

serve <- function(port = 8000) {
  message("Serving ", SITE_DIR, " at http://localhost:", port, "  (Ctrl+C / Esc to stop)")
  s <- httpuv::runStaticServer(SITE_DIR, port = port, background = FALSE)
}

if (!interactive()) {
  cmd <- commandArgs(TRUE)[1]
  switch(cmd %||% "",
    update = update(),
    build  = build(),
    serve  = serve(),
    all    = { update(); build() },
    stop("Usage: Rscript run.R update | build | serve | all"))
}
