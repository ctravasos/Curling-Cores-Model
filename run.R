# Curling Model: build and preview the website.
#
#   Rscript run.R update     download new / unfinished Grand Slam games
#   Rscript run.R build      fit the model and write the static site into site/
#   Rscript run.R serve      preview site/ at http://localhost:8000
#   Rscript run.R all        update + build
#
# Also works inside RStudio: source("run.R") then call update(), build(), serve().

for (f in c("gsoc", "wcf", "engine", "ratings", "models", "fit", "events", "export")) source(file.path("R", paste0(f, ".R")))

SITE_DIR <- "site"
WEB_DIR  <- "web"

update <- function() {
  if (!length(list.files(RAW_DIR, pattern = "\\.json$"))) {
    message("No cached games: downloading full history (one-time, ~10 min)")
    gsoc_download_range(1:1900)
  }
  gsoc_update()
  message("World Curling (mixed doubles) ...")
  wcf_update()
}

build <- function() {
  message("Parsing ...")
  d  <- gsoc_parse_all()
  cl <- gsoc_clean(d)
  message("Fitting on ", nrow(cl$games), " games ...")
  M  <- fit_all(cl)
  md <- wcf_parse_all()
  message("Fitting mixed doubles on ", sum(md$games$completed), " games ...")
  Mm <- fit_mixed(md)
  dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
  saveRDS(M, "data/processed/model.rds")
  saveRDS(Mm, "data/processed/model_mixed.rds")

  # Copy web/ -> site/, then write the data file
  unlink(SITE_DIR, recursive = TRUE)
  dir.create(SITE_DIR)
  file.copy(list.files(WEB_DIR, full.names = TRUE), SITE_DIR, recursive = TRUE)
  export_site_data(M, Mm, d, md, file.path(SITE_DIR, "data", "model.json"))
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
