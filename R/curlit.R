# World Curling / CURLIT results books (PDF): the long individual-level history.
#
# https://curlit.com/results lists ~300 results books back to 2001 (Worlds,
# Olympics, European / Pan Continental, juniors, mixed doubles from 2014).
# Each game's "Game Results" page has the first-end hammer (LSFE *), the
# end-by-end linescore (X = conceded), and both line-ups by position with
# skip (S) / vice (V), plus substitution notes. That's what the live API lacks
# for earlier seasons.
#
# Books are text-extracted with pdftotext -layout (poppler; on GitHub Actions
# via apt) and parsed here. PDFs are large (20-40 MB), so only the extracted
# text is cached; the PDF is deleted after conversion.

CURLIT_BASE <- "https://curlit.com/"
CURLIT_DIR  <- "data/raw/curlit"

# Which books to load: competition prefixes and the earliest year. Covers the
# senior World / Olympic / continental events in 4-player and mixed doubles.
CURLIT_PREFIX <- c("WMCC", "WWCC", "WMDCC", "OWG", "ECC", "PCCC", "PACC", "OQE", "WQE",
                   "WMDQE", "CWC")
# Rolling history window: games from Jan 1 of the year HISTORY_YEARS ago (2014 in
# 2026, 2015 from Jan 2027, ...). Older books drop off automatically as years pass.
HISTORY_YEARS <- 12L
HISTORY_START <- as.Date(sprintf("%d-01-01", as.integer(format(Sys.Date(), "%Y")) - HISTORY_YEARS))
CURLIT_FROM   <- as.integer(format(HISTORY_START, "%Y"))   # books from this year; games cut at HISTORY_START

curlit_list_books <- function() {
  h <- wcf_get(paste0(CURLIT_BASE, "results"))
  if (is.null(h)) return(character(0))
  pdfs <- unique(regmatches(h, gregexpr('PDF/[^"]+ResultsBook[^"]*\\.pdf', h))[[1]])
  pre  <- sub("^PDF/([A-Za-z]+).*", "\\1", pdfs)
  yr   <- suppressWarnings(as.integer(sub("^PDF/[A-Za-z]+([0-9]{4}).*", "\\1", pdfs)))
  keep <- pre %in% CURLIT_PREFIX & !is.na(yr) & yr >= CURLIT_FROM &
          !grepl("B-Division|C-Division", pdfs)          # A-division only for continental events
  pdfs[keep]
}

# Download one book, convert to text, delete the PDF. Returns the .txt path.
curlit_fetch_text <- function(pdf_path, pdftotext = Sys.which("pdftotext")) {
  dir.create(CURLIT_DIR, recursive = TRUE, showWarnings = FALSE)
  base <- sub("\\.pdf$", "", basename(pdf_path))
  txt <- file.path(CURLIT_DIR, paste0(base, ".txt"))
  if (file.exists(txt)) return(txt)
  if (!nzchar(pdftotext)) stop("pdftotext not found (install poppler-utils)")
  tmp <- tempfile(fileext = ".pdf")
  old_to <- getOption("timeout"); options(timeout = max(600, old_to)); on.exit(options(timeout = old_to), add = TRUE)
  ok <- tryCatch({ utils::download.file(paste0(CURLIT_BASE, pdf_path), tmp, mode = "wb", quiet = TRUE); TRUE },
                 error = function(e) FALSE)
  if (!ok) return(NA_character_)
  system2(pdftotext, c("-layout", "-enc", "UTF-8", shQuote(tmp), shQuote(txt)), stdout = FALSE, stderr = FALSE)
  unlink(tmp)
  if (file.exists(txt)) txt else NA_character_
}

curlit_update <- function(pause = 1) {
  books <- curlit_list_books()
  have <- sub("\\.txt$", "", list.files(CURLIT_DIR, pattern = "\\.txt$"))
  todo <- books[!sub("\\.pdf$", "", basename(books)) %in% have]
  message("CURLIT results books: ", length(books), " in scope, ", length(todo), " to download")
  for (b in todo) { curlit_fetch_text(b); Sys.sleep(pause) }
  invisible(books)
}

# ---------------------------------------------------------------- parsing
BOOK_NAMES <- c(WMCC = "World Men's Curling Championship", WWCC = "World Women's Curling Championship",
                WMDCC = "World Mixed Doubles Curling Championship", OWG = "Olympic Winter Games",
                ECC = "European Curling Championships", PCCC = "Pan Continental Curling Championships",
                PACC = "Pacific-Asia Curling Championships", OQE = "Olympic Qualification Event",
                WQE = "World Qualification Event", WMDQE = "World Mixed Doubles Qualification Event",
                CWC = "Curling World Cup")
curlit_book_name <- function(book) {
  pre <- sub("^([A-Za-z]+).*", "\\1", book); yr <- sub("^[A-Za-z]+([0-9-]+).*", "\\1", book)
  nm <- BOOK_NAMES[pre]; if (is.na(nm)) nm <- pre
  paste(nm, yr)
}
# Olympic stage labels come in Italian / French / English; tidy to English
curlit_stage <- function(s) {
  if (!nzchar(s)) return(s)
  s <- tail(strsplit(s, " / ", fixed = TRUE)[[1]], 1)
  s <- sub("(?i)tour pr.liminaire, session ([0-9]+).*", "Session \\1", s, perl = TRUE)
  s <- sub("(?i)^demi-finale.*", "Semi-final", s, perl = TRUE)
  s <- sub("(?i)^(match pour la )?m.daille d'or.*", "Gold Medal Game", s, perl = TRUE)
  s <- sub("(?i)^(match pour la )?m.daille de bronze.*", "Bronze Medal Game", s, perl = TRUE)
  s <- sub(" - (piste|Sheet) [A-Z]$", "", s)
  trimws(s)
}
MONTHS <- c(JAN = 1, FEB = 2, MAR = 3, APR = 4, MAY = 5, JUN = 6, JUL = 7, AUG = 8,
            SEP = 9, OCT = 10, NOV = 11, DEC = 12)

parse_date_line <- function(x) {
  m <- regmatches(x, regexpr("(MON|TUE|WED|THU|FRI|SAT|SUN) [0-9]{1,2} [A-Z]{3} [0-9]{4}", x))
  if (!length(m)) return(as.Date(NA))
  p <- strsplit(m, " ")[[1]]
  as.Date(sprintf("%s-%02d-%02d", p[4], MONTHS[p[3]], as.integer(p[2])))
}

# Linescore token -> integer vector of end scores (NA = not played / conceded).
# Formats seen: "1000020100" (run together, 4-player), "3 0 1 0 4 1XX" (spaced),
# "0 0 0 2 0 0 1 0XX". Run-together digits are one end each (ends > 9 don't happen).
parse_ends <- function(s, n_ends) {
  s <- gsub("\\s+", " ", trimws(s))
  if (!nzchar(s)) return(rep(NA_integer_, n_ends))
  toks <- strsplit(s, " ")[[1]]
  chars <- unlist(lapply(toks, function(t) if (grepl("^[0-9X]+$", t)) strsplit(t, "")[[1]] else t))
  chars <- chars[chars %in% c(as.character(0:9), "X")]
  v <- suppressWarnings(as.integer(ifelse(chars == "X", NA, chars)))
  length(v) <- max(length(v), n_ends)
  v
}

# Player entry in the line-up block: "4 S MOUAT Bruce", "A WADDELL Kyle", "F GILL Tahli",
# "3 V SCHWARZ-VAN BERKEL Benoit", "1 McMILLAN Hammy". Surname = one or more words with
# mostly capitals; first name = one capitalised word. Single-space separated only, so
# the shot percentages in the next column (several spaces away) aren't swallowed.
# Newer poppler (GitHub's Ubuntu runner) pads the slot column: "4 S     JONES Jennifer",
# "2       BIRCHARD Shannon". Allow up to 8 spaces after the slot / role; name words
# stay single-spaced so the shot percentages further right aren't swallowed.
PLAYER_RE <- "(?<![A-Za-z0-9])([1-4AFM]) {1,8}(?:([SV]) {1,8})?((?:[A-Z][A-Za-z'\\-]*[A-Z][A-Za-z'\\-]* )+[A-Z][a-z][A-Za-z'\\-]*)(?![A-Za-z])"

# Find every player entry on each line; side = left or right of split_col
# (where the second team's column starts).
parse_lineup_lines <- function(lines, split_col) {
  out <- list()
  for (ln in lines) {
    m <- gregexpr(PLAYER_RE, ln, perl = TRUE)[[1]]
    if (m[1] == -1) next
    st <- attr(m, "capture.start"); ln_ <- attr(m, "capture.length")
    for (j in seq_along(m)) {
      slot <- substr(ln, st[j, 1], st[j, 1] + ln_[j, 1] - 1)
      role <- if (ln_[j, 2] > 0) substr(ln, st[j, 2], st[j, 2] + ln_[j, 2] - 1) else ""
      name <- trimws(substr(ln, st[j, 3], st[j, 3] + ln_[j, 3] - 1))
      if (grepl("Team Total|Shot Success|Time remaining|Last Stone", name)) next
      side <- if (m[j] < split_col - 2) "a" else "b"
      out[[length(out) + 1]] <- data.frame(side = side, slot = slot, role = role, player = name,
                                           stringsAsFactors = FALSE)
    }
  }
  if (!length(out)) return(NULL)
  out <- do.call(rbind, out)
  out[!duplicated(paste(out$side, out$slot, out$player)), ]
}

# Parse one book's text into games, ends and line-ups.
curlit_parse_book <- function(txt_file) {
  book <- sub("\\.txt$", "", basename(txt_file))
  x <- readLines(txt_file, warn = FALSE, encoding = "UTF-8")
  # Some books extract with stray non-UTF-8 bytes: replace them so regexes work
  bad <- !validUTF8(x)
  if (any(bad)) x[bad] <- iconv(x[bad], "latin1", "UTF-8", sub = " ")
  x <- gsub("\r", "", x)   # Windows line endings from some pdftotext builds
  starts <- grep("^\\s*Game Results\\s*$", x)
  if (!length(starts)) return(NULL)
  is_md <- grepl("MD|MxD", book) || any(grepl("^\\s*F\\s+[A-Z]", x[starts[1]:min(length(x), starts[1] + 40)]))
  games <- list(); ends <- list(); lus <- list()
  for (k in seq_along(starts)) {
    s <- starts[k]
    stop_at <- if (k < length(starts)) starts[k + 1] - 1 else min(length(x), s + 120)
    hdr <- x[max(1, s - 14):(s - 1)]
    body <- x[s:min(stop_at, s + 60)]

    date <- parse_date_line(paste(hdr, collapse = " "))
    # Division from the page header (combined books like the Olympics / World Cup
    # hold men, women and mixed doubles): a header token "Men" / "Women" / "Mixed Doubles"
    htok <- trimws(unlist(strsplit(hdr, "[[:space:]]{3,}")))
    page_div <- if (any(grepl("^Mixed Doubles$", htok))) "Mixed Doubles"
                else if (any(grepl("^Women$", htok))) "Women"
                else if (any(grepl("^Men$", htok))) "Men" else NA_character_
    stage_line <- trimws(hdr[grepl("Session|Draw|Round Robin|Semi|Final|Bronze|Gold|Qualification|Page Playoff|Tie", hdr) &
                             !grepl("Report Created|Legend", hdr)])
    stage <- if (length(stage_line)) gsub("\\s{2,}", " ", tail(stage_line, 1)) else ""
    stage <- sub(".*?((Round Robin )?Session [0-9]+|Draw [0-9]+|Semi-final|Gold Medal Game|Bronze Medal Game|Final|Qualification Game|Page Playoff[^-]*|Tie-?breaker).*", "\\1", stage, perl = TRUE)
    # Event name: the header phrase containing Championship / Olympic / Games ...
    # (it can share a line with the date or the event code)
    pieces <- trimws(gsub("\f", "", unlist(strsplit(hdr, "\\s{3,}"))))
    ev_hits <- pieces[grepl("Championship|Olympic Winter Games|Games|Qualification Event|Curling Cup|Grand Final", pieces) &
                      !grepl("Report Created|Legend|https?://|Page [0-9]|Stadium|Centre|Arena|Hall|Rink|Club", pieces)]
    event <- if (length(ev_hits)) ev_hits[which.max(nchar(ev_hits))] else curlit_book_name(book)
    # Olympic books are titled by venue on game pages: name them from the book code
    if (grepl("^OWG", book)) event <- curlit_book_name(book)
    # Trilingual Olympic stage labels: keep the English part ("... / Semi-final - Sheet D")
    stage <- curlit_stage(stage)

    hi <- grep("LSFE", body)[1]
    if (is.na(hi)) next
    n_ends <- if (grepl("\\b10\\b", body[hi])) 10L else 8L
    # Team lines: "NOC - Country" ; the linescore is on the same line or the next
    team_idx <- grep("^\\s*([0-9]+\\s+)?[A-Z]{3} - ", body)
    team_idx <- team_idx[team_idx > hi][1:2]
    if (any(is.na(team_idx))) next
    get_team <- function(i) {
      ln <- body[i]
      noc <- sub("^\\s*([0-9]+\\s+)?([A-Z]{3}) - .*", "\\2", ln)
      cty <- trimws(sub("^\\s*([0-9]+\\s+)?[A-Z]{3} - ([^*0-9X]*?)(\\s{2,}.*|\\*.*)?$", "\\2", ln))
      hammer <- grepl("\\*", ln)
      rest <- sub("^\\s*([0-9]+\\s+)?[A-Z]{3} - [^*0-9]*?(\\s{2,}|\\*)", "", ln)
      rest <- sub("\\*", "", rest)
      # total = last number on the line; linescore = everything before it
      tot <- suppressWarnings(as.integer(sub(".*\\s([0-9]+)\\s*$", "\\1", rest)))
      ls <- trimws(sub("\\s+[0-9]+\\s*$", "", rest))
      if (!grepl("[0-9X]", ls) || is.na(tot)) {   # linescore (and maybe *) on the following line
        nxt <- body[i + 1]
        if (!is.na(nxt) && !grepl("[A-Z]{3} - ", nxt) && grepl("[0-9]", nxt)) {
          if (grepl("\\*", nxt)) hammer <- TRUE
          nxt <- sub("\\*", "", nxt)
          tot2 <- suppressWarnings(as.integer(sub(".*\\s([0-9]+)\\s*$", "\\1", nxt)))
          ls <- trimws(sub("\\s+[0-9]+\\s*$", "", nxt)); if (!is.na(tot2)) tot <- tot2
        }
      }
      list(noc = noc, country = cty, hammer = hammer, ends = parse_ends(ls, n_ends), total = tot)
    }
    ta <- get_team(team_idx[1]); tb <- get_team(team_idx[2])
    if (is.na(ta$total) || is.na(tb$total)) next
    gid <- sprintf("CL:%s:%d", book, k)

    # Line-ups: the block after the linescore, down to "Team Total". The second
    # team's column starts where its "NOC - Country" header appears (the two
    # headers aren't always on one line); fall back to mid-page.
    from <- team_idx[2] + 1
    tt <- grep("Team Total", body); tt <- tt[tt > from][1]
    to <- if (is.na(tt)) min(length(body), from + 14) else tt
    block <- body[from:to]
    hb <- regexpr(sprintf("(?<=\\s)%s - ", tb$noc), block, perl = TRUE)
    split_col <- if (any(hb > 0)) min(hb[hb > 0]) else 70L
    lu <- parse_lineup_lines(block[!grepl("Team Total|Time remaining", block)], split_col)
    subs <- grep("replaced .* at the beginning of end", body, value = TRUE)

    hammer_a <- if (ta$hammer != tb$hammer) ta$hammer else NA
    n <- max(length(ta$ends), length(tb$ends))
    length(ta$ends) <- n; length(tb$ends) <- n
    played <- !is.na(ta$ends) & !is.na(tb$ends)
    games[[length(games) + 1]] <- data.frame(
      match_id = gid, book = book, date = date, event = event, stage = stage,
      group = if (!is.na(page_div)) page_div else if (is_md) "Mixed Doubles" else NA_character_,
      team_a_id = ta$noc, team_b_id = tb$noc, team_a = ta$country, team_b = tb$country,
      score_a = ta$total, score_b = tb$total, hammer_a_e1 = hammer_a,
      n_reg_ends = n_ends, completed = TRUE, has_linescore = any(played),
      conceded_game = any(played) && max(which(played)) < n_ends && ta$total != tb$total,
      n_subs = length(subs), stringsAsFactors = FALSE)
    if (any(played)) ends[[length(ends) + 1]] <- data.frame(match_id = gid, end = which(played),
        extra = which(played) > n_ends, pts_a = ta$ends[played], pts_b = tb$ends[played], played = TRUE)
    if (!is.null(lu)) { lu$match_id <- gid; lu$team_noc <- ifelse(lu$side == "a", ta$noc, tb$noc); lus[[length(lus) + 1]] <- lu }
  }
  list(games = do.call(rbind, games), ends = do.call(rbind, ends), lineups = do.call(rbind, lus))
}

# Parse every cached book. Division (men/women/mixed) from the book name or the
# line-up slots (F/M = mixed doubles).
curlit_parse_all <- function(dir = CURLIT_DIR) {
  fs <- list.files(dir, pattern = "\\.txt$", full.names = TRUE)
  parts <- lapply(fs, function(f) tryCatch(curlit_parse_book(f), error = function(e) {
    message("  parse failed: ", basename(f), ": ", conditionMessage(e)); NULL }))
  parts <- Filter(Negate(is.null), parts)
  g <- do.call(rbind, lapply(parts, `[[`, "games"))
  e <- do.call(rbind, lapply(parts, `[[`, "ends"))
  l <- do.call(rbind, lapply(parts, `[[`, "lineups"))
  if (is.null(g)) return(NULL)
  # Drop games before the history window
  old <- g$match_id[!is.na(g$date) & g$date < HISTORY_START]
  g <- g[!g$match_id %in% old, ]; e <- e[!e$match_id %in% old, ]; l <- l[!l$match_id %in% old, ]
  md_ids <- unique(l$match_id[l$slot %in% c("F", "M")])
  g$group[g$match_id %in% md_ids] <- "Mixed Doubles"
  women <- grepl("WWCC|_Women|Women", g$book)
  g$group[is.na(g$group)] <- ifelse(women[is.na(g$group)], "Women", "Men")
  g$pool <- ifelse(g$group == "Mixed Doubles", "mixed", tolower(g$group))
  # Olympic / combined books hold men, women and mixed doubles: use line-up names'
  # pool where the book name doesn't say (resolved later against the registry)
  list(games = g, ends = e, lineups = l)
}

# Build diagnostics (written next to the site so a remote build can be checked):
# books on disk, games / line-ups parsed per book, and the first lines around a
# "Game Results" page for books that parsed nothing.
curlit_diagnostics <- function(cb, path, dir = CURLIT_DIR) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  fs <- list.files(dir, pattern = "[.]txt$", full.names = TRUE)
  books <- sub("[.]txt$", "", basename(fs))
  g <- if (!is.null(cb)) table(cb$games$book) else integer(0)
  lu <- if (!is.null(cb)) tapply(cb$lineups$match_id, sub("^CL:([^:]+):.*$", "\\1", cb$lineups$match_id),
                                 function(x) length(unique(x))) else integer(0)
  per_book <- lapply(books, function(b) list(book = b, size = file.size(fs[books == b]),
    games = unname(as.integer(g[b] %|NA|% 0L)), games_with_lineups = unname(as.integer(lu[b] %|NA|% 0L))))
  # Books where games parse but line-ups don't (the GitHub / newer-poppler case):
  # include the raw text around a few game pages
  no_lu <- books[vapply(per_book, function(x) x$games > 0 && x$games_with_lineups == 0, logical(1))]
  lu_samples <- lapply(head(no_lu, 2), function(b) {
    x <- readLines(fs[books == b], warn = FALSE)
    i <- grep("Game Results", x)
    lapply(head(i, 2), function(k) x[k:min(length(x), k + 22)])
  })
  names(lu_samples) <- head(no_lu, 2)
  empty <- books[vapply(per_book, function(x) x$games == 0, logical(1))]
  samples <- lapply(head(empty, 3), function(b) {
    x <- readLines(fs[books == b], warn = FALSE, n = 4000)
    i <- grep("Game Results", x)[1]
    list(book = b, n_lines = length(x), game_results_found = !is.na(i),
         sample = if (is.na(i)) head(x, 40) else x[max(1, i - 15):min(length(x), i + 25)])
  })
  jsonlite::write_json(list(pdftotext = tryCatch(system2(Sys.which("pdftotext"), "-v", stdout = TRUE, stderr = TRUE)[1],
                                                 error = function(e) NA),
                            n_books = length(books), n_games = sum(g), books = per_book, empty_samples = samples,
                            lineup_samples = lu_samples),
                       path, auto_unbox = TRUE, pretty = TRUE)
}
`%|NA|%` <- function(a, b) if (length(a) == 0 || is.na(a)) b else a
