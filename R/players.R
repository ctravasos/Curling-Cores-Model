# Player registry: one ID per person across sources, so a player's Elo follows
# them from Grand Slams to Worlds to mixed doubles.
#
# Grand Slam players keep their numeric GSOC ID ("261"). World Curling players
# are matched to a GSOC player by name; unmatched World Curling players get an
# ID like "wcf:WRANA|R" (normalised surname | first initial).
#
# Name formats:
#   GSOC: "Isabella Wrana", "Hammy McMillan Jr."
#   WCF:  "WRANAA Isabella", "ZARDINI LACEDELLI Giulia" (surname in capitals first;
#         accents spelt out: AA = å, OE = ø/ö, AE = æ/ä, UE = ü)

norm_name <- function(x) {
  x <- iconv(x, "UTF-8", "ASCII//TRANSLIT", sub = "")
  x <- toupper(gsub("[^A-Za-z -]", "", x))
  x <- gsub("\\b(JR|SR|II|III)\\b", "", x)
  # Fold WCF's spelled-out accents and the transliterated forms onto one spelling
  x <- gsub("AA", "A", x); x <- gsub("OE", "O", x); x <- gsub("AE", "A", x); x <- gsub("UE", "U", x)
  gsub("[ -]+", "", x)
}

# WCF surname words are in capitals ("WRANAA", "VAN DORP", "McMILLAN"):
# a word is part of the surname if most of its letters are upper case.
is_surname_word <- function(w) {
  vapply(w, function(x) {
    l <- regmatches(x, gregexpr("[A-Za-zÀ-ÿ]", x))[[1]]
    length(l) >= 2 && mean(l == toupper(l)) > 0.6
  }, logical(1), USE.NAMES = FALSE)
}

# Key = normalised surname + "|" + first initial
gsoc_name_key <- function(full) {
  w <- strsplit(trimws(full), "\\s+")[[1]]
  w <- w[!toupper(gsub("\\.", "", w)) %in% c("JR", "SR", "II", "III")]
  if (length(w) < 2) return(paste0(norm_name(full), "|"))
  first <- w[1]; sur <- paste(w[-1], collapse = " ")
  paste0(norm_name(sur), "|", substr(norm_name(first), 1, 1))
}
wcf_name_key <- function(full) {
  w <- strsplit(trimws(full), "\\s+")[[1]]
  caps <- is_surname_word(w)
  sur <- if (any(caps)) paste(w[caps], collapse = " ") else w[1]
  first <- if (any(!caps)) w[!caps][1] else ""
  paste0(norm_name(sur), "|", substr(norm_name(first), 1, 1))
}

# Build the registry. gsoc_lu: GSOC line-ups (player_id, player); wcf_lu: WCF line-ups (player, team_noc).
# Returns list(gsoc = data.frame(player_id, key, name), wcf_map = named chr: WCF full name -> registry ID,
#              names = named chr: registry ID -> display name)
build_registry <- function(gsoc_lu, wcf_lu) {
  gp <- unique(gsoc_lu[, c("player_id", "player")])
  gp <- gp[!grepl("^Player [0-9]+$", gp$player), ]
  gp$key <- vapply(gp$player, gsoc_name_key, "")
  # If two different GSOC IDs share a key (same surname + initial), don't use the
  # key for matching. The same ID under two spellings ("Wranå"/"Wrana") is fine.
  ids_per_key <- tapply(gp$player_id, gp$key, function(x) length(unique(x)))
  dup <- names(ids_per_key)[ids_per_key > 1]
  gp <- gp[!duplicated(gp$key) | gp$key %in% dup, ]

  wp <- unique(wcf_lu$player[!is.na(wcf_lu$player) & !wcf_lu$player %in% c("-", "")])
  wkey <- vapply(wp, wcf_name_key, "")
  hit <- match(wkey, gp$key)
  hit[wkey %in% dup] <- NA
  ids <- ifelse(is.na(hit), paste0("wcf:", wkey), as.character(gp$player_id[hit]))
  wcf_map <- setNames(ids, wp)

  # Display names: GSOC style where known, else "Firstname Surname" from WCF
  pretty_wcf <- function(full) {
    w <- strsplit(full, "\\s+")[[1]]; caps <- is_surname_word(w)
    sur <- paste(tools::toTitleCase(tolower(w[caps])), collapse = " ")
    paste(c(w[!caps], sur), collapse = " ")
  }
  nm <- c(setNames(gp$player, as.character(gp$player_id)),
          setNames(vapply(wp[is.na(hit)], pretty_wcf, ""), ids[is.na(hit)]))
  nm <- nm[!duplicated(names(nm))]
  list(gsoc = gp, wcf_map = wcf_map, names = nm,
       matched = sum(!is.na(hit)), unmatched = sum(is.na(hit)))
}
