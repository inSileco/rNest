# Extract the species information and nesting parameters printed in the species
# accounts of:
#
#   Rousseu, F. and B. Drolet. 2017. The nesting phenology of birds in Canada.
#   Canadian Wildlife Service, Technical Report Series No. 533. Québec Region.
#   https://publications.gc.ca/site/eng/9.843360/publication.html
#
# The species accounts (Part 2) are scanned images, so their text is read with
# OCR (tesseract). Each page holds two accounts. For each one, the script reads:
#
# * the header bar: English name, scientific name, 4-letter code(s), nesting
#   habitat(s) (Fo = forest, Op = open, We = wetland) and federal protection
#   (Fed / NFed), e.g. "American Robin  Turdus migratorius  AMRO  Fo/Op - Fed";
# * the code under the map with the parameters used for the backcalculations,
#   e.g. "C3-MC3-I13-R15-Slast-L1":
#     C  estimated clutch size                        -> nesting_parameters_subset$clutch
#     MC minimum clutch size (below = still laying)   -> nesting_parameters_subset$cmin
#     I  incubation period (days)                     -> nesting_parameters_subset$incub
#     R  rearing period in the nest (days)            -> nesting_parameters_subset$rearing
#     S  onset of incubation: S1, S2... (egg number), -> nesting_parameters_subset$start
#        Sblast (penultimate egg, 998), Slast (last egg, 999)
#     L  laying interval (days)                       -> nesting_parameters_subset$laying
#
# Checks: English names are matched against the report's (text) index of
# species, codes and scientific names against `birdgroupings`, the parameter
# code is read with two OCR settings and values are range-checked. Problems are
# listed in the `check` column, and an image of the header and parameter code of
# each flagged account is saved in REVIEW_DIR to check it by eye.
#
# Run from the package root, with the report saved as PDF_FILE:
#   Rscript inst/nesting_parameters/from_ocr.R

library(cli)
library(pdftools)
library(magick)
library(tesseract)


# ---- Settings ---------------------------------------------------------------
# Local copy of the report (git-ignored).
PDF_FILE <- file.path("inst", "nesting_parameters", "Rousseau_Drolet.pdf")
OUTPUT <- file.path("inst", "nesting_parameters", "nesting_parameters_ocr.csv")
# Images of the flagged accounts (git-ignored; emptied at each run).
REVIEW_DIR <- file.path("inst", "nesting_parameters", "review")
# Restrict to some PDF pages (e.g. for testing); NULL = all species accounts.
PAGES <- NULL

# Layout of a species account page, in pixels of the 150 dpi scan
# (page = 1275 x 1650). The bottom account is the top one shifted down by
# SLOT_OFFSET. Crops are enlarged UPSCALE times before OCR.
HEADER_BOX <- c(x0 = 152, y0 = 148, x1 = 980, y1 = 190)
PARAM_BOX <- c(x0 = 160, y0 = 575, x1 = 360, y1 = 601)
SLOT_OFFSET <- 636
PARAM_SHIFTS <- c(0, 6, -6, 10, -10) # vertical shifts tried for the parameter code
UPSCALE <- 2
# OCR settings tried in turn for the header (scale, tesseract page segmentation
# mode); the reading with the fewest problems is kept.
HEADER_SETTINGS <- list(c(2, 7), c(3, 7), c(3, 13))
# Species codes misread by the OCR, checked by eye in the report (as read = as
# printed). `header_ocr` keeps the reading.
CODE_FIXES <- c(BINW = "BTNW") # Black-throated Green Warbler, p. 274

# ---- Report -----------------------------------------------------------------
if (!file.exists(PDF_FILE)) {
  cli_abort(c(
    "Report not found: {.file {PDF_FILE}}.",
    "i" = "Run the script from the package root, with the report saved there."
  ))
}
cli_progress_step("Reading the text of {.file {PDF_FILE}}")
txt <- pdf_text(PDF_FILE)

# Species account pages are images whose only text is the page number.
account_pages <- which(grepl("^\\s*\\d+\\s*$", txt))
if (!is.null(PAGES)) {
  account_pages <- intersect(account_pages, PAGES)
}
report_page <- as.integer(trimws(txt[account_pages]))

# Index of species (text), from its heading to the references. The heading
# also appears in the table of contents, hence the last match.
idx_start <- tail(grep("PHYLOGENETICAL INDEX", txt), 1)
idx_end <- grep("^\\s*REFERENCES", txt)
idx_end <- idx_end[idx_end > idx_start][1] - 1
idx_lines <- unlist(strsplit(txt[idx_start:idx_end], "\n"))
idx_m <- unlist(regmatches(
  idx_lines,
  gregexpr(
    "[A-Z][A-Za-z'’ -]*?[A-Za-z'’]\\s*\\.{2,}\\s*\\d{1,3}",
    idx_lines,
    perl = TRUE
  )
))
index <- data.frame(
  english = trimws(sub("\\s*\\.{2,}.*$", "", idx_m)),
  page = as.integer(sub("^.*\\.\\s*", "", idx_m)),
  stringsAsFactors = FALSE
)

# Reference codes and scientific names, if run from the package root.
bg <- NULL
if (file.exists("data/birdgroupings.rda")) {
  e <- new.env()
  load("data/birdgroupings.rda", envir = e)
  bg <- e$birdgroupings[, c("Species_ID", "English_Name", "Scientific_Name")]
}

# ---- OCR helpers ------------------------------------------------------------
eng_line <- tesseract("eng", options = list(tessedit_pageseg_mode = 7))
eng_param <- tesseract(
  "eng",
  options = list(
    tessedit_pageseg_mode = 7,
    tessedit_char_whitelist = "CMIRSLblast0123456789-"
  )
)

crop_box <- function(img, box, dy = 0, scale = UPSCALE) {
  im <- image_crop(
    img,
    geometry_area(
      box[["x1"]] - box[["x0"]],
      box[["y1"]] - box[["y0"]],
      box[["x0"]],
      box[["y0"]] + dy
    )
  )
  image_resize(im, sprintf("%d%%", 100 * scale))
}

# Typical OCR slips in scientific names: a stray character before the genus
# ("WNycticorax", "7Tympanuchus"), "l" for "I" ("lxobrychus"), "/" or "|" for
# "l" ("Ste/gidopteryx"), a capital in the epithet ("Calliope").
clean_scientific <- function(genus, epithet) {
  genus <- chartr("/|", "ll", genus)
  genus <- sub("^l(?=[a-z])", "I", genus, perl = TRUE)
  genus <- sub("^.*?([A-Z][a-z]+)$", "\\1", genus)
  epithet <- tolower(chartr("/|", "ll", epithet))
  paste(genus, epithet)
}

# Header bar. Its fields are laid out one after the other, so they are found
# from the end: protection (Fed/NFed), habitat(s), code(s), then the two words
# of the scientific name; the rest is the English name.
parse_header <- function(w) {
  tok <- w$word
  out <- data.frame(
    english = NA_character_,
    scientific_name = NA_character_,
    species_code = NA_character_,
    habitat = NA_character_,
    protection = NA_character_,
    header_ocr = paste(tok, collapse = " "),
    header_conf = round(min(w$confidence)),
    stringsAsFactors = FALSE
  )
  # "We-Fed" read as one word: split it; "FolOp" is "Fo/Op".
  tok <- unlist(lapply(tok, function(x) {
    if (grepl("fed$", x, ignore.case = TRUE)) strsplit(x, "[-–—~]+")[[1]] else x
  }))
  tok <- gsub("(?i)(fo|op|we)[l|1I](?=(fo|op|we))", "\\1/", tok, perl = TRUE)
  # Stray punctuation around words ("BTBW_", "Fo/Op-", "/Pheucticus").
  tok <- gsub("^[^[:alnum:]]+|[^[:alnum:]]+$", "", tok)
  tok <- tok[nzchar(tok)]
  ip <- tail(grep("^n?fed$", tok, ignore.case = TRUE), 1)
  if (length(ip)) {
    out$protection <- if (grepl("^n", tok[ip], ignore.case = TRUE)) {
      "NFed"
    } else {
      "Fed"
    }
    tok <- tok[seq_len(ip - 1)]
  }
  is_hab <- grepl("^(fo|op|we)(/(fo|op|we))*$", tok, ignore.case = TRUE)
  ih <- which(is_hab)
  if (length(ih)) {
    ih <- ih[ih > max(which(!is_hab)) | ih == max(ih)]
    hab <- strsplit(tolower(paste(tok[ih], collapse = "/")), "/")[[1]]
    out$habitat <- paste(
      paste0(toupper(substring(hab, 1, 1)), substring(hab, 2)),
      collapse = "/"
    )
    tok <- tok[seq_len(min(ih) - 1)]
  }
  if (length(tok)) {
    out$species_code <- toupper(tok[length(tok)])
    tok <- tok[-length(tok)]
  }
  if (length(tok) >= 2) {
    n <- length(tok)
    out$scientific_name <- clean_scientific(tok[n - 1], tok[n])
    tok <- tok[seq_len(n - 2)]
  }
  out$english <- paste(tok, collapse = " ")
  out
}

header_problems <- function(h, cand) {
  c(
    is.na(h$species_code) || !grepl("^[A-Z]{4}(/[A-Z]{4})*$", h$species_code),
    is.na(h$habitat),
    is.na(h$protection),
    is.na(h$scientific_name) ||
      !grepl("^[A-Z][a-z]+ [a-z]+$", h$scientific_name),
    !length(cand) || min(adist(h$english, cand, ignore.case = TRUE)) > 2
  )
}

# Read the header with each setting in turn until a reading has no problem;
# keep the reading with the fewest. `cand`: English names of the page (index).
header_engines <- lapply(HEADER_SETTINGS, function(st) {
  tesseract("eng", options = list(tessedit_pageseg_mode = st[2]))
})
read_header <- function(im, cand) {
  best <- NULL
  for (k in seq_along(HEADER_SETTINGS)) {
    st <- HEADER_SETTINGS[[k]]
    w <- ocr_data(
      image_resize(im, sprintf("%d%%", 100 * st[1])),
      engine = header_engines[[k]]
    )
    w <- w[grepl("[[:alnum:]]", w$word), ]
    if (nrow(w) < 4) {
      next
    }
    h <- parse_header(w)
    h$n_problems <- sum(header_problems(h, cand))
    if (is.null(best) || h$n_problems < best$n_problems) {
      best <- h
    }
    if (best$n_problems == 0) {
      break
    }
  }
  best # NULL: empty slot
}

# Parameter code, e.g. "C3-MC3-I13-R15-Slast-L1". OCR often reads "I13" as
# "113" or "13"; no incubation lasts 100 days or more, so a 3-digit value
# starting with 1 is an I read as 1. If the strict pattern fails, a looser one
# skips stray characters (e.g. "MCS5") and the row is flagged.
parse_params <- function(x) {
  out <- c(
    clutch = NA,
    cmin = NA,
    incub = NA,
    rearing = NA,
    start = NA,
    laying = NA
  )
  attr(out, "loose") <- FALSE
  x <- gsub("\\s+", "", chartr("Oo", "00", x))
  strict <- "C(\\d+)-?MC(\\d+)-?([Il1|]?\\d+)-?R(\\d+)-?S(blast|last|\\d+)-?L(\\d+)"
  loose <- "C\\D?(\\d+)\\D*MC\\D?(\\d+)\\D*?([Il1|]?\\d+)\\D*R\\D?(\\d+)\\D*S(blast|last|\\d+)\\D*L\\D?(\\d+)"
  m <- regmatches(x, regexec(strict, x))[[1]]
  if (!length(m)) {
    m <- regmatches(x, regexec(loose, x))[[1]]
    attr(out, "loose") <- length(m) > 0
  }
  if (!length(m)) {
    return(out)
  }
  inc <- gsub("\\D", "", m[4])
  if (nchar(inc) == 3 && startsWith(inc, "1")) {
    inc <- substring(inc, 2)
  }
  out[] <- c(m[2], m[3], inc, m[5], m[6], m[7])
  out
}

start_code <- function(x) {
  ifelse(
    x == "last",
    999,
    ifelse(x == "blast", 998, suppressWarnings(as.numeric(x)))
  )
}

# ---- Read every account -----------------------------------------------------
rows <- list()
crops <- list() # header + parameter images, for the review folder
cli_progress_done()
cli_progress_bar(
  "OCR of species accounts",
  total = length(account_pages),
  format = "{cli::pb_name} {cli::pb_bar} {cli::pb_current}/{cli::pb_total} pages | ETA: {cli::pb_eta}"
)
for (i in seq_along(account_pages)) {
  pg <- account_pages[i]
  cli_progress_update()
  img <- image_read(pdf_render_page(PDF_FILE, page = pg, dpi = 150))
  cand <- index$english[index$page == report_page[i]]
  for (slot in 1:2) {
    dy <- (slot - 1) * SLOT_OFFSET
    him <- crop_box(img, HEADER_BOX, dy, scale = 1)
    hdr <- read_header(him, cand)
    if (is.null(hdr)) {
      next
    }
    hdr$n_problems <- NULL
    him <- image_resize(him, sprintf("%d%%", 100 * UPSCALE)) # for the review image
    # The code is sometimes a few pixels higher or lower: shift the box until
    # it can be read.
    for (shift in PARAM_SHIFTS) {
      pim <- crop_box(img, PARAM_BOX, dy + shift)
      p1 <- trimws(ocr(pim, engine = eng_param))
      p2 <- trimws(ocr(pim, engine = eng_line))
      v1 <- parse_params(p1)
      v2 <- parse_params(p2)
      if (!anyNA(v1) || !anyNA(v2) || grepl("CNA", p2)) {
        break
      }
    }
    check <- character()
    if (grepl("CNA", p2)) {
      check <- c(check, "no parameters in the report (NA)")
    } else if (anyNA(v1) && !anyNA(v2)) {
      v1 <- v2
      check <- c(check, "parameters read with the second OCR setting only")
    } else if (!anyNA(v1) && !anyNA(v2) && !identical(c(v1), c(v2))) {
      check <- c(check, "the two OCR readings of the parameters differ")
    }
    if (isTRUE(attr(v1, "loose"))) {
      check <- c(check, "stray characters in the parameter code")
    }
    rows[[length(rows) + 1]] <- data.frame(
      pdf_page = pg,
      report_page = report_page[i],
      slot = slot,
      hdr,
      clutch = as.integer(v1[["clutch"]]),
      cmin = as.integer(v1[["cmin"]]),
      incub = as.integer(v1[["incub"]]),
      rearing = as.integer(v1[["rearing"]]),
      start = ifelse(is.na(v1[["start"]]), NA, paste0("S", v1[["start"]])),
      start_code = start_code(v1[["start"]]),
      laying = as.integer(v1[["laying"]]),
      params_ocr = p1,
      params_ocr_alt = p2,
      check = paste(check, collapse = "; "),
      stringsAsFactors = FALSE
    )
    crops[[length(rows)]] <- image_append(c(him, pim), stack = TRUE)
  }
}
cli_progress_done()
res <- do.call(rbind, rows)
cli_progress_step("Checking {nrow(res)} species accounts")

# ---- Checks -----------------------------------------------------------------
add_check <- function(i, msg) {
  res$check[i] <<- ifelse(
    nzchar(res$check[i]),
    paste(res$check[i], msg, sep = "; "),
    msg
  )
}

# English name: use the index spelling of the closest name listed on that page.
res$english_ocr <- res$english
for (i in seq_len(nrow(res))) {
  cand <- index$english[index$page == res$report_page[i]]
  if (!length(cand)) {
    add_check(i, "page not in the species index")
    next
  }
  d <- adist(res$english[i], cand, ignore.case = TRUE)[1, ]
  if (min(d) <= max(2, 0.25 * nchar(res$english[i]))) {
    res$english[i] <- cand[which.min(d)]
  } else {
    add_check(i, "English name not found in the index")
  }
}

misread <- res$species_code %in% names(CODE_FIXES)
res$species_code[misread] <- unname(CODE_FIXES[res$species_code[misread]])

malformed <- function(x, pattern) is.na(x) | !grepl(pattern, x)
for (i in which(malformed(res$species_code, "^[A-Z]{4}(/[A-Z]{4})*$"))) {
  add_check(i, "species code malformed")
}
for (i in which(malformed(res$habitat, "^(Fo|Op|We)(/(Fo|Op|We))*$"))) {
  add_check(i, "habitat not read")
}
for (i in which(is.na(res$protection))) {
  add_check(i, "protection not read")
}
for (i in which(malformed(res$scientific_name, "^[A-Z][a-z]+ [a-z]+$"))) {
  add_check(i, "scientific name malformed")
}

if (!is.null(bg)) {
  for (i in seq_len(nrow(res))) {
    codes <- strsplit(res$species_code[i], "/", fixed = TRUE)[[1]]
    if (!all(codes %in% bg$Species_ID)) {
      add_check(i, "species code not in birdgroupings")
    } else {
      sci <- bg$Scientific_Name[bg$Species_ID == codes[1]]
      if (!res$scientific_name[i] %in% sci) {
        add_check(
          i,
          paste0("scientific name differs from birdgroupings (", sci[1], ")")
        )
      }
    }
  }
}

for (i in which(is.na(res$clutch) & !grepl("(NA)", res$check, fixed = TRUE))) {
  add_check(i, "parameters not read")
}
ok <- !is.na(res$clutch)
out_of <- function(x, lo, hi) ok & !(x >= lo & x <= hi)
for (i in which(out_of(res$clutch, 1, 20))) {
  add_check(i, "clutch out of range")
}
for (i in which(ok & !(res$cmin >= 1 & res$cmin <= res$clutch))) {
  add_check(i, "cmin out of range")
}
for (i in which(out_of(res$incub, 10, 60))) {
  add_check(i, "incubation out of range")
}
for (i in which(out_of(res$rearing, 1, 100))) {
  add_check(i, "rearing out of range")
}
for (i in which(out_of(res$laying, 1, 7))) {
  add_check(i, "laying interval out of range")
}
for (i in which(ok & res$start_code < 998 & res$start_code > res$clutch)) {
  add_check(i, "incubation starts after the last egg")
}
cli_progress_done()

# Index species without an account of their own (pooled accounts, e.g.
# Western Flycatcher = COFL/WEFL/PSFL, or accounts not read).
acc <- index[index$page %in% report_page, ]
miss <- setdiff(acc$english, res$english)
if (length(miss)) {
  cli_alert_info(
    "{length(miss)} species of the index have no account of their own (pooled, or not read): {miss}."
  )
}

# ---- Save -------------------------------------------------------------------
flagged <- which(nzchar(res$check))
unlink(list.files(
  REVIEW_DIR,
  pattern = "^p\\d{3}_\\d_.*\\.png$",
  full.names = TRUE
))
if (length(flagged)) {
  dir.create(REVIEW_DIR, recursive = TRUE, showWarnings = FALSE)
  for (i in flagged) {
    image_write(
      crops[[i]],
      file.path(
        REVIEW_DIR,
        sprintf(
          "p%03d_%d_%s.png",
          res$report_page[i],
          res$slot[i],
          gsub("\\W", "-", res$species_code[i])
        )
      ),
      format = "png"
    )
  }
}

cols <- c(
  "english",
  "scientific_name",
  "species_code",
  "habitat",
  "protection",
  "clutch",
  "cmin",
  "incub",
  "rearing",
  "start",
  "start_code",
  "laying",
  "report_page",
  "pdf_page",
  "slot",
  "english_ocr",
  "header_ocr",
  "header_conf",
  "params_ocr",
  "params_ocr_alt",
  "check"
)
res <- res[, cols]
dir.create(dirname(OUTPUT), recursive = TRUE, showWarnings = FALSE)
write.csv(res, OUTPUT, row.names = FALSE, na = "", fileEncoding = "UTF-8")
cli_alert_success("Saved {.file {OUTPUT}}: {nrow(res)} species accounts.")
if (length(flagged)) {
  cli_alert_warning(
    "{length(flagged)} account{?s} to check: see the {.field check} column and the images in {.file {REVIEW_DIR}}."
  )
}
