## =============================================================================
## CPET Workbench: CPET report with whippr for treadmill tests (no work rate)
## Developed by Derek A. Crawford, PhD. Code: MIT License. Interpretation text
## and rules: CC BY-NC 4.0.
## -----------------------------------------------------------------------------
## Reads a breath-by-breath export from the metabolic cart, runs every whippr
## analysis that does not need a work rate, and writes a self-contained HTML
## report (plus PNG figures and CSV tables) in the University of Central
## Missouri color scheme.
##
## Run it in RStudio (Source) or with:  Rscript whippr_treadmill_report.R
## Written for whippr 1.0.0. Edit only section 0 unless you want to change
## the report itself.
## =============================================================================


## ---- 0. SETTINGS (edit these) ----------------------------------------------

DATA_FILE  <- "CRAWFORD_DEREK_single_breath.CSV"   # the cart's raw export
OUTPUT_DIR <- "CPET_report"                         # created if missing

# Protocol. whippr counts the test from the end of the baseline, so time 0
# must be the first breath of the file. NULL = the start of exercise is found
# from the data (the point where VO2 rises and stays above the standing baseline).
BASELINE_LENGTH <- NULL     # s of baseline before the treadmill started, or NULL
BASELINE_DEFAULT <- 90      # used only if the start cannot be found
PROTOCOL_TYPE   <- "step"   # "step" = stages (Bruce, Balke); "ramp" = continuous ramp
STAGE_LENGTH    <- 180      # s per stage (step protocols only; Bruce = 180)
PROTOCOL_NAME   <- "Treadmill, staged protocol"     # printed in the report
TEST_END        <- NULL     # s in the file at which exercise stopped; NULL = whippr finds it

# Thresholds. NULL = found automatically (section 4); a number overrides the
# automatic value. Enter them in the unit of the VO2 column (L/min for this
# cart). Always check the automatic values against the threshold panels.
VO2_GET <- NULL             # e.g. 2.45
VO2_RCP <- NULL             # e.g. 3.10
AUTO_THRESHOLDS <- TRUE     # FALSE = only use the values you enter above


# Training zones are reported as heart rates: the three-domain model when
# VT1 and VT2 are set, a two-zone model split at VT2 when only VT2
# is set, and the Fatmax (fat-burning) zone.

# Fat metabolism
CROSSOVER_PERCENT <- 50     # % of energy from carbohydrate that defines the crossover (50: Brooks and Mercier, 1994; 70: Montpellier group)

# Optional inputs for more indices
HR_REST    <- NULL          # resting heart rate (bpm), for heart rate reserve
MVV        <- NULL          # measured maximal voluntary ventilation (L/min); NULL = estimated
FEV1       <- NULL          # measured FEV1 (L); used as FEV1 x MVV_FACTOR when MVV is NULL
MVV_FACTOR <- 35            # MVV estimated as FEV1 x 35 (as in the FRIEND peak VE/MVV reference table)

# Interpretation. TRUE adds an Interpretation tab: a rule-based reading of
# fitness, each system, areas to improve, a starting prescription and readings.
INTERPRET <- FALSE

# Report heading
WORKBENCH_VERSION <- "1.0"
GUIDE_URL   <- NULL        # web address of the guide (logic.html); the website fills this in, and it adds a button to the report
LAB_NAME    <- NULL        # optional: a lab or practice name to print under the report title
TABS_SHOWN  <- NULL        # tabs to include, e.g. c("fitness", "thresholds", "zones", "data"); NULL shows them all
STAGE_LABEL <- NULL        # optional label for a staged version, e.g. "Week 2: Performance lens"

# Participant. NULL = read from the file header.
AGE <- NULL; SEX <- NULL; HEIGHT_CM <- NULL; BODY_MASS_KG <- NULL; TEST_DATE <- NULL

# Data handling
AVERAGE_SECONDS <- 30       # averaging window for peak values (rolling, s)
CLEAN_HR        <- TRUE     # remove heart rate dropouts and spikes (see section 2)
HR_WINDOW       <- 31       # breaths in the rolling window (odd number; 31 is about 75 s here)
HR_BAND_PROB    <- 0.75     # the rolling percentile that marks the true heart rate
HR_TOL_BPM      <- 12       # breaths further than this from that percentile are removed
HR_DROP_BPM     <- 10       # during exercise, HR this far below its running peak while VO2 holds is removed

# Column names as they appear in the file (this cart's names)
COLS <- list(vo2 = "VO2", vco2 = "VCO2", ve = "VE", hr = "HR", rer = "RER",
             rf = "RR", vt = "Vt", peto2 = "PetO2", petco2 = "PetCO2",
             vo2_kg = "VO2/kg")


# Settings passed in by the web app (or another script) replace the values above
if (exists(".cpet_overrides", inherits = FALSE))
  for (.k in names(.cpet_overrides)) assign(.k, .cpet_overrides[[.k]])


## ---- 1. Packages and colors -------------------------------------------------

`%||%` <- function(a, b) if (is.null(a)) b else a   # built into R 4.4+, defined here for older R

needed <- c("whippr", "ggplot2", "patchwork", "gt", "htmltools", "base64enc")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
in_browser <- identical(R.version$os, "emscripten")    # TRUE in the web app (webR)
if (length(missing) && !in_browser) install.packages(missing)
# rspiro (GLI Global 2022 spirometry equations) is used to estimate MVV; optional
if (!requireNamespace("rspiro", quietly = TRUE) && !in_browser) try(install.packages("rspiro"), silent = TRUE)
suppressPackageStartupMessages({
  library(whippr); library(ggplot2); library(patchwork); library(gt); library(htmltools)
})
if (packageVersion("whippr") < "1.0.0") stop("This script needs whippr 1.0.0 or later.")

# CPET Workbench palette: seal brown, cardinal and gold on cream. Text colors
# meet WCAG AA contrast on the cream background; gold is used only for fills.
WB <- c(brown = "#4E3629", cardinal = "#C00404", dark_cardinal = "#8A1C14", gold = "#FFC72C",
        cream = "#FAF6EE", panel = "#FFFDF8", ink = "#2B1D14", rule = "#E6DCC8", sand = "#F3EBDD",
        muted = "#59626A", gray = "#98A4AE", gold_tint = "#FBE7A9", tan = "#D9C3A0", cardinal_tint = "#F2C4C0")
# Names used by the figure code below
WB <- c(WB, black = WB[["brown"]], red = WB[["cardinal"]], dark_red = WB[["dark_cardinal"]],
        light_gray = WB[["rule"]], text_gray = WB[["muted"]])

# Every whippr plot takes its colors from one internal palette. Add a
# "workbench" palette and select it. The data and the answers are drawn in
# cardinal, a second series in brown, and the breaths left out as outliers in gray.
local({
  ns <- asNamespace("whippr")
  pal <- get("whippr_palettes", envir = ns)
  pal$workbench <- c(paper = WB[["cream"]], ink = WB[["ink"]], muted = WB[["muted"]],
                     faint = WB[["rule"]], curve = WB[["cardinal"]],
                     second = WB[["brown"]], accent = WB[["cardinal"]],
                     outlier = WB[["gray"]])
  utils::assignInNamespace("whippr_palettes", pal, ns = "whippr")
  # plot_thresholds() has its own two line colors: GET in brown, RCP in cardinal
  pt <- get("plot_thresholds", envir = ns)
  src <- deparse(pt)
  src <- sub('"#5681c4"', paste0('"', WB[["black"]], '"'), src, fixed = TRUE)
  src <- sub('"#ff7070"', paste0('"', WB[["cardinal"]], '"'), src, fixed = TRUE)
  new_pt <- eval(parse(text = src), envir = ns)
  environment(new_pt) <- ns
  utils::assignInNamespace("plot_thresholds", new_pt, ns = "whippr")
})
options(whippr.style = "workbench")
# library(whippr) keeps its own copy of exported functions, so call the patched one
plot_thresholds_wb <- get("plot_thresholds", envir = asNamespace("whippr"))

dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)
fig_dir <- file.path(OUTPUT_DIR, "figures"); dir.create(fig_dir, showWarnings = FALSE)
tab_dir <- file.path(OUTPUT_DIR, "tables");  dir.create(tab_dir, showWarnings = FALSE)


## ---- 2. Read the data -------------------------------------------------------

if (!file.exists(DATA_FILE))
  stop("Cannot find '", DATA_FILE, "' in ", getwd(),
       ". Put the CSV next to this script and set the working directory there ",
       "(RStudio: Session > Set Working Directory > To Source File Location), or give DATA_FILE a full path.")

# Clean the export before anything else. The cart writes several header rows
# (name, STPD/BTPS, unit) with quotes and padding, and CSV readers differ in
# how they join them. So the file is rewritten as a plain CSV with one row of
# clean names, one row of units and the breaths, with time in seconds, and the
# participant details are read from the header lines here.
clean_cart_export <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "latin1")
  lines <- gsub("\r", "", lines, fixed = TRUE)
  fields <- lapply(lines, function(l) trimws(strsplit(gsub('"', "", l, fixed = TRUE), ",", fixed = TRUE)[[1]]))
  is_num <- function(x) !is.na(suppressWarnings(as.numeric(x)))
  # header: the first line holding a time field and a VO2 field
  h <- which(vapply(fields, function(f) any(grepl("^(time|t)$", f, ignore.case = TRUE)) &&
                                         any(grepl("^v'?o2$", f, ignore.case = TRUE)), logical(1)))[1]
  if (is.na(h)) return(NULL)
  nm <- fields[[h]]; nm <- nm[nzchar(nm) | seq_along(nm) <= length(nm)]
  first <- h + which(vapply(fields[(h + 1):length(fields)], function(f) length(f) >= 2 && is_num(f[1]), logical(1)))[1]
  between <- if (first > h + 1) fields[(h + 1):(first - 1)] else list()
  unit_row <- Filter(function(f) any(grepl("/min|bpm|mmhg|^l$|^min$|^s$|^sec", f, ignore.case = TRUE)), between)
  units <- if (length(unit_row)) unit_row[[length(unit_row)]] else rep("", length(nm))
  units <- c(units, rep("", length(nm)))[seq_along(nm)]
  # breaths: consecutive numeric rows with the full number of fields
  last <- first
  while (last + 1 <= length(fields) && length(fields[[last + 1]]) >= length(nm) && is_num(fields[[last + 1]][1])) last <- last + 1
  dat <- do.call(rbind, lapply(fields[first:last], function(f) suppressWarnings(as.numeric(f[seq_along(nm)]))))
  dat <- as.data.frame(dat); names(dat) <- nm
  keep <- nzchar(nm) & colSums(!is.na(dat)) > 0
  dat <- dat[, keep, drop = FALSE]; units <- units[keep]; nm <- nm[keep]
  # time to seconds
  tu <- tolower(units[1])
  if (tu %in% c("min", "mins", "minutes")) dat[[1]] <- dat[[1]] * 60
  units[1] <- "s"
  out <- file.path(tempdir(), "whippr_clean_export.csv")
  writeLines(c(paste(nm, collapse = ","), paste(units, collapse = ","),
               apply(dat, 1, function(r) paste(ifelse(is.na(r), "", format(r, digits = 10, trim = TRUE)), collapse = ","))), out)
  # participant details from the lines above the header
  pre <- fields[seq_len(h - 1)]
  after <- function(label, n = 1) {
    for (f in pre) { i <- which(tolower(f) == tolower(label)); if (length(i)) return(f[i[1] + n]) }
    NA_character_
  }
  value_before <- function(unit) {
    for (f in pre) { i <- which(tolower(f) == unit); if (length(i) && i[1] > 1) return(as.numeric(f[i[1] - 1])) }
    NA_real_
  }
  dl <- if (length(lines) >= 3) as.numeric(regmatches(lines[3], gregexpr("[0-9]+", lines[3]))[[1]]) else numeric(0)
  list(path = out,
       name = { nm_val <- NA_character_
                for (f in pre) { i <- which(tolower(f) == "name")
                  if (length(i)) { j <- which(tolower(f) %in% c("file number", "id", "patient id")); j <- if (length(j)) j[1] else length(f) + 1
                                   nm_val <- paste(f[(i[1] + 1):(j - 1)], collapse = ", "); break } }
                nm_val }, age = suppressWarnings(as.numeric(after("Age"))), sex = after("Sex"),
       height_cm = { v <- value_before("cm"); if (is.na(v)) { x <- value_before("in"); if (!is.na(x)) x * 2.54 else NA } else v },
       mass_kg = { v <- value_before("kg"); if (is.na(v)) { x <- value_before("lb"); if (!is.na(x)) x * 0.45359237 else NA } else v },
       device = after("Exercise Device"), temp = after("Insp. temp."), pressure = after("Baro. pressure"),
       humidity = after("Insp. humidity"),
       date = if (length(dl) >= 6 && dl[1] > 1900) sprintf("%04d-%02d-%02d %02d:%02d", dl[1], dl[2], dl[3], dl[4], dl[5]) else "")
}

is_excel <- grepl("\\.xlsx?$", DATA_FILE, ignore.case = TRUE) ||
  identical(readBin(DATA_FILE, "raw", 2), charToRaw("PK"))
cart <- if (is_excel) NULL else tryCatch(clean_cart_export(DATA_FILE), error = function(e) NULL)
df <- read_data(if (is.null(cart)) DATA_FILE else cart$path)
if (is.null(cart)) message("The file is not in the expected cart layout; it was read as it is.")
# whatever the reader did, strip quotes, dots and padding from the names
names(df) <- trimws(gsub('["]|^[. ]+|[. ]+$', "", names(df)))
time_col <- attr(df, "time_column")
message("Columns read: ", paste(names(df), collapse = ", "))

# Match each column by name, ignoring case, spaces, dots, apostrophes and
# units in brackets, and allowing the names other carts use. COLS above is
# tried first; the aliases below only when it is not found.
norm <- function(x) gsub("[[:space:]._'\u2019-]|\\(.*\\)|\\[.*\\]", "", tolower(x))
aliases <- list(
  vo2 = c("vo2", "vo2stpd"), vco2 = c("vco2", "vco2stpd"), ve = c("ve", "vebtps", "vestpd"),
  hr = c("hr", "heartrate"), rer = c("rer", "r", "rq"), rf = c("rr", "rf", "bf", "fr", "br", "breathingfrequency"),
  vt = c("vt", "tv", "vtbtps"), peto2 = c("peto2", "peto2mmhg"), petco2 = c("petco2", "petco2mmhg"),
  vo2_kg = c("vo2/kg", "vo2kg", "vo2/kgstpd"))
for (k in names(COLS)) {
  if (!is.null(COLS[[k]]) && COLS[[k]] %in% names(df)) next
  hit <- names(df)[norm(names(df)) %in% unique(c(norm(COLS[[k]]), aliases[[k]]))]
  COLS[[k]] <- if (length(hit)) hit[1] else NULL
}
if (is.null(COLS$vo2) || is.null(COLS$vco2) || is.null(COLS$ve))
  stop("VO2, VCO2 and VE were not all found. The columns whippr read from '", DATA_FILE, "' are:\n  ",
       paste0("'", names(df), "'", collapse = ", "),
       "\nSet the names in COLS (section 0) to these. If they look wrong (e.g. X1, X2 or a single column), ",
       "the file was probably re-saved in Excel: use the original export from the cart.", call. = FALSE)
message("Columns used: ", paste(names(COLS), unlist(COLS), sep = " = ", collapse = ", "))
has <- function(x) !is.null(COLS[[x]]) && COLS[[x]] %in% names(df)
col_or_null <- function(x) if (has(x)) COLS[[x]] else NULL

# Participant details from the file header
meta <- attr(df, "metadata")
meta_val <- function(f) {
  if (!is.null(cart)) { v <- switch(f, last_name = cart$name, age = cart$age, sex = cart$sex,
                                    temperature = cart$temp, pressure = cart$pressure, humidity = cart$humidity, NULL)
                        if (!is.null(v) && !is.na(v)) return(v) }
  if (is.null(meta)) return(NA)
  v <- meta$value[meta$field == f]; if (length(v)) v[1] else NA
}
if (is.null(AGE)) AGE <- suppressWarnings(as.numeric(meta_val("age")))
if (is.null(SEX)) {
  s1 <- toupper(substr(meta_val("sex"), 1, 1))
  SEX <- if (identical(s1, "M")) "male" else if (identical(s1, "F")) "female" else NA
}
if (is.null(HEIGHT_CM)) HEIGHT_CM <- if (!is.null(cart)) cart$height_cm else NA
if (is.null(BODY_MASS_KG)) BODY_MASS_KG <- if (!is.null(cart)) cart$mass_kg else NA
if (!is.null(HEIGHT_CM) && is.na(HEIGHT_CM)) HEIGHT_CM <- NULL
if (!is.null(BODY_MASS_KG) && is.na(BODY_MASS_KG)) BODY_MASS_KG <- NULL
participant <- meta_val("last_name"); if (is.na(participant)) participant <- tools::file_path_sans_ext(basename(DATA_FILE))
if (is.null(TEST_DATE)) TEST_DATE <- if (!is.null(cart)) cart$date else ""
if (is.na(SEX)) SEX <- NULL
if (!is.null(AGE) && is.na(AGE)) AGE <- NULL

# Heart rate: the cart writes 0 when it has no signal, and a chest strap that
# loses contact gives runs of values far below the true heart rate (and the odd
# spike above it). In such data the true heart rate is the upper edge of the
# readings, so a breath is kept when it lies within HR_TOL_BPM of the rolling
# HR_BAND_PROB percentile of the HR_WINDOW breaths around it. A running median
# fails here: where dropouts are the majority it follows the dropouts.
# This filter is a choice of this script, not of whippr: check the figure
# "heart_rate_cleaning.png" and set CLEAN_HR <- FALSE to turn it off.
hr_removed <- c(zero = 0, dropout = 0)
hr_raw <- if (has("hr")) df[[COLS$hr]] else NULL
if (has("hr")) {
  hr <- hr_raw
  zero <- !is.na(hr) & hr <= 0
  hr[zero] <- NA
  hr_removed["zero"] <- sum(zero)
  if (CLEAN_HR) {
    n <- length(hr); h <- HR_WINDOW %/% 2
    band <- vapply(seq_len(n), function(i) {
      w <- hr[max(1, i - h):min(n, i + h)]
      if (sum(!is.na(w)) < 5) NA_real_ else stats::quantile(w, HR_BAND_PROB, na.rm = TRUE, names = FALSE)
    }, numeric(1))
    drop <- !is.na(hr) & (is.na(band) | abs(hr - band) > HR_TOL_BPM)
    hr[drop] <- NA
    hr_removed["dropout"] <- sum(drop)
  }
  df[[COLS$hr]] <- hr
}

breath_interval <- stats::median(diff(df[[time_col]]), na.rm = TRUE)

# Start of exercise. The baseline level is the median VO2 of the first 30 s.
# Exercise starts where the 15-s rolling mean of VO2 first rises above that level
# by 0.15 L/min (or 3 robust SD, if larger) and the next 60 s stay above it.
find_start <- function(t, v) {
  ok <- is.finite(t) & is.finite(v); t <- t[ok]; v <- v[ok]
  if (length(t) < 30 || max(t) < 120) return(NA)
  tg <- seq(0, min(max(t), 900), by = 1)
  vg <- stats::approx(t, v, xout = tg, rule = 2)$y
  rm <- stats::filter(vg, rep(1 / 15, 15), sides = 2)
  base_w <- tg <= 30
  base <- stats::median(vg[base_w]); s <- stats::mad(vg[base_w])
  step <- max(0.15 * (if (stats::median(v) > 100) 1000 else 1), 3 * s)
  above <- !is.na(rm) & rm > base + step
  for (i in which(above)) {
    j <- i:min(length(rm), i + 60)
    if (mean(above[j]) >= 0.95) {
      k <- i; while (k > 1 && !is.na(rm[k - 1]) && rm[k - 1] > base + step / 3) k <- k - 1
      return(tg[k])
    }
  }
  NA
}
baseline_detected <- is.null(BASELINE_LENGTH)
if (baseline_detected) {
  st <- find_start(df[[time_col]], df[[COLS$vo2]])
  baseline_found <- !is.na(st) && st >= 20 && st <= 600
  BASELINE_LENGTH <- if (baseline_found) round(st) else BASELINE_DEFAULT
} else baseline_found <- TRUE
# Heart rate cannot fall far during a graded test while VO2 holds. After the
# start of exercise, a breath whose HR lies more than HR_DROP_BPM below the
# highest running-median HR so far, while the rolling VO2 is still at least 90%
# of its highest value so far, is removed as a chest strap dropout.
if (CLEAN_HR && has("hr")) {
  ex <- which(df[[time_col]] > BASELINE_LENGTH)
  v_roll <- as.numeric(stats::filter(df[[COLS$vo2]], rep(1 / 15, 15), sides = 1))[ex]
  hr_c <- df[[COLS$hr]][ex]
  hr_med <- vapply(seq_along(hr_c), function(i) {                 # 15-breath running median, so one spike sets no peak
    w <- hr_c[max(1, i - 7):min(length(hr_c), i + 7)]; if (sum(!is.na(w)) < 5) NA_real_ else stats::median(w, na.rm = TRUE) }, numeric(1))
  run_max <- function(x) { x[is.na(x)] <- -Inf; cummax(x) }
  drop2 <- !is.na(hr_c) & hr_c < run_max(hr_med) - HR_DROP_BPM & !is.na(v_roll) & v_roll >= 0.9 * run_max(v_roll)
  df[[COLS$hr]][ex[drop2]] <- NA
  hr_removed["dropout"] <- hr_removed[["dropout"]] + sum(drop2)
}
message("Exercise start: ", BASELINE_LENGTH, " s",
        if (baseline_detected) (if (baseline_found) " (detected)" else " (not found; default used)") else " (entered)")


## ---- 3. Protocol, outliers and peak values -----------------------------------

protocol_args <- list(incremental_type = PROTOCOL_TYPE, baseline_length = BASELINE_LENGTH)
if (PROTOCOL_TYPE == "step") protocol_args <- c(protocol_args, step_increase = 1, step_length = STAGE_LENGTH)
if (!is.null(TEST_END)) protocol_args$test_end <- TEST_END
# step_increase = 1 is required by incremental_normalize() for a step test; with
# no work rate it is not used.

test <- do.call(incremental_normalize, c(list(.data = df, verbose = FALSE), protocol_args))
test_end_s <- attr(test, "test_end") %||% NA
if (is.na(test_end_s)) test_end_s <- max(test[[time_col]], na.rm = TRUE)

clean <- detect_outliers(test, test_type = "incremental", vo2_column = COLS$vo2, verbose = FALSE)
n_test   <- sum(clean$protocol_phase %in% c("ramp", "step"))
n_out    <- sum(clean$outlier & clean$protocol_phase %in% c("ramp", "step"), na.rm = TRUE)

peak_of <- function(len, unit = "seconds") {
  do.call(vo2_max, c(list(.data = df, vo2_column = COLS$vo2,
                          vo2_relative_column = col_or_null("vo2_kg"),
                          heart_rate_column = col_or_null("hr"),
                          rer_column = col_or_null("rer"),
                          average_method = "rolling", average_length = len,
                          average_unit = unit, age = AGE, verbose = FALSE),
                     protocol_args))
}
peak <- peak_of(AVERAGE_SECONDS)

# How the peak depends on the averaging (Martin-Rincon et al., 2019)
avg_grid <- data.frame(len = c(15, 15, 30, 60), unit = c("breaths", "seconds", "seconds", "seconds"))
avg_table <- do.call(rbind, lapply(seq_len(nrow(avg_grid)), function(i) {
  p <- peak_of(avg_grid$len[i], avg_grid$unit[i])
  data.frame(Averaging = p$averaging,
             `VO2peak (L/min)` = p$vo2max_absolute,
             `VO2peak (mL/kg/min)` = p$vo2max_relative %||% NA,
             `Peak RER` = p$rer_max %||% NA, check.names = FALSE)
}))

# Where the VO2peak lies among adults of the same sex and age (FRIEND)
pct <- NULL
rel_peak <- peak$vo2max_relative
if (is.null(rel_peak) || is.na(rel_peak)) rel_peak <- if (!is.null(BODY_MASS_KG))
  convert_vo2(peak$vo2max_absolute, from = "L/min", to = "mL/kg/min", body_mass = BODY_MASS_KG) else NA
if (!is.null(AGE) && !is.null(SEX) && !is.na(rel_peak))
  pct <- tryCatch(vo2max_percentile(rel_peak, age = AGE, sex = SEX, mode = "treadmill"),
                  error = function(e) NULL)


## ---- 4a. Automatic thresholds ---------------------------------------------
# whippr does not detect thresholds. This section applies the criteria of
# Beaver et al. (1986) and Keir et al. (2022) to 10-s averages of the test
# (outliers removed, first minute left out):
#   RCP: VE/VCO2 starts to rise, PETCO2 starts to fall, and VE rises faster
#        than VCO2, after a period in which VE/VCO2 and PETCO2 were flat.
#   GET (searched below the RCP): VE/VO2 starts to rise, PETO2 starts to rise,
#        and VCO2 rises faster than VO2 (V-slope), while VE/VCO2 does not rise
#        and PETCO2 does not fall (isocapnic buffering).
# "Starts to rise/fall" markers are fitted as an early segment, a flat period and
# then the change, so the early fall of the ventilatory equivalents does not pull
# the breakpoint down to the nadir; the change is tested against the model
# without it (F-test). V-slope and VE vs
# VCO2 are two joined lines tested against one line. A marker counts when
# p < 0.05. A threshold is set at the median VO2 of its markers when at least
# two count and its checks pass. Thresholds within 100 mL/min of each other
# cannot be told apart (Keir et al., 2022). These rules are the script's.
hinge_fit <- function(x, y, lo = 0.1, hi = 0.9, change = +1, after_sign = 0) {
  ok <- is.finite(x) & is.finite(y); x <- x[ok]; y <- y[ok]; n <- length(x)
  if (n < 10) return(NULL)
  cand <- sort(unique(x[x >= stats::quantile(x, lo) & x <= stats::quantile(x, hi)]))
  res <- do.call(rbind, lapply(cand, function(bp) {
    f <- stats::lm.fit(cbind(1, x, pmax(x - bp, 0)), y)
    data.frame(bp = bp, rss = sum(f$residuals^2), s1 = f$coefficients[[2]],
               s2 = f$coefficients[[2]] + f$coefficients[[3]])
  }))
  res <- res[change * (res$s2 - res$s1) > 0 & (after_sign == 0 | sign(res$s2) == after_sign), ]
  if (!nrow(res)) return(NULL)
  b <- res[which.min(res$rss), ]
  rss1 <- sum(stats::lm.fit(cbind(1, x), y)$residuals^2)
  b$p <- stats::pf(((rss1 - b$rss) / 2) / (b$rss / (n - 4)), 2, n - 4, lower.tail = FALSE)
  b
}
# early segment, flat period, then a change: returns the start of the change
onset_fit <- function(x, y, lo = 0.15, hi = 0.95, change = +1, after_sign = change, min_pts = 4) {
  ok <- is.finite(x) & is.finite(y); x <- x[ok]; y <- y[ok]; n <- length(x)
  if (n < 15) return(NULL)
  o <- order(x); x <- x[o]; y <- y[o]
  xs <- x[seq(min_pts, n - min_pts)]
  rss0 <- min(vapply(xs, function(b1) sum(stats::lm.fit(cbind(1, pmin(x - b1, 0)), y)$residuals^2), 0))
  cand2 <- which(xs >= stats::quantile(x, lo) & xs <= stats::quantile(x, hi))
  best <- NULL
  for (j in cand2) for (i in seq_len(max(0, j - min_pts))) {
    f <- stats::lm.fit(cbind(1, pmin(x - xs[i], 0), pmax(x - xs[j], 0)), y)
    s3 <- f$coefficients[[3]]
    if (!is.finite(s3) || sign(s3) != after_sign) next
    rss <- sum(f$residuals^2)
    if (is.null(best) || rss < best$rss) best <- data.frame(bp = xs[j], rss = rss, s1 = NA, s2 = s3)
  }
  if (is.null(best)) return(NULL)
  best$p <- stats::pf(((rss0 - best$rss) / 2) / (best$rss / (n - 5)), 2, n - 5, lower.tail = FALSE)
  best
}
# two separate (unjoined) lines, as in Beaver et al. (1986); the breakpoint is
# where the second line sits higher (change = +1) or lower (-1) than the first,
# whether by a step or by a steeper slope; tested against one line (F-test)
step_fit <- function(x, y, lo = 0.05, hi = 0.95, change = +1, min_pts = 5) {
  ok <- is.finite(x) & is.finite(y); x <- x[ok]; y <- y[ok]; n <- length(x)
  if (n < 2 * min_pts + 2) return(NULL)
  o <- order(x); x <- x[o]; y <- y[o]
  idx <- seq(min_pts + 1, n - min_pts + 1)
  idx <- idx[x[idx] >= stats::quantile(x, lo) & x[idx] <= stats::quantile(x, hi)]
  best <- NULL
  for (i in idx) {
    a <- seq_len(i - 1); b <- i:n
    f1 <- stats::lm.fit(cbind(1, x[a]), y[a]); f2 <- stats::lm.fit(cbind(1, x[b]), y[b])
    jump <- sum(f2$coefficients * c(1, x[i])) - sum(f1$coefficients * c(1, x[i]))
    rise <- (sum(f2$coefficients * c(1, x[n])) - sum(f1$coefficients * c(1, x[n])))   # second line above the first at the end
    if (change * jump < 0 && change * rise <= 0) next
    rss <- sum(f1$residuals^2) + sum(f2$residuals^2)
    if (is.null(best) || rss < best$rss) best <- data.frame(bp = x[i], rss = rss, s1 = f1$coefficients[[2]], s2 = f2$coefficients[[2]])
  }
  if (is.null(best)) return(NULL)
  rss1 <- sum(stats::lm.fit(cbind(1, x), y)$residuals^2)
  best$p <- stats::pf(((rss1 - best$rss) / 3) / (best$rss / (n - 5)), 3, n - 5, lower.tail = FALSE)
  best
}
# one-sided test of a straight-line slope: p of a rise (dir = +1) or a fall (dir = -1)
slope_p <- function(x, y, dir) {
  ok <- is.finite(x) & is.finite(y); if (sum(ok) < 5) return(NA)
  f <- summary(stats::lm(y[ok] ~ x[ok]))$coefficients
  t <- f[2, 3]; stats::pt(dir * t, sum(ok) - 2, lower.tail = FALSE)
}

b10_all <- clean[clean$protocol_phase %in% c("ramp", "step") & !clean$outlier, ]
b10_all <- as.data.frame(perform_average(interpolate(b10_all), type = "bin", bins = 10))
b10 <- b10_all[b10_all[[time_col]] > 60, ]
vo2_unit_scale <- if (stats::median(b10[[COLS$vo2]], na.rm = TRUE) > 100) 1000 else 1   # mL/min or L/min
same_tol <- 0.1 * vo2_unit_scale                                                     # 100 mL/min
iso_win  <- 0.2 * vo2_unit_scale                                                     # window for the isocapnic check
bx    <- b10[[COLS$vo2]]
eqo2  <- b10[[COLS$ve]] / b10[[COLS$vo2]] * vo2_unit_scale
eqco2 <- b10[[COLS$ve]] / b10[[COLS$vco2]] * vo2_unit_scale
pco2  <- if (has("petco2")) b10[[COLS$petco2]] else rep(NA, nrow(b10))

row_of <- function(threshold, method, r, vo2 = if (!is.null(r)) r$bp else NA) data.frame(
  Threshold = threshold, Marker = method, `VO2 at breakpoint` = vo2,
  `Slope below → above` = if (is.null(r)) NA else paste(if (is.na(r$s1)) "flat" else sprintf("%.2f", r$s1), "→", sprintf("%.2f", r$s2)),
  p = if (is.null(r)) NA else r$p, Counts = !is.null(r) && is.finite(vo2) && r$p < 0.05, check.names = FALSE)
median_of <- function(rows) if (sum(rows$Counts) >= 2) stats::median(rows$`VO2 at breakpoint`[rows$Counts]) else NA

# RCP markers. VE/VCO2 and PETCO2 are searched against time (as in a visual
# read), after their turning point (the low point of VE/VCO2, the high
# point of PETCO2, from a smoothed curve), as two joined lines, so the
# breakpoint is the sharpest sustained bend after isocapnic buffering rather than
# the first small drift. Near the end of a test VO2 changes little, so a bend
# that is clear in time can be squeezed together against VO2. Each breakpoint
# time is converted to the VO2 at that time.
after_turn <- function(x, y, dir) {
  ok <- is.finite(x) & is.finite(y); if (sum(ok) < 15) return(rep(FALSE, length(x)))
  o <- order(x[ok]); lw <- stats::lowess(x[ok][o], y[ok][o], f = 0.3)
  xt <- lw$x[if (dir > 0) which.min(lw$y) else which.max(lw$y)]
  ok & x >= xt
}
tx <- b10[[time_col]]
per_min <- function(r) { if (!is.null(r)) { r$s1 <- r$s1 * 60; r$s2 <- r$s2 * 60 }; r }   # slopes against time, per minute
vo2_at_t <- function(r) if (is.null(r)) NA else stats::approx(tx, bx, xout = r$bp, ties = mean)$y
a_eq <- after_turn(tx, eqco2, +1); a_pc <- after_turn(tx, pco2, -1)
r_eq <- step_fit(tx[a_eq], eqco2[a_eq], change = +1)
r_pc <- if (has("petco2")) step_fit(tx[a_pc], pco2[a_pc], change = -1) else NULL
r_ve <- step_fit(b10[[COLS$vco2]][a_eq], b10[[COLS$ve]][a_eq], change = +1)
r_ve_vo2 <- if (!is.null(r_ve)) bx[a_eq][which(b10[[COLS$vco2]][a_eq] >= r_ve$bp)[1]] else NA
rcp_rows <- rbind(
  row_of("RCP", "VE/VCO2 starts to rise (against time, slope per min)", per_min(r_eq), vo2_at_t(r_eq)),
  if (has("petco2")) row_of("RCP", "PETCO2 starts to fall (against time, slope per min)", per_min(r_pc), vo2_at_t(r_pc)),
  row_of("RCP", "VE rises faster than VCO2", r_ve, r_ve_vo2))
rcp_cand <- median_of(rcp_rows)
# time of the RCP: median time of the markers that count
rcp_times <- c(if (!is.null(r_eq)) r_eq$bp, if (!is.null(r_pc)) r_pc$bp,
               if (!is.null(r_ve)) tx[a_eq][which(b10[[COLS$vco2]][a_eq] >= r_ve$bp)[1]])[rcp_rows$Counts]
t_rcp <- if (!is.na(rcp_cand) && length(rcp_times)) stats::median(rcp_times) else NA

# GET markers below the RCP (V-slope uses only data below the RCP, as in Beaver et al., 1986)
below <- if (is.na(t_rcp)) rep(TRUE, length(bx)) else tx < t_rcp       # the test before the RCP
# VE/VO2 and PETO2 are fitted against time (as in a visual read), then converted to VO2
g_eq <- onset_fit(tx[below], eqo2[below], change = +1, after_sign = +1)
g_po <- if (has("peto2")) onset_fit(tx[below], b10[[COLS$peto2]][below], change = +1, after_sign = +1) else NULL
get_rows <- rbind(
  row_of("GET", "VE/VO2 starts to rise (against time, slope per min)", per_min(g_eq), vo2_at_t(g_eq)),
  if (has("peto2")) row_of("GET", "PETO2 starts to rise (against time, slope per min)", per_min(g_po), vo2_at_t(g_po)),
  row_of("GET", "V-slope: VCO2 rises faster than VO2", hinge_fit(bx[below], b10[[COLS$vco2]][below], change = +1)))
get_cand <- median_of(get_rows)

# Checks
checks <- list()
if (!is.na(get_cand)) {   # isocapnic buffering just above the GET
  hi <- min(get_cand + iso_win, if (is.na(rcp_cand)) Inf else rcp_cand)
  w <- bx >= get_cand & bx <= hi
  p_eq <- slope_p(bx[w], eqco2[w], +1); p_pc <- slope_p(bx[w], pco2[w], -1)
  checks$iso <- data.frame(Check = "Above the GET, VE/VCO2 does not rise and PETCO2 does not fall",
    Result = if (sum(w) < 5) "Too few points to test" else sprintf("VE/VCO2 rise p = %.2g; PETCO2 fall p = %.2g", p_eq, p_pc),
    Passed = sum(w) >= 5 && isTRUE(p_eq >= 0.05) && (is.na(p_pc) || p_pc >= 0.05))
}
if (!is.na(get_cand) && !is.na(rcp_cand))
  checks$apart <- data.frame(Check = "The RCP lies more than 100 mL/min above the GET",
    Result = sprintf("%.2f apart", rcp_cand - get_cand), Passed = rcp_cand - get_cand > same_tol)
vs <- get_rows[grepl("^V-slope", get_rows$Marker), ]
if (nrow(vs) && !is.na(vs$`Slope below → above`)) {
  s <- as.numeric(strsplit(vs$`Slope below → above`, " → ")[[1]])
  checks$beaver <- data.frame(Check = "V-slope: slope below 1 under the GET and above 1 over it (Beaver et al., 1986)",
    Result = vs$`Slope below → above`, Passed = s[1] < 1 && s[2] > 1)
}
# whippr's RER check: an early fall and rise of RER marks overbreathing before the test
rr <- b10_all[b10_all[[time_col]] <= 0.4 * max(b10_all[[time_col]]), ]
if (has("rer") && nrow(rr) >= 6) {
  rer <- rr[[COLS$rer]]; i_min <- which.min(rer)
  drop <- max(rer[seq_len(i_min)]) - rer[i_min]
  early <- i_min > 1 && i_min < length(rer) && drop >= 0.05
  checks$rer <- data.frame(Check = "RER does not fall and turn up early in the test",
    Result = if (early) sprintf("falls by %.2f to %.2f, then rises", drop, rer[i_min]) else "no early fall",
    Passed = !early)
}
check_tab <- do.call(rbind, checks)
passed <- function(k) is.null(checks[[k]]) || isTRUE(checks[[k]]$Passed)

get_auto <- if (!is.na(get_cand) && passed("iso") && passed("apart")) get_cand else NA
rcp_auto <- if (!is.na(rcp_cand) && (is.na(get_cand) || passed("apart"))) rcp_cand else NA
auto_rows <- rbind(rcp_rows, get_rows)
auto_rows$Counts <- ifelse(auto_rows$Counts, "Yes", "No")
auto_notes <- c(
  if (is.na(rcp_cand)) "Fewer than two VT2 (RCP) markers met the criteria.",
  if (is.na(get_cand)) "Fewer than two VT1 (GET) markers met the criteria.",
  if (!is.na(get_cand) && !passed("apart")) "GET and RCP lie within 100 mL/min: they cannot be told apart, so the GET was not set.",
  if (!is.na(get_cand) && passed("apart") && !passed("iso")) "GET: VE/VCO2 or PETCO2 already changes above the GET (no isocapnic buffering), so it was not set.",
  if (!passed("rer")) "RER falls and turns up early: overbreathing before the test can create a false threshold.",
  if (is.na(get_auto) || is.na(rcp_auto)) paste0("Read the threshold panels and enter ",
    paste(c(if (is.na(get_auto)) "VO2_GET", if (is.na(rcp_auto)) "VO2_RCP"), collapse = " and "), ".",
    if (is.na(get_auto) && !is.na(rcp_auto)) " Until then, the zones use the two-zone model split at VT2." else ""))

thr_source <- c(GET = "entered", RCP = "entered")
if (AUTO_THRESHOLDS) {
  if (is.null(VO2_GET) && !is.na(get_auto)) { VO2_GET <- round(get_auto, 3); thr_source["GET"] <- "automatic" }
  if (is.null(VO2_RCP) && !is.na(rcp_auto)) { VO2_RCP <- round(rcp_auto, 3); thr_source["RCP"] <- "automatic" }
}
message("GET: ", if (is.null(VO2_GET)) "not set" else paste0(VO2_GET, " (", thr_source[["GET"]], ")"),
        "; RCP: ", if (is.null(VO2_RCP)) "not set" else paste0(VO2_RCP, " (", thr_source[["RCP"]], ")"))


## ---- 4. Breathing reserve and indices -----------------------------------------

# MVV: measured if given; else measured FEV1 x MVV_FACTOR; else predicted FEV1
# (GLI Global 2022 race-neutral equations, from age, sex and height) x MVV_FACTOR.
mvv_source <- "measured"; fev1_pred <- NA
if (is.null(MVV)) {
  mvv_source <- "not available (enter MVV or FEV1)"
  if (!is.null(FEV1)) {
    MVV <- FEV1 * MVV_FACTOR
    mvv_source <- sprintf("estimated: measured FEV1 %.2f L x %d", FEV1, MVV_FACTOR)
  } else if (!is.null(AGE) && !is.null(SEX) && !is.null(HEIGHT_CM) && requireNamespace("rspiro", quietly = TRUE)) {
    fev1_pred <- tryCatch(rspiro::pred_GLIgl(AGE, HEIGHT_CM / 100, if (SEX == "male") 1 else 2, param = "FEV1"),
                          error = function(e) NA)
    if (isTRUE(is.finite(fev1_pred))) {
      MVV <- round(fev1_pred * MVV_FACTOR, 1)
      mvv_source <- sprintf("estimated as predicted FEV1 %.2f L (GLI Global, Bowerman et al., 2023) x %d", fev1_pred, MVV_FACTOR)
    }
  }
}

indices <- incremental_indices(test, vo2_column = COLS$vo2, vco2_column = COLS$vco2,
                               ve_column = COLS$ve, heart_rate_column = col_or_null("hr"),
                               rf_column = col_or_null("rf"), vo2_get = VO2_GET, vo2_rcp = VO2_RCP,
                               age = AGE, sex = SEX, height = HEIGHT_CM,
                               heart_rate_rest = HR_REST, mvv = MVV)


## ---- 5. Thresholds and training zones ---------------------------------------

# 30-s rolling averages of the test without outliers. A threshold (or zone
# boundary) is placed at the first time the rolling VO2 reaches its VO2, and
# its heart rate is the rolling heart rate at that moment, as in whippr's
# incremental_zones().
sec <- clean[clean$protocol_phase %in% c("ramp", "step") & !clean$outlier, ]
sec <- as.data.frame(perform_average(interpolate(sec), type = "rolling", rolling_window = 30))
hr_peak <- peak$heart_rate_max
idx_at <- function(v) which(sec[[COLS$vo2]] >= v)[1]
hr_at  <- function(v) {                     # rolling HR at that moment, or the nearest within 30 s
  i <- idx_at(v); if (is.na(v) || is.na(i) || !has("hr")) return(NA)
  h <- sec[[COLS$hr]]; if (!is.na(h[i])) return(h[i])
  near <- which(!is.na(h) & abs(sec[[time_col]] - sec[[time_col]][i]) <= 30)
  if (length(near)) h[near[which.min(abs(near - i))]] else NA
}
to_mlkg <- function(v) if (!is.null(BODY_MASS_KG)) v * (1000 / vo2_unit_scale) / BODY_MASS_KG else NA

thr_table <- NULL
if (!is.null(VO2_GET) || !is.null(VO2_RCP)) {
  at <- function(v) {
    i <- idx_at(v)
    if (is.na(i)) return(NULL)
    data.frame(VO2 = v, `% of VO2peak` = 100 * v / peak$vo2max_absolute, `VO2 (mL/kg/min)` = to_mlkg(v),
               `Time into test (min:s)` = sprintf("%d:%02d", floor(sec[[time_col]][i] / 60), round(sec[[time_col]][i] %% 60)),
               `Heart rate (bpm)` = if (has("hr")) sec[[COLS$hr]][i] else NA,
               `% of peak HR` = if (has("hr")) 100 * sec[[COLS$hr]][i] / hr_peak else NA,
               RER = if (has("rer")) sec[[COLS$rer]][i] else NA, check.names = FALSE)
  }
  thr_table <- do.call(rbind, Filter(Negate(is.null), list(
    if (!is.null(VO2_GET) && !is.null(r <- at(VO2_GET))) cbind(Threshold = "Gas exchange threshold (GET)", Source = thr_source[["GET"]], r),
    if (!is.null(VO2_RCP) && !is.null(r <- at(VO2_RCP))) cbind(Threshold = "Respiratory compensation point (RCP)", Source = thr_source[["RCP"]], r))))
}

# Training zones as heart rates. Three-zone model (Jamnick et al., 2020):
# moderate below the GET, heavy from the GET to the RCP, severe above the RCP.
base_rows <- clean$protocol_phase == "baseline" & !clean$outlier & clean[[time_col]] > -60
vo2_base  <- mean(clean[[COLS$vo2]][base_rows], na.rm = TRUE)
rer_at    <- function(v) { i <- idx_at(v); if (is.na(v) || is.na(i) || !has("rer")) NA else sec[[COLS$rer]][i] }
kcal_at   <- function(v) {
  r <- rer_at(v)
  if (is.na(v) || is.na(r)) return(NA)
  tryCatch(vo2_to_energy(v * (1000 / vo2_unit_scale), rer = r, from = "mL/min", to = "kcal/min"), error = function(e) NA)
}
mets_of <- function(v) if (is.null(BODY_MASS_KG)) NA else to_mlkg(v) / 3.5

use3 <- c("Base endurance, recovery, warm-up", "Tempo and threshold work", "Intervals (minutes)")
use2 <- c("Continuous endurance and tempo work", "Intervals above VT2")

make_zones <- function(model) {
  if (!has("hr")) return(NULL)
  z <- function(zone, name, domain, use, hr_from, hr_to, vo2_from, vo2_to) data.frame(
    Zone = zone, Name = name, Domain = domain, Use = use,
    hr_from = hr_from, hr_to = hr_to, vo2_from = vo2_from, vo2_to = vo2_to)
  # Two-zone model: used only when the GET is not identifiable and the RCP is set
  if (model == 2) {
    if (!is.null(VO2_GET) || is.null(VO2_RCP)) return(NULL)
    hr_rcp <- hr_at(VO2_RCP)
    return(rbind(
      z("Zone 1", "Below VT2", "Moderate and heavy (VT1 not identified)", use2[1], NA, hr_rcp, NA, VO2_RCP),
      z("Zone 2", "Above VT2", "Severe (> VT2)", use2[2], hr_rcp, hr_peak, VO2_RCP, peak$vo2max_absolute)))
  }
  if (is.null(VO2_GET)) return(NULL)
  hr_get <- hr_at(VO2_GET)
  if (is.null(VO2_RCP)) return(rbind(
    z("Zone 1", "Moderate", "Moderate (< VT1)", use3[1], NA, hr_get, NA, VO2_GET),
    z("Zone 2+", "Above VT1", "Heavy and severe (VT2 not identified)", "Enter VO2_RCP to separate heavy and severe",
      hr_get, hr_peak, VO2_GET, peak$vo2max_absolute)))
  hr_rcp <- hr_at(VO2_RCP)
  if (model == 3) rbind(
    z("Zone 1", "Moderate", "Moderate (< VT1)", use3[1], NA, hr_get, NA, VO2_GET),
    z("Zone 2", "Heavy", "Heavy (VT1–VT2)", use3[2], hr_get, hr_rcp, VO2_GET, VO2_RCP),
    z("Zone 3", "Severe", "Severe (> VT2)", use3[3], hr_rcp, hr_peak, VO2_RCP, peak$vo2max_absolute)) else NULL
}
zones2 <- make_zones(2); zones3 <- make_zones(3)

rng <- function(a, b, d = 0) {
  f <- function(x) formatC(x, format = "f", digits = d)
  ifelse(is.na(a) & is.na(b), "–",
         ifelse(is.na(a), paste0("< ", f(b)), ifelse(is.na(b), paste0("> ", f(a)), paste0(f(a), "–", f(b)))))
}
zone_table <- function(zones) {
  if (is.null(zones)) return(NULL)
  last_open <- seq_len(nrow(zones)) == nrow(zones)   # the top zone runs to the peak
  vf <- zones$vo2_from; vt <- zones$vo2_to
  kf <- vapply(vf, kcal_at, numeric(1)); kt <- vapply(vt, kcal_at, numeric(1))
  out <- data.frame(Zone = zones$Zone, Name = zones$Name, Domain = zones$Domain,
                    `Heart rate (bpm)` = rng(zones$hr_from, zones$hr_to),
                    `% of peak HR` = rng(100 * zones$hr_from / hr_peak, 100 * zones$hr_to / hr_peak),
                    VO2 = rng(vf, vt, 2),
                    `% of VO2peak` = rng(100 * vf / peak$vo2max_absolute, 100 * vt / peak$vo2max_absolute),
                    METs = rng(vapply(vf, mets_of, numeric(1)), vapply(vt, mets_of, numeric(1)), 1),
                    `Energy (kcal/min)` = rng(kf, kt, 1),
                    Use = zones$Use, check.names = FALSE)
  out
}
zone_tab2 <- zone_table(zones2); zone_tab3 <- zone_table(zones3)

# Where each threshold lies on every axis that a figure uses
thr_pts <- NULL
for (nm in c("GET", "RCP")) {
  v <- if (nm == "GET") VO2_GET else VO2_RCP
  if (is.null(v)) next
  i <- idx_at(v); if (is.na(i)) next
  thr_pts <- rbind(thr_pts, data.frame(
    name = nm, label = if (nm == "GET") "VT1" else "VT2",
    vo2 = v, t = sec[[time_col]][i], vco2 = sec[[COLS$vco2]][i], ve = sec[[COLS$ve]][i],
    vt = if (has("vt")) sec[[COLS$vt]][i] else NA, rer = if (has("rer")) sec[[COLS$rer]][i] else NA,
    pct = 100 * v / peak$vo2max_absolute, hr = hr_at(v)))
}
thr_col <- c(GET = WB[["brown"]], RCP = WB[["cardinal"]])
add_thr <- function(p, axis, scale = 1, label = TRUE) {
  if (is.null(thr_pts)) return(p)
  # GET labelled left of its line and RCP right of it, so that close lines stay readable
  for (k in seq_len(nrow(thr_pts))) {                     # one layer per threshold (works with facets)
    d <- thr_pts[k, ]; d$x <- d[[axis]] * scale
    p <- p + geom_vline(data = d, aes(xintercept = x), colour = thr_col[[d$name]], linetype = "dashed",
                        linewidth = 0.5, inherit.aes = FALSE)
    if (label) p <- p + geom_text(data = d, aes(x = x, y = Inf, label = label), colour = thr_col[[d$name]],
                                  hjust = if (d$name == "GET") 1.1 else -0.1, vjust = 1.4, size = 3, fontface = "bold",
                                  inherit.aes = FALSE)
  }
  p
}


## ---- 6. Fat and carbohydrate metabolism ------------------------------------------

test_rows <- df[[time_col]] > BASELINE_LENGTH & df[[time_col]] <= test_end_s + BASELINE_LENGTH
ox <- substrate_oxidation(df, vo2_column = COLS$vo2, vco2_column = COLS$vco2)
totals <- substrate_totals(ox, from = BASELINE_LENGTH, to = test_end_s + BASELINE_LENGTH)
# 30-s bins of the test, outliers removed
bins <- clean[clean$protocol_phase %in% c("ramp", "step") & !clean$outlier, ]
bins <- as.data.frame(substrate_oxidation(perform_average(interpolate(bins), type = "bin", bins = 30),
                                          vo2_column = COLS$vo2, vco2_column = COLS$vco2))
bins$pct_peak <- 100 * bins[[COLS$vo2]] / peak$vo2max_absolute
bins$cho_energy <- 100 - bins$fat_energy

# Fatmax and the crossover. whippr's fatmax() needs a staged test with at least
# four completed stages at an RER of 1 or less, averaged over the last minute of
# each stage. When the test has fewer, the same markers are estimated from the
# 30-s averages of the graded test, with whippr's method: a third-order
# polynomial through zero of fat oxidation against VO2 (RER <= 1), its highest
# point (MFO, Fatmax), the Fatmax zone within 10% of the MFO, Fatmin where the
# RER reaches 1, and the crossover where carbohydrate gives CROSSOVER_PERCENT
# of the energy. The estimate is not a steady-state measurement.
fat_whippr <- NULL; fat_note <- NULL
if (PROTOCOL_TYPE == "step") {
  st <- tryCatch(incremental_normalize(df, incremental_type = "step", baseline_length = BASELINE_LENGTH,
                                       test_end = TEST_END, work_rate_magic = TRUE, baseline_intensity = 0,
                                       step_start = 1, step_increase = 1, step_length = STAGE_LENGTH, verbose = FALSE),
                 error = function(e) NULL)
  if (!is.null(st))
    fat_whippr <- tryCatch(fatmax(st, vo2_column = COLS$vo2, vco2_column = COLS$vco2,
                                  heart_rate_column = col_or_null("hr"), vo2max = peak,
                                  crossover = CROSSOVER_PERCENT, verbose = FALSE),
                           error = function(e) { fat_note <<- conditionMessage(e); NULL })
} else fat_note <- "whippr's fatmax() needs a staged test."

interp_at <- function(x, y, level) {   # first x where y reaches level, by straight line between points
  i <- which(y >= level)[1]
  if (is.na(i)) return(NA); if (i == 1) return(x[1])
  x[i - 1] + (level - y[i - 1]) * (x[i] - x[i - 1]) / (y[i] - y[i - 1])
}
fb <- bins[is.finite(bins$fat_oxidation) & bins$rer <= 1, ]
fat_est <- NULL; fat_fit <- NULL
if (nrow(fb) >= 5) {
  fv <- fb[[COLS$vo2]]; ff <- fb$fat_oxidation
  poly <- stats::lm(ff ~ 0 + fv + I(fv^2) + I(fv^3))
  grid <- seq(min(fv), max(fv), length.out = 400)
  pred <- pmax(as.numeric(stats::predict(poly, data.frame(fv = grid))), 0)
  fat_fit <- data.frame(vo2 = grid, fat = pred, pct = 100 * grid / peak$vo2max_absolute)
  mfo <- max(pred); vmfo <- grid[which.max(pred)]; zone_v <- range(grid[pred >= 0.9 * mfo])
  v_fatmin <- interp_at(bins[[COLS$vo2]], bins$rer, 1)
  v_cross  <- interp_at(bins[[COLS$vo2]], bins$cho_energy, CROSSOVER_PERCENT)
  fpred <- function(v) if (is.na(v)) NA else max(0, as.numeric(stats::predict(poly, data.frame(fv = v))))
  mk <- function(marker, v, fat) data.frame(Marker = marker, vo2 = v, pct = 100 * v / peak$vo2max_absolute,
                                            hr = hr_at(v), fat = fat)
  fat_est <- rbind(mk("Fatmax (MFO)", vmfo, mfo),
                   mk("Fatmax zone, lower", zone_v[1], fpred(zone_v[1])),
                   mk("Fatmax zone, upper", zone_v[2], fpred(zone_v[2])),
                   mk(paste0("Crossover (", CROSSOVER_PERCENT, "% of energy from carbohydrate)"), v_cross, fpred(v_cross)),
                   mk("Fatmin (RER reaches 1.0)", v_fatmin, 0))
}
fat_markers <- if (!is.null(fat_whippr)) {
  fw <- as.data.frame(fat_whippr)
  data.frame(Marker = fw$marker, vo2 = fw$vo2, pct = fw$percent_vo2max %||% (100 * fw$vo2 / peak$vo2max_absolute),
             hr = fw$heart_rate %||% NA, fat = fw$fat_oxidation)
} else fat_est
fat_source <- if (!is.null(fat_whippr)) "whippr fatmax(), last minute of each stage" else
  "estimated from 30-s averages of the graded test"

# Fat-burning zone: the Fatmax zone (fat oxidation within 10% of the MFO) as heart rates
fat_zone <- NULL
if (!is.null(fat_markers)) {
  zl <- fat_markers[grepl("zone.*low", fat_markers$Marker, ignore.case = TRUE), ]; zu <- fat_markers[grepl("zone.*up", fat_markers$Marker, ignore.case = TRUE), ]
  if (nrow(zl) && nrow(zu)) fat_zone <- data.frame(vo2_lo = zl$vo2[1], vo2_hi = zu$vo2[1], pct_lo = zl$pct[1], pct_hi = zu$pct[1],
                                                   hr_lo = hr_at(zl$vo2[1]), hr_hi = hr_at(zu$vo2[1]))
}


## ---- 6c. Workbench measures --------------------------------------------------------
# The interpretive measures of the Workbench, with FRIEND normative values
# where they exist. Times are given on the cart clock (time in
# the file, as in the exported spreadsheet) and as time into the test.

fmt <- function(x, d = 2) {
  if (is.null(x) || !length(x)) return("\u2013")
  ifelse(is.na(x), "\u2013", formatC(x, format = "f", digits = d, big.mark = ","))
}
vo2_lab <- if (vo2_unit_scale == 1) "L/min" else "mL/min"
ve_peak <- max(sec[[COLS$ve]], na.rm = TRUE)   # highest 30-s rolling VE
br_val <- if (!is.null(MVV)) 100 * (1 - ve_peak / MVV) else NA
t_cart <- function(t) t + BASELINE_LENGTH                     # s since the first breath in the file
mmss   <- function(s) ifelse(is.na(s), "–", sprintf("%d:%02d", floor(s / 60), floor(s %% 60)))
male   <- identical(SEX, "male")
sex_lab <- if (is.null(SEX)) "–" else if (male) "men" else "women"
decade <- function(a, labs) {                                 # the table row nearest the age
  lo <- as.numeric(sub("-.*", "", labs))
  labs[which.min(abs(pmin(pmax(a, lo), lo + 9) - a) + abs(lo + 4.5 - a) / 100)]
}
band_of <- function(x, cuts, pcts) {                          # percentile band that holds x
  if (is.na(x) || any(is.na(cuts))) return("–")
  lab <- function(p) paste0(p, "th")
  if (x < cuts[1]) return(paste0("<", lab(pcts[1])))
  if (x >= cuts[length(cuts)]) return(paste0(">", lab(pcts[length(pcts)])))
  i <- max(which(cuts <= x)); paste0(lab(pcts[i]), "–", lab(pcts[i + 1]))
}
ftab <- function(txt) {                                       # a percentile table written as text
  z <- utils::read.table(text = txt, header = TRUE, check.names = FALSE, stringsAsFactors = FALSE)
  rownames(z) <- z$Age; z$Age <- NULL; z
}
# FRIEND VO2max percentiles, treadmill (Kaminsky et al., 2015), mL/kg/min
friend_vo2 <- list(
  male = ftab("Age 10 25 50 75 90
    20-29 32.1 40.1 48.0 55.2 61.8
    30-39 30.2 35.9 42.4 49.2 56.5
    40-49 26.8 31.9 37.8 45.0 52.1
    50-59 22.8 27.1 32.6 39.7 45.6
    60-69 19.8 23.7 28.2 34.5 40.3
    70-79 17.1 20.4 24.4 30.4 36.6"),
  female = ftab("Age 10 25 50 75 90
    20-29 23.9 30.5 37.6 44.7 51.3
    30-39 20.9 25.3 30.2 36.1 41.4
    40-49 18.8 22.1 26.7 32.4 38.4
    50-59 17.3 19.9 23.4 27.6 32.0
    60-69 14.6 17.2 20.0 23.8 27.0
    70-79 13.6 15.6 18.3 20.8 23.1"))
# FRIEND peak VE percentiles, treadmill (Kaminsky et al., 2018), L/min
friend_ve <- list(
  male = ftab("Age 10 25 50 75 90
    20-29 89 113 132 151 168
    30-39 93 106 121 137 152
    40-49 81 96 114 130 146
    50-59 73 86 102 120 136
    60-69 64 77 91 108 122
    70-79 50 63 76 90 115"),
  female = ftab("Age 10 25 50 75 90
    20-29 60 74 89 103 116
    30-39 53 63 76 91 105
    40-49 52 62 74 85 94
    50-59 47 56 65 76 86
    60-69 42 49 58 69 78
    70-79 36 45 52 63 68"))
# FRIEND peak VE / MVV (MVV = FEV1 x 35) percentiles (Kaminsky et al., 2018)
friend_ratio <- list(
  male = ftab("Age 10 50 90
    20-29 0.51 0.71 0.88
    30-39 0.53 0.70 0.87
    40-49 0.48 0.69 0.89
    50-59 0.48 0.67 0.88
    60-69 0.46 0.64 0.84
    70-79 0.40 0.59 0.85"),
  female = ftab("Age 10 50 90
    20-29 0.45 0.64 0.82
    30-39 0.42 0.61 0.81
    40-49 0.46 0.63 0.81
    50-59 0.45 0.63 0.81
    60-69 0.45 0.62 0.80
    70-79 0.47 0.65 0.84"))
# FRIEND VE/VCO2 slope percentiles, treadmill (Arena et al., 2021)
friend_slope <- list(
  male = ftab("Age 10 30 50 70 90
    20-29 22.5 25.4 27.1 29.3 33.0
    30-39 21.9 24.6 26.7 28.3 31.6
    40-49 21.9 24.1 25.8 28.9 32.7
    50-59 23.0 25.5 27.3 29.3 32.5
    60-69 24.9 27.0 29.4 33.0 36.5
    70-79 24.5 28.7 30.7 32.9 37.2
    80-89 29.6 31.9 33.9 36.6 41.2"),
  female = ftab("Age 10 30 50 70 90
    20-29 23.5 26.8 28.5 31.0 33.8
    30-39 22.3 25.4 27.6 30.0 32.9
    40-49 21.9 25.4 27.9 30.3 34.4
    50-59 22.8 25.8 27.7 30.2 32.6
    60-69 24.7 27.7 29.9 32.4 36.8
    70-79 26.3 29.7 32.0 34.3 39.1
    80-89 29.2 32.6 33.7 36.4 44.5"))
vt1_ref <- if (is.null(SEX)) c(62.6, 11.3) else if (male) c(60.9, 10.9) else c(64.5, 11.5)   # Vainshelboim et al., 2020
ref_row <- function(tab) {
  if (is.null(SEX) || is.null(AGE)) return(NULL)
  t <- tab[[SEX]]; r <- decade(AGE, rownames(t)); list(age = r, cuts = unlist(t[r, ]), pcts = as.numeric(names(t)))
}

# Fitness: relative peak VO2 against the FRIEND table
rv <- ref_row(friend_vo2)
vo2_band <- if (is.null(rv)) "–" else band_of(rel_peak, rv$cuts, rv$pcts)
vo2_p50  <- if (is.null(rv)) NA else rv$cuts[["50"]]

# Thresholds
thr_info <- function(nm) {
  if (is.null(thr_pts) || !nm %in% thr_pts$name) return(NULL)
  thr_pts[thr_pts$name == nm, , drop = FALSE]
}
vt1 <- thr_info("GET"); vt2 <- thr_info("RCP")
ws_thr <- do.call(rbind, lapply(list(list("VT1 (gas exchange threshold)", vt1), list("VT2 (respiratory compensation point)", vt2)),
  function(z) {
    r <- z[[2]]
    data.frame(Threshold = z[[1]],
               `Time, cart clock (min:s)` = if (is.null(r)) "Not identified" else mmss(t_cart(r$t)),
               `Time into test (min:s)` = if (is.null(r)) "–" else mmss(r$t),
               VO2 = if (is.null(r)) NA else r$vo2, `HR (bpm)` = if (is.null(r)) NA else r$hr,
               `% Peak VO2` = if (is.null(r)) NA else r$pct, check.names = FALSE)
  }))

# Cardiovascular: chronotropic response and O2 pulse
base_hr <- if (has("hr")) df[[COLS$hr]][df[[time_col]] <= BASELINE_LENGTH] else NULL
hr_rest <- HR_REST %||% (if (length(base_hr) && any(!is.na(base_hr))) round(stats::median(base_hr, na.rm = TRUE)) else NA)
hr_rest_src <- if (!is.null(HR_REST)) "entered" else "median HR of the standing baseline (higher than a seated resting HR)"
apmhr <- if (is.null(AGE)) NA else 220 - AGE
pct_apmhr <- 100 * hr_peak / apmhr
hrr_pct <- 100 * (hr_peak - hr_rest) / (apmhr - hr_rest)
o2p_scale <- if (vo2_unit_scale == 1) 1000 else 1
o2p <- if (has("hr")) data.frame(t = sec[[time_col]], hr = sec[[COLS$hr]], vo2 = sec[[COLS$vo2]],
                                 o2p = o2p_scale * sec[[COLS$vo2]] / sec[[COLS$hr]]) else NULL
if (!is.null(o2p)) o2p$o2p[!is.finite(o2p$o2p)] <- NA
o2p_peak <- if (is.null(o2p)) NA else max(o2p$o2p, na.rm = TRUE)
o2p_peak_t <- if (is.null(o2p)) NA else o2p$t[which.max(o2p$o2p)]
o2p_pred <- if (is.null(AGE) || is.null(SEX)) NA else 23.2 - 0.09 * AGE - 6.6 * (!male)      # Arena et al., 2020
o2p_pct <- 100 * o2p_peak / o2p_pred
# Pattern over the last two stages (last 6 min of a step test, last quarter of a ramp)
late_win <- if (PROTOCOL_TYPE == "step") 2 * STAGE_LENGTH else 0.25 * test_end_s
o2p_pattern <- "–"; o2p_slope <- NA; o2p_drop <- NA
if (!is.null(o2p)) {
  lw <- o2p[o2p$t >= test_end_s - late_win & is.finite(o2p$o2p), ]
  lw <- lw[seq(1, nrow(lw), by = 10), ]                       # one point every 10 s
  if (nrow(lw) >= 6) {
    f <- summary(stats::lm(o2p ~ I(t / 60), data = lw))$coefficients
    o2p_slope <- f[2, 1]; p_s <- f[2, 4]
    end_val <- mean(utils::tail(lw$o2p, 3))
    o2p_drop <- 100 * (1 - end_val / max(lw$o2p))
    o2p_pattern <- if (o2p_slope < 0 && p_s < 0.05 || o2p_drop >= 5) "Turns downward" else
      if (o2p_slope > 0 && p_s < 0.05) "Rises to the end" else "Plateaus"
  }
}
hr_peak_t <- if (has("hr")) sec[[time_col]][which.max(sec[[COLS$hr]])] else NA

# Ventilatory: VT-VE, breathing reserve and VE/VCO2 slope
fev1_used <- FEV1 %||% (if (exists("fev1_pred") && isTRUE(is.finite(fev1_pred))) fev1_pred else NA)
fev1_src  <- if (!is.null(FEV1)) "measured" else if (is.finite(fev1_used)) "predicted (GLI Global)" else "not available"
vt_peak   <- if (has("vt")) max(sec[[COLS$vt]], na.rm = TRUE) else NA
vt_pct_fev1 <- 100 * vt_peak / fev1_used
ve_ratio  <- if (is.null(MVV)) NA else ve_peak / MVV
rve <- ref_row(friend_ve); rra <- ref_row(friend_ratio); rsl <- ref_row(friend_slope)
ve_band    <- if (is.null(rve)) "–" else band_of(ve_peak, rve$cuts, rve$pcts)
ratio_band <- if (is.null(rra)) "–" else band_of(ve_ratio, rra$cuts, rra$pcts)
br_dat <- clean[clean$protocol_phase %in% c("ramp", "step") & !clean$outlier, ]
slope_fit <- function(upto) {
  d <- br_dat[br_dat[[time_col]] <= upto, ]
  if (nrow(d) < 10) return(c(slope = NA, r2 = NA, n = nrow(d)))
  f <- stats::lm(d[[COLS$ve]] ~ d[[COLS$vco2]])
  c(slope = unname(stats::coef(f)[2]) / (if (vo2_unit_scale == 1) 1 else 1000), r2 = summary(f)$r.squared, n = nrow(d))
}
slope_end <- if (!is.null(vt2)) vt2$t else test_end_s
sl_vt2  <- slope_fit(slope_end)                                # start of the test to VT2
sl_peak <- slope_fit(test_end_s)                               # FRIEND method: start to peak
slope_band <- if (is.null(rsl)) "–" else band_of(sl_vt2[["slope"]], rsl$cuts, rsl$pcts)

# Metabolic: RER against relative intensity
rer_cross <- NULL; rer_above_min <- NA; rer_above_pct <- NA
if (has("rer")) {
  rr <- sec[[COLS$rer]]; up <- !is.na(rr) & rr >= 1
  for (i in which(up)) {                                       # first time it reaches 1.0 and stays for 60 s
    j <- i:min(length(up), i + 60)
    if (mean(up[j]) >= 0.95) { rer_cross <- list(t = sec[[time_col]][i], pct = 100 * sec[[COLS$vo2]][i] / peak$vo2max_absolute); break }
  }
  dt <- stats::median(diff(sec[[time_col]]), na.rm = TRUE)
  rer_above_min <- sum(rr > 1, na.rm = TRUE) * dt / 60
  rer_above_pct <- 100 * rer_above_min * 60 / test_end_s
}
# Workbench indices (Crawford): RER reaching 1.0 well before VT2 (a dissociation
# of the two) is read as better lactate metabolism, and the time spent above VT2
# as a surrogate of anaerobic capacity. Neither has an established normative range.
rer_vt2_gap <- if (!is.null(vt2) && !is.null(rer_cross)) vt2$pct - rer_cross$pct else NA   # positive: RER 1.0 comes first
t_above_vt2 <- if (!is.null(vt2)) (test_end_s - vt2$t) / 60 else NA
pct_above_vt2 <- 100 * t_above_vt2 * 60 / test_end_s

# Normative comparison table. The calls are a
# mechanical read of each value against its benchmark; the rules are this tool's.
cmp <- function(x, lo, hi) if (is.na(x)) "–" else if (x < lo) "Below" else if (x > hi) "Above" else "Meets"
yes_no <- function(ok) if (is.na(ok)) "–" else if (ok) "Meets" else "Below"
norm_tab <- data.frame(
  Variable = c("Relative peak VO2 (mL/kg/min)", "VT1 (% Peak VO2)", "VT2 (% Peak VO2)",
               "RER crosses 1.0 (% Peak VO2), relative to VT2", "Time above RER 1.0", "Time above VT2", "Peak RER",
               "Peak HR (% age-predicted max)", "HR reserve achieved (%)", "O2 pulse pattern across the test",
               "Peak O2 pulse (% of FRIEND-predicted)", "Peak VE (L/min)", "Peak VE / MVV",
               "VE/VCO2 slope (start of the test to VT2)"),
  Value = c(fmt(rel_peak, 1), if (is.null(vt1)) "Not identified" else fmt(vt1$pct, 0),
            if (is.null(vt2)) "Not identified" else fmt(vt2$pct, 0),
            if (is.null(rer_cross)) "Does not cross" else fmt(rer_cross$pct, 0),
            if (is.na(rer_above_min)) "–" else sprintf("%.1f min (%.0f%% of the test)", rer_above_min, rer_above_pct),
            if (is.na(t_above_vt2)) "–" else sprintf("%.1f min (%.0f%% of the test)", t_above_vt2, pct_above_vt2),
            fmt(peak$rer_max), fmt(pct_apmhr, 0), fmt(hrr_pct, 0), o2p_pattern, fmt(o2p_pct, 0),
            fmt(ve_peak, 0), fmt(ve_ratio), fmt(sl_vt2[["slope"]], 1)),
  Benchmark = c(if (is.na(vo2_p50)) "50th percentile for age and sex (FRIEND)" else sprintf("50th percentile %.1f (%s, %s; FRIEND)", vo2_p50, sex_lab, rv$age),
                sprintf("%.1f ± %.1f%% (%s; FRIEND)", vt1_ref[1], vt1_ref[2], if (is.null(SEX)) "all adults" else sex_lab),
                "≈ 85–90% (working estimate; no FRIEND reference)",
                paste0(if (is.null(vt2)) "At or before VT2" else sprintf("At or before VT2 (%.0f%%)", vt2$pct),
                       "; the further before VT2, the better the lactate metabolism (Workbench index)"),
                "No established normative range (descriptive only)",
                "Surrogate of anaerobic capacity (Workbench index); no normative range",
                "≥ 1.10–1.15 (secondary effort marker; protocol dependent)",
                "≥ 85%", "≥ 80%", "Progressive rise; no early plateau or downturn",
                "≈ 100% of predicted", if (is.null(rve)) "50th percentile (FRIEND)" else sprintf("50th percentile %d L/min (%s, %s; FRIEND)", rve$cuts[["50"]], sex_lab, rve$age),
                "10th–90th percentile band (FRIEND); a high ratio alone is not abnormal in a fit person",
                "Below 30 is a normal response through the sixth decade (FRIEND)"),
  Percentile = c(vo2_band, "–", "–", "–", "–", "–", "–", "–", "–", "–", "–", ve_band, ratio_band,
                 if (slope_band == "–") "–" else paste(slope_band, "(higher = less efficient)")),
  Comparison = c(if (is.na(vo2_p50)) "–" else if (rel_peak >= vo2_p50) "Above" else "Below",
                 if (is.null(vt1)) "–" else cmp(vt1$pct, vt1_ref[1] - vt1_ref[2], vt1_ref[1] + vt1_ref[2]),
                 if (is.null(vt2)) "–" else cmp(vt2$pct, 85, 90),
                 if (is.null(vt2)) "–" else if (is.null(rer_cross)) "Below" else if (rer_cross$pct <= vt2$pct) "Meets" else "Above",
                 "Descriptive", "Descriptive", yes_no(peak$rer_max >= 1.10), yes_no(pct_apmhr >= 85), yes_no(hrr_pct >= 80),
                 if (o2p_pattern == "–") "–" else if (o2p_pattern == "Rises to the end") "Meets" else "Below",
                 cmp(o2p_pct, 90, 110),
                 if (is.null(rve)) "–" else if (ve_peak >= rve$cuts[["50"]]) "Above" else "Below",
                 if (is.null(rra) || is.na(ve_ratio)) "–" else cmp(ve_ratio, rra$cuts[["10"]], rra$cuts[["90"]]),
                 if (is.na(sl_vt2[["slope"]])) "–" else if (sl_vt2[["slope"]] < 30) "Meets" else "Above"),
  check.names = FALSE)


## ---- 7. Figures ---------------------------------------------------------------

save_fig <- function(plot, name, w = 8, h = 5) {
  f <- file.path(fig_dir, paste0(name, ".png"))
  ggsave(f, plot, width = w, height = h, dpi = 150, bg = WB[["cream"]])
  f
}
figs <- list()

# Data cleaning
p_out <- autoplot(clean)
if (!is.null(p_out$labels$subtitle))   # whippr's subtitle names its own red; here they are gray
  p_out$labels$subtitle <- sub("(red)", "(gray)", p_out$labels$subtitle, fixed = TRUE)
figs$outliers <- save_fig(p_out, "outliers", 9, 4.5)
if (!is.null(hr_raw)) {
  hr_chk <- data.frame(t = df[[time_col]] / 60, hr = hr_raw, status = ifelse(is.na(df[[COLS$hr]]), "Removed", "Kept"))
  hr_chk <- hr_chk[!is.na(hr_chk$hr) & hr_chk$hr > 0, ]
  p_hr <- ggplot(hr_chk, aes(t, hr, colour = status)) + geom_point(size = 1.5) +
    scale_colour_manual(values = c(Kept = WB[["black"]], Removed = WB[["red"]])) +
    geom_vline(xintercept = BASELINE_LENGTH / 60, colour = WB[["gray"]]) +
    labs(x = "Time in the file (min)", y = "Heart rate (bpm)", colour = NULL, title = "Heart rate as recorded",
         subtitle = "Breaths removed as dropouts or spikes in red; gray line: end of baseline") +
    theme_whippr() + theme(legend.position = "top")
  figs$hr <- save_fig(p_hr, "heart_rate_cleaning", 9, 4)
}

# Cardiorespiratory fitness
figs$vo2max <- save_fig(add_thr(autoplot(peak), "t"), "vo2peak", 9, 4.8)
if (!is.null(pct)) figs$percentile <- save_fig(autoplot(pct), "friend_percentile", 8, 4)

# Indices: each panel is checked, because in whippr 1.0.0 the O2 pulse panel can
# fail to draw ("non-finite location and/or size for viewport") and take the next
# panel with it. A failed O2 pulse panel is redrawn from the same 10-s averages.
figs$indices <- tryCatch({
  p_ind <- autoplot(indices)
  panels <- lapply(seq_along(p_ind), function(i) p_ind[[i]])
  panels <- lapply(panels, function(p) {
    ok <- tryCatch({ grDevices::pdf(NULL); on.exit(grDevices::dev.off()); print(p); TRUE }, error = function(e) FALSE)
    if (ok) return(p)
    if (!is.null(p$data) && "pulse" %in% names(p$data))
      return(ggplot(p$data, aes(time, pulse)) + geom_line(colour = WB[["red"]], linewidth = 0.8, na.rm = TRUE) +
               labs(title = "O2 pulse", subtitle = "10-s averages: VO2 over heart rate",
                    x = "Time (s)", y = "O2 pulse (mL/beat)") + theme_whippr())
    NULL
  })
  panels <- Filter(Negate(is.null), panels)
  save_fig(wrap_plots(panels, ncol = 2), "indices", 10, 4 * ceiling(length(panels) / 2))
}, error = function(e) NULL)

# Thresholds
figs$thresholds <- save_fig(plot_thresholds_wb(test, vo2_column = COLS$vo2, vco2_column = COLS$vco2,
                                                ve_column = COLS$ve, peto2_column = COLS$peto2,
                                                petco2_column = COLS$petco2,
                                                vo2_get = VO2_GET, vo2_rcp = VO2_RCP), "thresholds", 9, 10)

# Nine-panel plot with the GET and the RCP drawn on each panel whose x axis is
# time, VO2, VCO2 or VE
pw <- plot_wasserman(test, vo2_column = COLS$vo2, vco2_column = COLS$vco2, ve_column = COLS$ve,
                     heart_rate_column = col_or_null("hr"), vt_column = col_or_null("vt"),
                     peto2_column = COLS$peto2, petco2_column = COLS$petco2, mvv = MVV, age = AGE)
for (i in seq_along(pw)) {
  xl <- paste(deparse(pw[[i]]$labels$x), collapse = "")
  axis <- if (grepl("Time", xl)) "t" else if (grepl("CO", xl)) "vco2" else if (grepl('"E"', xl)) "ve" else if (grepl('"O"', xl)) "vo2" else NA
  if (!is.na(axis)) pw[[i]] <- tryCatch(add_thr(pw[[i]], axis, scale = if (axis == "t") 1 / 60 else 1), error = function(e) pw[[i]])
}
figs$wasserman <- save_fig(pw, "wasserman_9_panel", 12, 10)

# Training zones: heart rate across the test over the zone bands
show_fat <- is.null(TABS_SHOWN) || "fat" %in% TABS_SHOWN   # the Fatmax zone appears once fat oxidation is unlocked
zone_fig <- function(zones, name, title) {
  if (is.null(zones)) return(NULL)
  n <- nrow(zones)
  zfill <- switch(as.character(n),
    "3" = c(WB[["gold_tint"]], WB[["tan"]], WB[["cardinal_tint"]]),
    c(WB[["gold_tint"]], WB[["cardinal_tint"]]))
  hr_trace <- sec[!is.na(sec[[COLS$hr]]), c(time_col, COLS$hr)]; names(hr_trace) <- c("t", "hr")
  ylo <- min(hr_trace$hr, zones$hr_to, na.rm = TRUE) - 10; yhi <- max(hr_peak, hr_trace$hr, na.rm = TRUE) + 5
  bands <- data.frame(ymin = ifelse(is.na(zones$hr_from), ylo, zones$hr_from),
                      ymax = ifelse(is.na(zones$hr_to), yhi, zones$hr_to), Zone = factor(zones$Zone, levels = zones$Zone))
  bands$ymax[n] <- yhi
  bands$label <- paste0(zones$Zone, " · ", zones$Name, "\n",
                        ifelse(is.na(zones$hr_from), paste0("< ", round(zones$hr_to), " bpm"),
                               ifelse(seq_len(n) == n, paste0("> ", round(zones$hr_from), " bpm"),
                                      paste0(round(zones$hr_from), "–", round(zones$hr_to), " bpm"))))
  xmax <- max(hr_trace$t) / 60
  bands$ly <- (bands$ymin + bands$ymax) / 2
  gap <- 0.09 * (yhi - ylo)
  for (i in seq_len(n)[-1]) bands$ly[i] <- max(bands$ly[i], bands$ly[i - 1] + gap)
  over <- bands$ly[n] - (yhi - gap / 2); if (over > 0) bands$ly <- bands$ly - over
  for (i in rev(seq_len(n))[-1]) bands$ly[i] <- min(bands$ly[i], bands$ly[i + 1] - gap)
  p <- ggplot() +
    geom_rect(data = bands, aes(xmin = -Inf, xmax = Inf, ymin = ymin, ymax = ymax, fill = Zone), alpha = 0.35) +
    geom_line(data = hr_trace, aes(t / 60, hr), colour = WB[["black"]], linewidth = 0.8) +
    geom_segment(data = bands, aes(x = xmax * 1.005, xend = xmax * 1.015, y = (ymin + ymax) / 2, yend = ly),
                 colour = WB[["text_gray"]], linewidth = 0.3) +
    geom_text(data = bands, aes(x = xmax * 1.02, y = ly, label = label), hjust = 0, size = 3.2, lineheight = 0.9) +
    scale_fill_manual(values = zfill, guide = "none") +
    scale_x_continuous(expand = expansion(mult = c(0.01, 0.34))) +
    coord_cartesian(ylim = c(ylo, yhi), clip = "off") +
    labs(x = "Time into the test (min)", y = "Heart rate (bpm)", title = title,
         subtitle = paste0("Heart rate across the test (30-s rolling averages); colored dashes: thresholds", if (show_fat) "; brown dashed box: Fatmax zone" else "")) +
    theme_whippr()
  if (show_fat && !is.null(fat_zone) && is.finite(fat_zone$hr_hi)) {   # Fatmax band (heart rates within 10% of the MFO)
    fz_lo <- if (is.finite(fat_zone$hr_lo)) fat_zone$hr_lo else ylo
    p <- p + annotate("rect", xmin = -Inf, xmax = Inf, ymin = fz_lo, ymax = fat_zone$hr_hi, fill = NA,
                      colour = WB[["black"]], linetype = "longdash", linewidth = 0.6) +
      annotate("text", x = xmax * 0.995, y = fat_zone$hr_hi, label = "Fatmax zone", hjust = 1, vjust = -0.4,
               size = 3, fontface = "bold")
  }
  if (!is.null(thr_pts)) p <- p +
    geom_hline(data = thr_pts, aes(yintercept = hr), colour = thr_col[thr_pts$name], linetype = "dashed", linewidth = 0.5) +
    geom_text(data = thr_pts, aes(x = 0, y = hr, label = label), colour = thr_col[thr_pts$name], hjust = 0, vjust = -0.4,
              size = 3, fontface = "bold")
  save_fig(p, name, 9.5, 5.2)
}
figs$zones2 <- zone_fig(zones2, "training_zones_2", "Two-zone model: below and above VT2")
figs$zones3 <- zone_fig(zones3, "training_zones_3", "Three-zone model: exercise intensity domains")

# Fat and carbohydrate oxidation across the test
sub_long <- rbind(data.frame(pct = bins$pct_peak, rate = bins$fat_oxidation, Substrate = "Fat"),
                  data.frame(pct = bins$pct_peak, rate = bins$carbohydrate_oxidation, Substrate = "Carbohydrate"))
p_sub <- ggplot(sub_long, aes(pct, rate, colour = Substrate)) +
  geom_path(linewidth = 0.8) + geom_point(size = 1.6) +   # a path, in time order
  scale_colour_manual(values = c(Fat = WB[["black"]], Carbohydrate = WB[["red"]])) +
  labs(x = "VO2 (% of VO2peak)", y = "Oxidation rate (g/min)", colour = NULL,
       title = "Fat and carbohydrate oxidation across the test",
       subtitle = "30-s bins, outliers removed; Jeukendrup and Wallis (2005) equations") +
  theme_whippr() + theme(legend.position = "top")
figs$substrate <- save_fig(add_thr(p_sub, "pct"), "substrate_oxidation", 9, 4.8)

# Crossover: share of the energy from carbohydrate and from fat
cross_row <- if (!is.null(fat_markers)) fat_markers[grepl("^Crossover", fat_markers$Marker), ] else NULL
en_long <- rbind(data.frame(pct = bins$pct_peak, share = bins$cho_energy, Source = "Carbohydrate"),
                 data.frame(pct = bins$pct_peak, share = bins$fat_energy, Source = "Fat"))
p_cross <- ggplot(en_long, aes(pct, share, colour = Source)) +
  geom_hline(yintercept = CROSSOVER_PERCENT, colour = WB[["gray"]], linewidth = 0.4) +
  geom_path(linewidth = 0.8) + geom_point(size = 1.4) +
  scale_colour_manual(values = c(Fat = WB[["black"]], Carbohydrate = WB[["red"]])) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(x = "VO2 (% of VO2peak)", y = "Share of energy (%)", colour = NULL,
       title = "Crossover point",
       subtitle = paste0("Where carbohydrate gives ", CROSSOVER_PERCENT, "% of the energy (Brooks and Mercier, 1994); 30-s bins")) +
  theme_whippr() + theme(legend.position = "top")
if (!is.null(cross_row) && nrow(cross_row) && is.finite(cross_row$pct[1]))
  p_cross <- p_cross + annotate("point", x = cross_row$pct[1], y = CROSSOVER_PERCENT, size = 3.5, colour = WB[["red"]]) +
    annotate("text", x = cross_row$pct[1], y = CROSSOVER_PERCENT, hjust = -0.12, vjust = 1.8, size = 3.4, fontface = "bold",
             label = sprintf("Crossover: %.0f%% of VO2peak", cross_row$pct[1]))
figs$crossover <- save_fig(add_thr(p_cross, "pct"), "crossover", 9, 4.8)

# Fatmax
if (!is.null(fat_whippr)) {
  figs$fatmax <- tryCatch(save_fig(autoplot(fat_whippr), "fatmax", 9, 5), error = function(e) NULL)
} else if (!is.null(fat_fit)) {
  zl <- fat_markers$pct[fat_markers$Marker == "Fatmax zone, lower"]; zu <- fat_markers$pct[fat_markers$Marker == "Fatmax zone, upper"]
  mf <- fat_markers[fat_markers$Marker == "Fatmax (MFO)", ]
  pts <- data.frame(pct = bins$pct_peak, fat = bins$fat_oxidation, used = ifelse(bins$rer <= 1, "RER ≤ 1.0 (fitted)", "RER > 1.0"))
  p_fm <- ggplot() +
    annotate("rect", xmin = zl, xmax = zu, ymin = -Inf, ymax = Inf, fill = WB[["gold_tint"]], alpha = 0.8) +
    geom_point(data = pts, aes(pct, fat, colour = used), size = 2) +
    geom_line(data = fat_fit, aes(pct, fat), colour = WB[["red"]], linewidth = 1) +
    annotate("point", x = mf$pct, y = mf$fat, colour = WB[["red"]], size = 4) +
    annotate("text", x = mf$pct, y = mf$fat, hjust = -0.08, vjust = -1, size = 3.5, fontface = "bold",
             label = sprintf("MFO %.2f g/min at %.0f%% of VO2peak", mf$fat, mf$pct)) +
    scale_colour_manual(values = setNames(c(WB[["black"]], WB[["gray"]]), c("RER ≤ 1.0 (fitted)", "RER > 1.0"))) +
    scale_y_continuous(expand = expansion(mult = c(0.02, 0.15))) +
    labs(x = "VO2 (% of VO2peak)", y = "Fat oxidation (g/min)", colour = NULL, title = "Maximal fat oxidation (Fatmax)",
         subtitle = "Third-order polynomial through zero (as in whippr's fatmax()); gray band: Fatmax zone, within 10% of the MFO") +
    theme_whippr() + theme(legend.position = "top")
  figs$fatmax <- save_fig(add_thr(p_fm, "pct"), "fatmax", 9, 5)
}

# Interpretation figures. Time is on the cart clock, in minutes,
# as in the exported spreadsheet.
b10c <- b10_all
b10c$tm <- t_cart(b10c[[time_col]]) / 60
thr_v <- if (is.null(thr_pts)) NULL else transform(thr_pts, tm = t_cart(t) / 60)
add_vt <- function(p, x = "tm") {                       # VT1 and VT2 as vertical lines
  if (is.null(thr_v)) return(p)
  for (k in seq_len(nrow(thr_v))) {                       # one layer per threshold (works with facets)
    d <- thr_v[k, ]; d$x <- d[[x]]
    p <- p + geom_vline(data = d, aes(xintercept = x), colour = thr_col[[d$name]], linetype = "dashed", linewidth = 0.6, inherit.aes = FALSE) +
      geom_text(data = d, aes(x = x, y = Inf, label = label), colour = thr_col[[d$name]], vjust = 1.4,
                hjust = if (d$name == "GET") 1.15 else -0.15, size = 3.3, fontface = "bold", inherit.aes = FALSE)
  }
  p
}

# Ventilatory equivalents against time
eq <- rbind(data.frame(tm = b10c$tm, value = b10c[[COLS$ve]] / b10c[[COLS$vo2]] * vo2_unit_scale, Series = "VE/VO2"),
            data.frame(tm = b10c$tm, value = b10c[[COLS$ve]] / b10c[[COLS$vco2]] * vo2_unit_scale, Series = "VE/VCO2"))
p_eq <- ggplot(eq, aes(tm, value, colour = Series)) + geom_line(linewidth = 0.7) + geom_point(size = 1.2) +
  scale_colour_manual(values = c("VE/VO2" = WB[["red"]], "VE/VCO2" = WB[["black"]])) +
  labs(x = "Time (min)", y = "Ventilatory equivalent", colour = NULL, title = "Ventilatory equivalents",
       subtitle = "10-s averages, outliers removed; VT1: VE/VO2 rises while VE/VCO2 stays flat; VT2: VE/VCO2 also rises") +
  theme_whippr() + theme(legend.position = "top")
figs$equivalents <- save_fig(add_vt(p_eq), "ventilatory_equivalents_time", 9, 4.8)
if (has("peto2") && has("petco2")) {
  pet <- rbind(data.frame(tm = b10c$tm, value = b10c[[COLS$peto2]], Series = "PETO2"),
               data.frame(tm = b10c$tm, value = b10c[[COLS$petco2]], Series = "PETCO2"))
  p_pet <- ggplot(pet, aes(tm, value, colour = Series)) + geom_line(linewidth = 0.7) + geom_point(size = 1.2) +
    facet_wrap(~Series, ncol = 2, scales = "free_y") +
    scale_colour_manual(values = c(PETO2 = WB[["red"]], PETCO2 = WB[["black"]]), guide = "none") +
    labs(x = "Time (min)", y = "mmHg", title = "End-tidal gases (corroboration)",
         subtitle = "VT1: PETO2 rises while PETCO2 is stable; VT2: PETCO2 falls") +
    theme_whippr()
  figs$petgas <- save_fig(add_vt(p_pet), "end_tidal_time", 9, 4)
}

# Heart rate and O2 pulse against time
if (!is.null(o2p)) {
  hp <- o2p[seq(1, nrow(o2p), by = 5), ]; hp$tm <- t_cart(hp$t) / 60
  k <- max(hp$hr, na.rm = TRUE) / max(hp$o2p, na.rm = TRUE)        # O2 pulse drawn on the right axis
  p_hro2 <- ggplot(hp, aes(tm)) +
    geom_line(aes(y = hr, colour = "Heart rate"), linewidth = 0.8, na.rm = TRUE) +
    geom_line(aes(y = o2p * k, colour = "O2 pulse"), linewidth = 0.8, na.rm = TRUE) +
    scale_colour_manual(values = c("Heart rate" = WB[["black"]], "O2 pulse" = WB[["red"]])) +
    scale_y_continuous(name = "Heart rate (bpm)", sec.axis = sec_axis(~ . / k, name = "O2 pulse (mL/beat)")) +
    labs(x = "Time (min)", colour = NULL, title = "Heart rate and O2 pulse",
         subtitle = "30-s rolling averages; O2 pulse = VO2 (mL/min) / heart rate") +
    theme_whippr() + theme(legend.position = "top", axis.title.y.right = element_text(colour = WB[["red"]]))
  figs$hr_o2p <- save_fig(add_vt(p_hro2), "hr_o2_pulse", 9, 4.8)
}

# Tidal volume against ventilation, with the FEV1 ceiling and the MVV wall
if (has("vt")) {
  vv <- data.frame(ve = br_dat[[COLS$ve]], vt = br_dat[[COLS$vt]])
  p_vtve <- ggplot(vv, aes(ve, vt)) + geom_point(size = 1.3, colour = WB[["text_gray"]], alpha = 0.7) +
    geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = WB[["red"]], linewidth = 0.9, span = 0.5)
  if (is.finite(fev1_used)) p_vtve <- p_vtve + geom_hline(yintercept = fev1_used, colour = WB[["black"]], linewidth = 0.6) +
    annotate("text", x = -Inf, y = fev1_used, hjust = -0.05, vjust = -0.5, size = 3.2,
             label = sprintf("FEV1 ceiling %.2f L (%s)", fev1_used, fev1_src))
  if (!is.null(MVV)) p_vtve <- p_vtve + geom_vline(xintercept = MVV, colour = WB[["dark_red"]], linewidth = 0.8) +
    annotate("text", x = MVV, y = -Inf, hjust = 1.05, vjust = -0.6, size = 3.2, colour = WB[["dark_red"]],
             label = sprintf("MVV wall %.0f L/min", MVV))
  if (!is.null(thr_pts)) p_vtve <- p_vtve +
    geom_point(data = thr_pts, aes(ve, vt), shape = 21, fill = thr_col[thr_pts$name], colour = WB[["cream"]], size = 4.5, stroke = 1.2, inherit.aes = FALSE) +
    geom_label(data = thr_pts, aes(ve, vt, label = label), colour = thr_col[thr_pts$name], vjust = 1.6, size = 3.3,
               fontface = "bold", label.size = 0, fill = WB[["cream"]], inherit.aes = FALSE)
  p_vtve <- p_vtve + expand_limits(x = c(0, if (is.null(MVV)) NA else MVV * 1.05), y = c(0, if (is.finite(fev1_used)) fev1_used * 1.1 else NA)) +
    labs(x = "Minute ventilation, VE (L/min)", y = "Tidal volume, VT (L)", title = "Tidal volume against minute ventilation",
         subtitle = sprintf("Breaths of the test, outliers removed; MVV = FEV1 x %d", MVV_FACTOR)) + theme_whippr()
  figs$vtve <- save_fig(p_vtve, "vt_ve", 9, 5)
}

# VE against VCO2 to VT2
vs <- data.frame(vco2 = br_dat[[COLS$vco2]], ve = br_dat[[COLS$ve]], in_fit = br_dat[[time_col]] <= slope_end)
p_slope <- ggplot(vs, aes(vco2, ve)) +
  geom_point(aes(colour = in_fit), size = 1.4) +
  geom_smooth(data = vs[vs$in_fit, ], method = "lm", formula = y ~ x, se = FALSE, colour = WB[["red"]], linewidth = 1) +
  scale_colour_manual(values = c(`TRUE` = WB[["black"]], `FALSE` = WB[["gray"]]),
                      labels = c(`TRUE` = if (!is.null(vt2)) "Start of the test to VT2 (fitted)" else "Whole test (fitted)", `FALSE` = "After VT2"), name = NULL) +
  annotate("label", x = -Inf, y = Inf, hjust = -0.05, vjust = 1.2, size = 3.5, label.size = 0,
           label = sprintf("Slope %.1f   R² = %.3f", sl_vt2[["slope"]], sl_vt2[["r2"]])) +
  labs(x = paste0("VCO2 (", vo2_lab_fig <- if (vo2_unit_scale == 1) "L/min" else "mL/min", ")"), y = "VE (L/min)",
       title = "VE/VCO2 slope", subtitle = "Breaths of the test, outliers removed; least-squares line") +
  theme_whippr() + theme(legend.position = "top")
figs$slope <- save_fig(p_slope, "ve_vco2_slope", 9, 4.8)

# RER against relative intensity
if (has("rer")) {
  rb <- data.frame(pct = 100 * br_dat[[COLS$vo2]] / peak$vo2max_absolute, rer = br_dat[[COLS$rer]])
  rl <- data.frame(pct = 100 * sec[[COLS$vo2]] / peak$vo2max_absolute, rer = sec[[COLS$rer]])
  p_rer <- ggplot() +
    geom_point(data = rb, aes(pct, rer), colour = WB[["gray"]], size = 1.1) +
    geom_path(data = rl, aes(pct, rer), colour = WB[["red"]], linewidth = 0.9, na.rm = TRUE) +
    geom_hline(yintercept = 1, colour = WB[["black"]], linewidth = 0.6) +
    annotate("text", x = -Inf, y = 1, hjust = -0.05, vjust = -0.5, size = 3.2, label = "RER = 1.0 (buffering threshold)")
  if (!is.null(thr_pts)) p_rer <- p_rer +
    geom_point(data = thr_pts, aes(pct, rer), shape = 21, fill = thr_col[thr_pts$name], colour = WB[["cream"]], size = 4.5, stroke = 1.2) +
    geom_label(data = thr_pts, aes(pct, rer, label = label), colour = thr_col[thr_pts$name], vjust = -0.6, size = 3.3,
               fontface = "bold", label.size = 0, fill = WB[["cream"]])
  if (!is.null(rer_cross)) p_rer <- p_rer +
    annotate("point", x = rer_cross$pct, y = 1, shape = 21, size = 4, fill = WB[["cream"]], colour = WB[["black"]], stroke = 1.2)
  p_rer <- p_rer + labs(x = "Relative exercise intensity (% Peak VO2)", y = "Respiratory exchange ratio (RER)",
                        title = "RER against relative intensity",
                        subtitle = "Gray: breaths; red: 30-s rolling average; open circle: where RER crosses 1.0 and stays above it") +
    theme_whippr()
  figs$rer <- save_fig(p_rer, "rer_relative_intensity", 9, 4.8)
}


## ---- 8. Tables ------------------------------------------------------------------

fmt <- function(x, d = 2) {
  if (is.null(x) || !length(x)) return("\u2013")
  ifelse(is.na(x), "\u2013", formatC(x, format = "f", digits = d, big.mark = ","))
}
vo2_lab <- if (vo2_unit_scale == 1) "L/min" else "mL/min"

participant_tab <- data.frame(
  Item = c("Name", "Test date", "Age", "Sex", "Height", "Body mass"),
  Value = c(participant, TEST_DATE, paste(AGE %||% "–", "y"), tools::toTitleCase(SEX %||% "–"),
            paste(fmt(HEIGHT_CM, 1), "cm"), paste(fmt(BODY_MASS_KG, 1), "kg")))
test_tab <- data.frame(
  Item = c("Mode", "Protocol", "Baseline", "Test duration (after baseline)", "Room (temp / pressure / humidity)", "Data"),
  Value = c(if (!is.null(cart) && !is.na(cart$device)) cart$device else "Treadmill", PROTOCOL_NAME,
            paste0(BASELINE_LENGTH, " s", if (baseline_detected) (if (baseline_found) " (detected from VO2)" else " (start not found; default used)") else ""), sprintf("%d:%02d min:s", floor(test_end_s / 60), round(test_end_s %% 60)),
            paste0(fmt(suppressWarnings(as.numeric(meta_val("temperature"))), 0), " \u00b0C / ",
                   fmt(suppressWarnings(as.numeric(meta_val("pressure"))), 0), " mmHg / ",
                   fmt(suppressWarnings(as.numeric(meta_val("humidity"))), 0), " %"),
            paste0("Breath by breath, ", basename(DATA_FILE))))
quality_tab <- data.frame(
  Item = c("Breaths in the file", "Median time between breaths", "Breaths in the test",
           "Breaths removed as outliers (3 SD local band)", "Heart rate: breaths with no signal (0 bpm)",
           "Heart rate: dropouts and spikes removed"),
  Value = c(nrow(df), paste(fmt(breath_interval, 1), "s"), n_test, sprintf("%d (%.1f%%)", n_out, 100 * n_out / n_test),
            hr_removed[["zero"]], if (CLEAN_HR) hr_removed[["dropout"]] else "not checked"))

peak_tab <- data.frame(
  Measure = c("VO2peak (absolute)", "VO2peak (relative)", "VO2peak (METs)", "Peak heart rate",
              "Age-predicted maximal HR (220 − age)", "Peak RER", "Plateau in VO2", "FRIEND percentile (treadmill)"),
  Value = c(paste(fmt(peak$vo2max_absolute), vo2_lab), paste(fmt(rel_peak, 1), "mL/kg/min"), fmt(rel_peak / 3.5, 1),
            paste0(fmt(peak$heart_rate_max, 0), " bpm", if (CLEAN_HR && !is.null(hr_raw))
              paste0(" (after cleaning; highest recorded ", max(hr_raw, na.rm = TRUE), " bpm)") else ""),
            if (!is.null(AGE)) paste(220 - AGE, "bpm") else "–", fmt(peak$rer_max),
            "Not assessed (needs a work rate)",
            if (!is.null(pct)) paste0(fmt(pct$percentile, 0), "th (", pct$position, ", age ", pct$age_group, ")") else "–"))
sec_crit <- attr(peak, "secondary_criteria")

ind_tab <- as.data.frame(indices)
ind_tab <- ind_tab[, intersect(c("index", "value", "unit", "predicted", "percent_predicted", "lower_limit"), names(ind_tab))]
br_row <- ind_tab[grepl("breathing reserve", ind_tab$index, ignore.case = TRUE), , drop = FALSE]
ve_peak <- max(sec[[COLS$ve]], na.rm = TRUE)   # highest 30-s rolling VE
br_tab <- data.frame(
  Measure = c("Peak ventilation (highest 30-s average)", "Maximal voluntary ventilation (MVV)", "MVV source",
              "Breathing reserve (1 − VEpeak / MVV)", "Peak VE / MVV"),
  Value = c(paste(fmt(ve_peak, 1), "L/min"), if (is.null(MVV)) "–" else paste(fmt(MVV, 1), "L/min"), mvv_source,
            if (is.na(br_val)) "–" else paste0(fmt(br_val, 0), "%"),
            if (is.null(MVV)) "–" else paste0(fmt(100 * ve_peak / MVV, 0), "%")))

sub_tab <- data.frame(
  Measure = c("Energy expended during the test", "Carbohydrate oxidized", "Fat oxidized", "Energy from fat",
              "Mean RER (time-weighted)"),
  Value = c(paste(fmt(totals$energy, 0), "kcal"), paste(fmt(totals$carbohydrate, 1), "g"),
            paste(fmt(totals$fat, 1), "g"), paste(fmt(totals$fat_energy, 1), "%"), fmt(totals$rer)))
fat_tab <- if (is.null(fat_markers)) NULL else data.frame(
  Marker = fat_markers$Marker, VO2 = fmt(fat_markers$vo2), `% of VO2peak` = fmt(fat_markers$pct, 0),
  `Heart rate (bpm)` = fmt(fat_markers$hr, 0), `Fat oxidation (g/min)` = fmt(fat_markers$fat), check.names = FALSE)
if (!is.null(fat_tab)) names(fat_tab)[2] <- paste0("VO2 (", vo2_lab, ")")

write_tab <- function(x, name) if (!is.null(x)) write.csv(x, file.path(tab_dir, paste0(name, ".csv")), row.names = FALSE)
write_tab(participant_tab, "participant"); write_tab(test_tab, "test"); write_tab(quality_tab, "data_quality")
write_tab(peak_tab, "peak_values"); write_tab(avg_table, "vo2peak_by_averaging"); write_tab(ind_tab, "indices")
write_tab(br_tab, "breathing_reserve"); write_tab(sub_tab, "substrate_energy"); write_tab(fat_tab, "fatmax_crossover")
write_tab(ws_thr, "thresholds"); write_tab(auto_rows, "threshold_detection"); write_tab(norm_tab, "normative_comparison")
write_tab(zone_tab2, "training_zones_2"); write_tab(zone_tab3, "training_zones_3")
if (!is.null(sec_crit)) write_tab(as.data.frame(sec_crit), "secondary_criteria")


## ---- 9. HTML report ----------------------------------------------------------------

wb_gt <- function(x, title = NULL, decimals = 2) {
  g <- gt(x)
  num <- names(x)[vapply(x, is.numeric, logical(1))]
  if (length(num) && !is.na(decimals)) g <- fmt_number(g, columns = all_of(num), decimals = decimals)
  g <- sub_missing(g, missing_text = "–")
  if (!is.null(title)) g <- tab_header(g, title = title)
  g |>
    tab_options(table.font.names = c("Helvetica Neue", "Arial", "sans-serif"), table.font.size = px(13), table.font.color = WB[["ink"]],
                table.width = pct(100), heading.align = "left",
                heading.title.font.weight = "bold",
                table.background.color = WB[["panel"]], heading.background.color = WB[["panel"]],
                heading.title.font.size = px(16),
                column_labels.background.color = WB[["brown"]], column_labels.font.weight = "bold",
                table.border.top.color = WB[["gold"]], table.border.top.width = px(3),
                column_labels.border.bottom.color = WB[["gold"]],
                table_body.hlines.color = WB[["rule"]],
                table.border.bottom.color = WB[["brown"]], data_row.padding = px(4)) |>
    tab_style(style = cell_text(color = WB[["cream"]]), locations = cells_column_labels()) |>
    as_raw_html(inline_css = !in_browser)   # inlining needs the V8 package, which webR lacks
}
img <- function(f, caption = NULL) {
  if (is.null(f)) return(NULL)
  tags$figure(tags$img(src = base64enc::dataURI(file = f, mime = "image/png"), style = "width:100%"),
              if (!is.null(caption)) tags$figcaption(caption))
}
para <- function(...) tags$p(HTML(paste0(...)))
note <- function(...) div(class = "note", HTML(paste0(...)))
card <- function(label, value, sub = NULL, accent = FALSE)
  div(class = if (accent) "card accent" else "card", div(class = "label", label), div(class = "value", HTML(value)),
      if (!is.null(sub)) div(class = "sub", HTML(sub)))

# Results at a glance
fm_row <- if (!is.null(fat_markers)) fat_markers[grepl("^Fatmax \\(|^Fatmax$|MFO", fat_markers$Marker), , drop = FALSE] else NULL
thr_card <- function(r, nm, full) card(paste0(nm, " (", full, ")"),
  if (!is.null(r)) paste0(fmt(r$hr, 0), " <small>bpm</small>") else "–",
  if (!is.null(r)) paste0(fmt(r$vo2), " ", vo2_lab, " · ", fmt(r$pct, 0), "% Peak VO2") else "Not identified")
cards <- div(class = "cards",
  card("Peak VO2", paste0(fmt(rel_peak, 1), " <small>mL/kg/min</small>"),
       paste0(fmt(peak$vo2max_absolute), " ", vo2_lab, " · ", vo2_band, " percentile (FRIEND)"), accent = TRUE),
  thr_card(vt1, "VT1", "GET"), thr_card(vt2, "VT2", "RCP"),
  card("Peak heart rate", paste0(fmt(hr_peak, 0), " <small>bpm</small>"),
       if (!is.na(pct_apmhr)) paste0(fmt(pct_apmhr, 0), "% of age-predicted · ", fmt(hrr_pct, 0), "% HR reserve") else NULL),
  card("Peak O2 pulse", paste0(fmt(o2p_peak, 1), " <small>mL/beat</small>"),
       if (!is.na(o2p_pct)) paste0(fmt(o2p_pct, 0), "% of predicted · ", tolower(o2p_pattern)) else NULL),
  card("Breathing reserve", if (is.na(br_val)) "–" else paste0(fmt(br_val, 0), "<small>%</small>"),
       if (is.null(MVV)) "No MVV" else paste0("Peak VE ", fmt(ve_peak, 0), " of MVV ", fmt(MVV, 0), " L/min")),
  card("VE/VCO2 slope", fmt(sl_vt2[["slope"]], 1), paste0("Start of the test to ", if (!is.null(vt2)) "VT2" else "peak", " · ", slope_band, " percentile")),
  card("Peak RER", fmt(peak$rer_max), if (!is.null(rer_cross)) paste0("Crosses 1.0 at ", fmt(rer_cross$pct, 0), "% Peak VO2") else "Does not cross 1.0"),
  card("Maximal fat oxidation", if (!is.null(fm_row) && nrow(fm_row)) paste0(fmt(fm_row$fat[1]), " <small>g/min</small>") else "–",
       if (!is.null(fm_row) && nrow(fm_row)) paste0("at ", fmt(fm_row$pct[1], 0), "% Peak VO2, ", fmt(fm_row$hr[1], 0), " bpm") else NULL),
  card("Fatmax zone", if (!is.null(fat_zone) && is.finite(fat_zone$hr_hi))
         paste0(if (is.finite(fat_zone$hr_lo)) paste0(fmt(fat_zone$hr_lo, 0), "–") else "< ", fmt(fat_zone$hr_hi, 0), " <small>bpm</small>") else "–",
       if (!is.null(fat_zone)) paste0(fmt(fat_zone$pct_lo, 0), "–", fmt(fat_zone$pct_hi, 0), "% Peak VO2") else NULL),
  card("Test", mmss(test_end_s), paste0("Exercise time · energy ", fmt(totals$energy, 0), " kcal")),
  card("Data", sprintf("%.1f<small>%%</small>", 100 * n_out / n_test), "Breaths removed as outliers"))

# Thresholds
ar <- auto_rows
ar$Threshold <- ifelse(ar$Threshold == "GET", "VT1 (GET)", "VT2 (RCP)")
ar$`VO2 at breakpoint` <- round(ar$`VO2 at breakpoint`, if (vo2_unit_scale == 1) 2 else 0)
ar$p <- ifelse(is.na(ar$p), NA, formatC(ar$p, format = "g", digits = 2))
names(ar)[names(ar) == "VO2 at breakpoint"] <- paste0("VO2 at breakpoint (", vo2_lab, ")")
ck <- if (is.null(check_tab)) NULL else transform(check_tab, Passed = ifelse(Passed, "Yes", "No"))
wt <- ws_thr
wt$Benchmark <- c(sprintf("%.1f ± %.1f%% Peak VO2 (%s; FRIEND)", vt1_ref[1], vt1_ref[2], if (is.null(SEX)) "all adults" else sex_lab),
                  "≈ 85–90% Peak VO2 (working estimate)")
wt$VO2 <- fmt(wt$VO2); wt$`HR (bpm)` <- fmt(wt$`HR (bpm)`, 0); wt$`% Peak VO2` <- fmt(wt$`% Peak VO2`, 0)
names(wt)[names(wt) == "VO2"] <- paste0("VO2 (", vo2_lab, ")")

zone_html <- function(zt, title) if (is.null(zt)) NULL else
  HTML(wb_gt(setNames(zt, sub("^VO2$", paste0("VO2 (", vo2_lab, ")"), names(zt))), title, NA))
fat_zone_tab <- if (is.null(fat_zone)) NULL else data.frame(
  Zone = "Fatmax zone (fat-burning zone)",
  `Heart rate (bpm)` = rng(fat_zone$hr_lo, fat_zone$hr_hi),
  VO2 = rng(fat_zone$vo2_lo, fat_zone$vo2_hi, 2), `% Peak VO2` = rng(fat_zone$pct_lo, fat_zone$pct_hi),
  `Fat oxidation` = sprintf("Within 10%% of the MFO (%s g/min)", fmt(fm_row$fat[1])), check.names = FALSE)

# Cardiovascular
cv_tab <- data.frame(
  Measure = c("Resting heart rate", "Age-predicted maximum HR (220 − age)", "85% of age-predicted maximum",
              "Peak heart rate", "Peak HR, % of age-predicted maximum", "Peak HR reserve achieved (peak − rest)",
              "Predicted HR reserve (age-predicted max − rest)", "HR reserve achieved",
              "Peak O2 pulse", "Time of peak O2 pulse (cart clock)", "Predicted peak O2 pulse (23.2 − 0.09 × age − 6.6 × female)",
              "Peak O2 pulse, % of predicted", "O2 pulse over the last two stages", "Plateau or downturn before HR peaked"),
  Value = c(paste0(fmt(hr_rest, 0), " bpm (", hr_rest_src, ")"), paste(fmt(apmhr, 0), "bpm"), paste(fmt(0.85 * apmhr, 0), "bpm"),
            paste(fmt(hr_peak, 0), "bpm"), paste0(fmt(pct_apmhr, 0), "%"), paste(fmt(hr_peak - hr_rest, 0), "bpm"),
            paste(fmt(apmhr - hr_rest, 0), "bpm"), paste0(fmt(hrr_pct, 0), "%"),
            paste(fmt(o2p_peak, 1), "mL/beat"), paste(mmss(t_cart(o2p_peak_t)), "min:s"), paste(fmt(o2p_pred, 1), "mL/beat"),
            paste0(fmt(o2p_pct, 0), "%"),
            if (is.na(o2p_slope)) "–" else sprintf("%s (slope %.2f mL/beat per min; %.0f%% below its late peak at the end)", o2p_pattern, o2p_slope, o2p_drop),
            if (o2p_pattern == "–") "–" else if (o2p_pattern == "Rises to the end") "No" else "Yes"),
  Benchmark = c("", "", "", "", "≥ 85%", "", "", "≥ 80%", "", "", "FRIEND (Arena et al., 2020)", "≈ 100%",
                "Progressive rise", "No"),
  check.names = FALSE)
chrono_ok <- isTRUE(pct_apmhr >= 85) && isTRUE(hrr_pct >= 80)

# Ventilatory
vent_tab <- data.frame(
  Measure = c("FEV1", "MVV", "MVV range (FEV1 × 35 to 40)", "Peak VE (highest 30-s average)", "Breathing reserve (1 − peak VE / MVV)",
              "Peak VE / MVV", "Peak VT (highest 30-s average)", "Peak VT, % of FEV1", "Peak VE percentile (FRIEND)",
              "Peak VE / MVV percentile (FRIEND)"),
  Value = c(paste0(fmt(fev1_used), " L (", fev1_src, ")"), if (is.null(MVV)) "–" else paste0(fmt(MVV, 0), " L/min (", mvv_source, ")"),
            if (is.finite(fev1_used)) paste0(fmt(35 * fev1_used, 0), "–", fmt(40 * fev1_used, 0), " L/min") else "–",
            paste(fmt(ve_peak, 1), "L/min"), if (is.na(br_val)) "–" else paste0(fmt(br_val, 0), "%"), fmt(ve_ratio),
            paste(fmt(vt_peak), "L"), paste0(fmt(vt_pct_fev1, 0), "%"),
            if (is.null(rve)) "–" else paste0(ve_band, " (", sex_lab, ", ", rve$age, ")"),
            if (is.null(rra)) "–" else paste0(ratio_band, " (", sex_lab, ", ", rra$age, ")")),
  check.names = FALSE)
slope_tab <- data.frame(
  Measure = c(paste0("VE/VCO2 slope, start of the test to ", if (!is.null(vt2)) "VT2" else "peak", ""), "R²", "Breaths in the fit",
              "Percentile (FRIEND; higher = less efficient)", "VE/VCO2 slope, start to peak (FRIEND method)"),
  Value = c(fmt(sl_vt2[["slope"]], 1), fmt(sl_vt2[["r2"]], 3), fmt(sl_vt2[["n"]], 0),
            if (is.null(rsl)) "–" else paste0(slope_band, " (", sex_lab, ", ", rsl$age, ")"), fmt(sl_peak[["slope"]], 1)),
  check.names = FALSE)

# Metabolic (RER)
met_tab <- data.frame(
  Measure = c("Peak VO2 used for % Peak VO2", "Peak RER", "RER crosses 1.0 (and stays above it)", "VT2",
              "Separation of RER 1.0 from VT2 (Workbench index: larger = better lactate metabolism)", "Time with RER above 1.0",
              "Time above VT2 (Workbench index: surrogate of anaerobic capacity)"),
  Value = c(paste(fmt(peak$vo2max_absolute), vo2_lab, sprintf("(%s)", peak$averaging)), fmt(peak$rer_max),
            if (is.null(rer_cross)) "Does not cross" else sprintf("%.0f%% Peak VO2 (cart clock %s)", rer_cross$pct, mmss(t_cart(rer_cross$t))),
            if (is.null(vt2)) "Not identified" else sprintf("%.0f%% Peak VO2 (cart clock %s)", vt2$pct, mmss(t_cart(vt2$t))),
            if (is.na(rer_vt2_gap)) "–" else sprintf("%.0f percentage points (RER 1.0 %s VT2)", abs(rer_vt2_gap), if (rer_vt2_gap >= 0) "before" else "after"),
            if (is.na(rer_above_min)) "–" else sprintf("%.1f min (%.0f%% of the exercise time)", rer_above_min, rer_above_pct),
            if (is.na(t_above_vt2)) "–" else sprintf("%.1f min (%.0f%% of the exercise time)", t_above_vt2, pct_above_vt2)),
  check.names = FALSE)

## ---- 8b. Interpretation (only when INTERPRET = TRUE) ----------------------------
# A rule-based reading of the results above: overall fitness, a review of each
# system, the areas that look weakest, a suggested starting prescription in this
# person's own heart rates, and readings matched to what was found. The rules
# are this script's and are stated in the report. It is an educational summary,
# not a clinical diagnosis.
interp <- NULL
if (isTRUE(INTERPRET)) {
  chrono_ok <- isTRUE(pct_apmhr >= 85) && isTRUE(hrr_pct >= 80)
  lvl <- function(x) switch(x, strength = "Strength", typical = "Typical", area = "Area to improve",
                            check = "Check", data = "Data limitation")
  rows <- list()
  add <- function(system, measure, finding, level) rows[[length(rows) + 1]] <<-
    data.frame(System = system, Measure = measure, Finding = finding, Rating = lvl(level), level = level)
  fmt0 <- function(x) fmt(x, 0)

  # Overall fitness and effort
  low_band  <- vo2_band %in% c("<10th", "10th–25th")
  high_band <- vo2_band %in% c("75th–90th", ">90th")
  add("Fitness", "Peak VO2", sprintf("%.1f mL/kg/min, %s percentile for %s aged %s (FRIEND).", rel_peak, vo2_band, sex_lab,
                                     if (is.null(rv)) "–" else rv$age),
      if (low_band) "area" else if (high_band) "strength" else "typical")
  effort_ok <- isTRUE(peak$rer_max >= 1.10) && isTRUE(pct_apmhr >= 85)
  add("Fitness", "Effort", sprintf("Peak RER %.2f and peak HR %s%% of age-predicted maximum %s.", peak$rer_max, fmt0(pct_apmhr),
                                   if (effort_ok) "both meet common effort markers" else "do not both meet common effort markers, so peak VO2 may underestimate capacity"),
      if (effort_ok) "typical" else "check")

  # Thresholds
  if (is.null(vt1)) add("Thresholds", "VT1", "Not identifiable on this test, so the moderate to heavy boundary cannot be placed.", "data") else
    add("Thresholds", "VT1", sprintf("%s%% of peak VO2 (FRIEND %.1f ± %.1f%%).", fmt0(vt1$pct), vt1_ref[1], vt1_ref[2]),
        if (vt1$pct < vt1_ref[1] - vt1_ref[2]) "area" else if (vt1$pct > vt1_ref[1] + vt1_ref[2]) "strength" else "typical")
  if (is.null(vt2)) add("Thresholds", "VT2", "Not identifiable on this test.", "data") else
    add("Thresholds", "VT2", sprintf("%s%% of peak VO2, %s the 85–90%% working estimate.", fmt0(vt2$pct),
                                     if (vt2$pct < 85) "below" else if (vt2$pct > 90) "above" else "within"),
        if (vt2$pct < 85) "area" else if (vt2$pct > 90) "strength" else "typical")

  # Cardiovascular
  rer_effort <- isTRUE(peak$rer_max >= 1.10)
  if (!is.na(pct_apmhr) && !is.na(hrr_pct))
    add("Cardiovascular", "Chronotropic response", sprintf("Peak HR %s%% of age-predicted maximum and %s%% of HR reserve used%s.", fmt0(pct_apmhr), fmt0(hrr_pct),
                                                           if (!chrono_ok && !rer_effort) "; not interpretable because peak RER suggests a submaximal effort" else ""),
        if (chrono_ok) "typical" else if (rer_effort) "check" else "data")
  if (!is.na(o2p_pct))
    add("Cardiovascular", "Peak O2 pulse", sprintf("%.1f mL/beat, %s%% of FRIEND-predicted.", o2p_peak, fmt0(o2p_pct)),
        if (o2p_pct < 90) "area" else if (o2p_pct > 110) "strength" else "typical")
  if (o2p_pattern != "–")
    add("Cardiovascular", "O2 pulse pattern", sprintf("%s over the last two stages.", o2p_pattern),
        if (o2p_pattern == "Rises to the end") "typical" else "area")

  # Ventilatory
  if (!is.na(br_val)) {
    tight <- br_val < 15 || (!is.null(rra) && isTRUE(ve_ratio > rra$cuts[["90"]]))
    add("Ventilatory", "Breathing reserve", sprintf("%s%% (peak VE / MVV %.2f, %s percentile).", fmt0(br_val), ve_ratio, ratio_band),
        if (tight) "check" else "strength")
  }
  if (!is.na(sl_vt2[["slope"]])) {
    cut <- if (!is.null(AGE) && AGE >= 60) 34 else 30
    add("Ventilatory", "VE/VCO2 slope", sprintf("%.1f (%s percentile); below %d is a normal response.", sl_vt2[["slope"]], slope_band, cut),
        if (sl_vt2[["slope"]] >= cut) "check" else "typical")
  }

  # Metabolic
  # Workbench indices: RER 1.0 well before VT2 = better lactate metabolism; time above VT2 = anaerobic capacity
  buffer_area <- FALSE; anaer_area <- FALSE
  if (!is.null(vt2)) {
    if (!is.na(rer_vt2_gap)) {
      add("Metabolic", "RER 1.0 and VT2", sprintf("RER reaches 1.0 at %s%% of peak VO2, %s points %s VT2 (Workbench index: earlier = better lactate metabolism).",
                                                  fmt0(rer_cross$pct), fmt0(abs(rer_vt2_gap)), if (rer_vt2_gap >= 0) "before" else "after"),
          if (rer_vt2_gap >= 10) "strength" else if (rer_vt2_gap >= 0) "typical" else "area")
      buffer_area <- rer_vt2_gap < 0
    } else add("Metabolic", "RER 1.0 and VT2", "RER does not stay above 1.0, so its relation to VT2 cannot be read.", "check")
    add("Metabolic", "Time above VT2", sprintf("%.1f min above VT2 (%.0f%% of the test), the Workbench surrogate of anaerobic capacity.", t_above_vt2, pct_above_vt2),
        if (t_above_vt2 < 2) "area" else if (t_above_vt2 > 4) "strength" else "typical")
    anaer_area <- t_above_vt2 < 2
  }
  if (!is.null(fm_row) && nrow(fm_row))
    add("Metabolic", "Fatmax", sprintf("MFO %.2f g/min at %s%% of peak VO2; Fatmax is near 48%% of VO2max on average in healthy adults (Venables et al., 2005).",
                                       fm_row$fat[1], fmt0(fm_row$pct[1])),
        if (fm_row$pct[1] < 40) "area" else if (fm_row$pct[1] > 60) "strength" else "typical")

  review <- do.call(rbind, rows)
  flags <- review[review$level %in% c("area", "check") & review$System != "Fitness", ]
  by_sys <- sort(table(flags$System), decreasing = TRUE)
  top <- if (length(by_sys)) names(by_sys)[by_sys == max(by_sys)] else character(0)
  weakest <- if (length(top) == 1) top else character(0)        # one system with more flags than any other
  isolated <- if (length(top) > 1) names(by_sys) else character(0)
  sys_name <- c(Thresholds = "threshold", Cardiovascular = "cardiovascular", Ventilatory = "ventilatory", Metabolic = "metabolic")
  and_list <- function(x) if (length(x) <= 1) x else paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])

  # Summary paragraph
  summary_txt <- paste0(
    sprintf("Peak VO2 of %.1f mL/kg/min places this test in the %s percentile for %s aged %s, ", rel_peak, vo2_band, sex_lab, if (is.null(rv)) "–" else rv$age),
    if (low_band) "below the typical range for age and sex. " else if (high_band) "a high aerobic capacity for age and sex. " else "within the broadly normal range for age and sex. ",
    if (!effort_ok) "The effort markers were not both met, so this peak may be below true capacity. " else "",
    if (!length(weakest)) paste0("No single system stands out as weaker than the others",
                                 if (length(isolated)) paste0("; isolated findings appear in the ", and_list(unname(sys_name[isolated])), " results (listed below)") else "",
                                 ". In healthy adults, peak VO2 is usually limited by oxygen delivery ",
                                 "rather than by ventilation (Bassett and Howley, 2000), so overall aerobic training is the main lever. ")
    else paste0("Relative to the other systems, the ", sys_name[[weakest]], " findings are the least favorable",
                if (!low_band) ", which with a normal overall capacity most likely marks the relatively weaker of several normal systems rather than a problem. " else ". "),
    if (any(review$level == "data")) "Some markers could not be identified from this file, so related conclusions are tentative. " else "")

  # Areas to improve (plain language)
  areas <- c(
    if (low_band) "Aerobic capacity (peak VO2) is below the typical range for age and sex; general aerobic training is the first priority.",
    if (!is.null(vt2) && vt2$pct < 85) sprintf("VT2 sits at %s%% of peak VO2. Training near and just below VT2 can raise the intensity that can be sustained relative to peak.", fmt0(vt2$pct)),
    if (!is.null(vt1) && vt1$pct < vt1_ref[1] - vt1_ref[2]) sprintf("VT1 at %s%% of peak VO2 is low relative to FRIEND; a larger volume of easy aerobic work develops the aerobic base.", fmt0(vt1$pct)),
    if (is.null(vt1)) "VT1 could not be identified. A repeat test with a ramp protocol and a quiet, seated baseline would allow the easy training zone to be set precisely.",
    if (buffer_area) sprintf("RER reaches 1.0 only after VT2 (%s points later), which the Workbench indices read as limited lactate metabolism. Threshold work just below VT2 targets lactate clearance.", fmt0(abs(rer_vt2_gap))),
    if (anaer_area) sprintf("Only %.1f min was spent above VT2. The Workbench indices treat this as a surrogate of anaerobic capacity; short, hard efforts above VT2 with full recovery build it.", t_above_vt2),
    if (!is.na(o2p_pct) && o2p_pct < 90) "Peak O2 pulse is below predicted, which points toward stroke volume (central delivery). Interval training raised stroke volume more than moderate training in Helgerud et al. (2007).",
    if (o2p_pattern %in% c("Plateaus", "Turns downward")) {
      if (!is.na(o2p_pct) && o2p_pct < 90) "O2 pulse also leveled off late in the test, which together with the low peak value supports a stroke volume (central) limitation."
      else "O2 pulse leveled off late in the test. Alongside a normal peak value this is often unremarkable, but it is worth comparing on a retest." },
    if (!chrono_ok && !is.na(pct_apmhr) && rer_effort) "The heart rate response was below the chronotropic criteria. Before any other conclusion, check medications (for example beta blockers) and whether the effort was maximal.",
    if (!effort_ok) "The effort markers were not both met. A repeat test with strong encouragement would show whether peak VO2 and the thresholds are higher than measured here.",
    if (!is.na(br_val) && br_val >= 15 && !is.null(rra) && isTRUE(ve_ratio > rra$cuts[["90"]])) "Peak VE / MVV is above the 90th percentile for age and sex. This is common in fit, healthy people (FRIEND) and is not by itself a limitation, but it is worth watching if breathlessness limits hard efforts.",
    if (!is.na(sl_vt2[["slope"]]) && sl_vt2[["slope"]] >= (if (!is.null(AGE) && AGE >= 60) 34 else 30)) "The VE/VCO2 slope is higher than expected, so ventilation is less efficient than usual for the CO2 produced. Check the measurement first (mouthpiece leaks, early hyperventilation); if it is confirmed, medical follow-up is more appropriate than a training change.",
    if (!is.na(br_val) && br_val < 15) "Breathing reserve is small. In fit people this can be normal (FRIEND), but if breathlessness limits training, respiratory evaluation or respiratory muscle training may be considered.",
    if (!is.null(fm_row) && nrow(fm_row) && fm_row$pct[1] < 40) sprintf("Fatmax occurs at a low relative intensity (%s%% of peak VO2); regular longer sessions in the Fatmax zone build fat oxidation capacity.", fmt0(fm_row$pct[1])))
  if (!length(areas)) areas <- "No specific area stands out; a balanced program that maintains aerobic capacity is appropriate."

  # Suggested starting prescription, in this person's heart rates
  hr_vt1 <- if (!is.null(vt1)) vt1$hr else NA; hr_vt2 <- if (!is.null(vt2)) vt2$hr else NA
  # Heart rate targets that can be held. Intervals are 1-min repeats, the
  # low-volume protocol tested in sedentary middle-aged adults (Hood et al.,
  # 2011); heart rate lags in such short efforts, so the effort is set by RPE and
  # heart rate should reach 85-90% of peak by the later repetitions. Threshold
  # work: the lower half of the heavy domain (VT1 to halfway to VT2), with VT2 as
  # a ceiling. Easy work: 10 bpm below VT1, to allow for heart rate drift.
  int_lo <- 0.85 * hr_peak; int_hi <- 0.90 * hr_peak
  thr_lo <- if (is.finite(hr_vt2)) (if (is.finite(hr_vt1)) hr_vt1 else hr_vt2 - 15) else NA
  thr_hi <- if (is.finite(hr_vt2)) (if (is.finite(hr_vt1)) (hr_vt1 + hr_vt2) / 2 else hr_vt2 - 5) else NA
  if (is.finite(thr_hi) && thr_hi - thr_lo < 4) thr_hi <- min(hr_vt2, thr_lo + 4)
  easy_hi <- if (is.finite(hr_vt1)) hr_vt1 - 10 else if (!is.null(fat_zone) && is.finite(fat_zone$hr_hi)) fat_zone$hr_hi else NA
  fit_lvl  <- if (low_band) "low" else if (high_band) "high" else "typical"
  low      <- fit_lvl == "low"; high <- fit_lvl == "high"
  ses_cap  <- if (low) 45 else 50                                # longest interval weight training session
  rnd5     <- function(x) 5 * round(x / 5)
  hr_txt   <- function(lo, hi) if (is.finite(lo) && is.finite(hi)) paste0(fmt0(lo), "–", fmt0(hi), " bpm") else
    if (is.finite(hi)) paste0("< ", fmt0(hi), " bpm") else "by RPE"
  thr_hr   <- if (is.finite(thr_hi)) hr_txt(thr_lo, thr_hi) else NA
  mod_hr   <- if (is.finite(easy_hi)) paste0("< ", fmt0(easy_hi), " bpm") else "by RPE"
  fat_hr   <- NA_character_
  if (!is.null(fat_zone) && is.finite(fat_zone$hr_hi)) {
    fz_hi <- if (is.finite(easy_hi)) min(fat_zone$hr_hi, easy_hi) else fat_zone$hr_hi
    fat_hr <- if (is.finite(fat_zone$hr_lo) && fat_zone$hr_lo < fz_hi - 5) paste(hr_txt(fat_zone$hr_lo, fz_hi), "(Fatmax zone)") else paste("<", fmt0(fz_hi), "bpm (Fatmax zone)")
  }
  # Recovery heart rate (after O'Shea, 1987, who rested until heart rate fell to 110 bpm): the top of
  # the person's Fatmax zone, never above the easy limit
  rec_hr <- if (!is.null(fat_zone) && is.finite(fat_zone$hr_hi)) (if (is.finite(easy_hi)) min(fat_zone$hr_hi, easy_hi) else fat_zone$hr_hi) else
    if (is.finite(easy_hi)) easy_hi - 10 else NA
  rec_txt <- function(lo, hi) if (is.finite(rec_hr)) sprintf("easy walking until heart rate falls to about %s bpm (%s–%s min; if it has not fallen by %s min, ease the next piece)",
                                                             fmt0(rec_hr), lo, hi, hi) else sprintf("%s–%s min easy walking", lo, hi)
  easy_tgt <- if (!is.na(fat_hr)) fat_hr else if (is.finite(easy_hi)) paste0("< ", fmt0(easy_hi - 10), " bpm") else "RPE 2–3"

  # What this test says the person needs. Each need changes the plan:
  #   fitness band   -> training days per week and starting doses
  #   base need      -> lighter (base) interval weight training kept longer
  #   e_pri / l_pri  -> which harder interval weight training day comes more often
  base_need <- low || (!is.null(vt1) && vt1$pct < vt1_ref[1] - vt1_ref[2]) || (!is.null(fm_row) && nrow(fm_row) && fm_row$pct[1] < 40)
  e_pri <- buffer_area && !anaer_area; l_pri <- anaer_area && !buffer_area
  if (is.na(thr_hr)) { e_pri <- FALSE }

  # Training days. Interval weight training (IWT) days never fall on consecutive days.
  week_days <- function(w) {
    if (w <= 4) { if (high) c(Mon = "IWT", Tue = "Easy", Thu = "IWT", Sat = "Easy") else c(Mon = "IWT", Wed = "Easy", Fri = "IWT") }
    else if (w == 12) { if (high) c(Mon = "IWT", Tue = "Easy", Thu = "Easy", Sat = "Retest") else c(Mon = "IWT", Wed = "Easy", Sat = "Retest") }
    else if (high) c(Mon = "IWT", Tue = "Easy", Wed = "Easy", Thu = "IWT", Sat = "Easy")      # O'Shea: 2 IWT sessions a week
    else if (low) c(Mon = "IWT", Wed = "Easy", Fri = "IWT", Sat = "Optional")
    else c(Mon = "IWT", Tue = "Easy", Thu = "IWT", Sat = "Easy")
  }
  # IWT session types by week: B = base (below VT1), E = endurance (VT1 to VT2), L = lactic (above VT2)
  iwt_types <- function(w, n) {
    if (w <= 4 || w == 12) return(rep("B", n))
    s1 <- if (l_pri) "L" else "E"
    s2 <- if (w == 5 || w == 8 || (base_need && w <= 8)) "B" else if (e_pri) (if (w %in% c(7, 10)) "L" else "E") else if (l_pri) "E" else "L"
    if (is.na(thr_hr)) { s1 <- if (s1 == "E") "B" else s1; s2 <- if (s2 == "E") "B" else s2 }
    tp <- c(s1, s2)
    if (n == 2 && w %% 2 == 0) tp <- rev(tp)       # both lift pairs meet both session types
    c(tp, rep("B", max(0, n - 2)))[seq_len(n)]
  }
  e_piece <- function(w) if (w <= 6) 2 else if (low) 2.5 else if (w >= 10 && e_pri) 4 else 3
  b_piece <- function(w) if (w <= 2 || w == 12) 2 else 3
  e_rest  <- if (low) 2.5 else 2                                # expected recovery time (min), for session lengths
  l_dose  <- function(w) if (w <= 7) c(4, 20) else if (w == 8 || low) c(4, 30) else if (w == 9) c(6, 30) else c(6, 45)
  l_rest  <- if (low) 3 else 2.5
  pct5    <- function(w, base) base + 5 * min(3, max(0, (w - 4) %/% 2))
  e_start <- if (low) 15 else 20; e_cap <- c(low = 30, typical = 35, high = 40)[[fit_lvl]]
  easy_len <- function(w) if (w == 12) e_start + 5 else if (w %in% c(4, 8)) max(e_start, easy_len(w - 1) - 5) else min(e_cap, e_start + 5 * ((w - 1) %/% 2))

  # Test stages that match each zone, for setting the treadmill (staged protocols)
  stage_of <- function(t) if (PROTOCOL_TYPE == "step" && is.finite(t)) floor(t / STAGE_LENGTH) + 1 else NA
  top_stage <- stage_of(test_end_s)
  st_v1 <- if (!is.null(vt1)) stage_of(vt1$t) else NA; st_v2 <- if (!is.null(vt2)) stage_of(vt2$t) else NA
  st_e <- if (!is.null(vt1) && !is.null(vt2)) stage_of((vt1$t + vt2$t) / 2) else if (!is.null(vt2)) stage_of(vt2$t - 60) else st_v1
  if (is.finite(st_e) && is.finite(st_v2) && st_e >= st_v2) st_e <- max(st_v2 - 1, if (is.finite(st_v1)) st_v1 else 1)
  st_l <- if (is.finite(st_v2)) (if (is.finite(top_stage) && st_v2 + 1 <= top_stage) st_v2 + 1 else st_v2) else NA
  if (is.finite(st_e) && is.finite(st_l) && st_e >= st_l) st_e <- NA
  st_b <- if (is.finite(st_v1)) max(1, st_v1 - 1) else NA
  stage_txt <- function(st) if (is.finite(st)) sprintf("stage %d speed and grade", st) else NA

  # Lift pairs alternate session by session: one lower and one upper lift, one push and one pull
  pairs <- list(A = list(lifts = c("Barbell Romanian deadlift", "barbell bench press"),
                         circuit = "one-arm dumbbell row, dumbbell split squat, kettlebell farmer carry (30 m)"),
                B = list(lifts = c("Barbell back squat", "barbell bent-over row"),
                         circuit = "dumbbell overhead press (or push-up), kettlebell Romanian deadlift, dead bug"))
  type_name <- c(B = "base", E = "endurance", L = "lactic")
  iwt_session <- function(w, type, pair) {
    pr <- pairs[[pair]]
    if (type == "L") { d <- l_dose(w); n <- d[1]; piece <- d[2] / 60; rest <- l_rest; lift <- 0.75; rb <- c(2, 3)
      cardio <- sprintf("%d s hard (RPE 8, not all-out)", d[2])
      reps <- "6–8"; load <- pct5(w, 55); rpe <- "RPE 6, moved with intent"
    } else if (type == "E") { n <- if (w %in% c(4, 8)) 2 else 4; piece <- e_piece(w); rest <- e_rest; lift <- 1; rb <- c(1, 3)
      cardio <- sprintf("%s at %s (RPE 5–6)", mmss(piece), thr_hr)
      reps <- "12–15"; load <- pct5(w, 50); rpe <- "RPE 5"
    } else { n <- if (w %in% c(4, 8, 12)) 2 else 4; piece <- b_piece(w); rest <- e_rest; lift <- 1; rb <- c(1, 3)
      cardio <- sprintf("%s brisk at %s (RPE 3–4)", mmss(piece), mod_hr)
      reps <- "10–12"; load <- 50; rpe <- if (w <= 2) "RPE 4–5; learn the movement, starting with the empty bar or dumbbells" else "RPE 5"
    }
    rounds <- n / 2
    trans <- 3                                                   # easy walking between the two lift blocks (O'Shea rested 5 min)
    aer <- 8 + n * (piece + rest) + trans + 5
    circ <- if (w <= 4 || w %in% c(8, 12)) 1 else if (w <= 8 || low) 2 else 3
    circ_card <- 2; circ_rec <- 1.5                               # each circuit round ends with a short free-exercise piece (O'Shea's interval circuit)
    whole <- function(k) aer + 3 + n * lift + k * (4 + circ_card + circ_rec)
    while (circ > 1 && whole(circ) > ses_cap + 2) circ <- circ - 1   # at least one circuit round is always kept
    steps <- c(
      "Warm-up: 8 min of easy free exercise, building to brisk, then one light set of each lift",
      sprintf("Block 1, %d round%s: %s × %s (%s, about %d%% of 5-RM) → free exercise %s → %s",
              rounds, if (rounds > 1) "s" else "", pr$lifts[1], reps, rpe, load, cardio, rec_txt(rb[1], rb[2])),
      sprintf("Transition: %d min easy walking while the bar is changed", trans),
      sprintf("Block 2, %d round%s: %s × %s (%s, about %d%% of 5-RM) → free exercise %s → %s",
              rounds, if (rounds > 1) "s" else "", paste0(toupper(substr(pr$lifts[2], 1, 1)), substring(pr$lifts[2], 2)), reps, rpe, load, cardio, rec_txt(rb[1], rb[2])),
      if (circ > 0) sprintf("Accessory circuit %s, %d round%s: %s, 8–12 reps each at RPE 5–6 with 30–45 s between exercises; each round ends with %d min of free exercise at %s (RPE 3–4), then %s",
                            pair, circ, if (circ > 1) "s" else "", pr$circuit, circ_card, mod_hr, rec_txt(1, 2)),
      "Cool-down: 5 min easy walking")
    list(title = sprintf("Interval weight training %s (%s)", pair, type_name[[type]]), steps = steps,
         minutes = rnd5(whole(circ)), aer = rnd5(aer + circ * (circ_card + circ_rec)), type = type)
  }
  mmss <- function(m) if (m >= 1 && m == round(m)) paste(m, "min") else if (m >= 1) sprintf("%g min", m) else sprintf("%d s", round(60 * m))
  phase_of <- function(w) if (w <= 4) "Foundation" else if (w <= 8) "Build" else if (w <= 11) "Develop" else "Consolidate"
  pair_i <- 0
  weeks <- lapply(1:12, function(w) {
    wd <- week_days(w); types <- iwt_types(w, sum(wd == "IWT")); k <- 0
    days <- lapply(names(wd), function(dn) {
      role <- wd[[dn]]
      if (role == "IWT") { k <<- k + 1; pair_i <<- pair_i + 1
        s <- iwt_session(w, types[k], if (pair_i %% 2 == 1) "A" else "B")
        return(c(list(day = dn), s)) }
      if (role %in% c("Easy", "Optional")) { m <- if (role == "Optional") max(15, easy_len(w) - 5) else easy_len(w)
        return(list(day = dn, title = if (role == "Optional") "Optional easy aerobic" else "Easy aerobic",
                    steps = c(sprintf("%d min continuous at %s, RPE 2–3 (able to hold a conversation)", m, easy_tgt),
                              "Walk, cycle or jog; slow down if heart rate drifts above the range"),
                    minutes = m, aer = if (role == "Optional") 0 else m, type = "Easy")) }
      list(day = dn, title = "Retest", steps = c("Repeat the CPET on the same protocol, after 2 easy days", "Upload the new file to update every zone and the next program"),
           minutes = NA, aer = 0, type = "Retest")
    })
    list(week = w, phase = paste0(phase_of(w), if (w %in% c(4, 8)) " (lighter week)" else if (w == 12) " (lighter week, retest)" else ""),
         days = days, minutes = sum(vapply(days, function(d) d$aer, 0)))
  })
  aer_first <- weeks[[1]]$minutes; aer_peak <- max(vapply(weeks, `[[`, 0, "minutes"))
  n_days <- function(w) length(week_days(w))
  day_list <- function(w) paste(names(week_days(w)), collapse = ", ")

  rx <- data.frame(
    Component = c("Training days", "Easy aerobic", "Interval weight training: base day", "Interval weight training: endurance day",
                  "Interval weight training: lactic day", "Lift pairs (one barbell)", "Accessory circuits", "Weekly volume", "Retest"),
    Target = c(sprintf("%d days a week in weeks 1–4 (%s), then %d (%s)", n_days(1), day_list(1), n_days(6), day_list(6)),
               paste0(easy_tgt, "; RPE 2–3 (able to hold a conversation)"),
               paste0("Moderate domain, below VT1: ", mod_hr, ", RPE 3–4", if (is.finite(st_b)) paste0("; on a treadmill, about stage ", st_b, " of this test") else ""),
               if (!is.na(thr_hr)) paste0("Heavy domain: ", thr_hr, " (between VT1 and VT2; stay under VT2 at ", fmt0(hr_vt2), " bpm); RPE 5–6",
                                          if (is.finite(st_e)) paste0("; on a treadmill, about stage ", st_e, " of this test") else "") else "VT2 not identified; base days are used instead",
               paste0("Severe domain: RPE 8, hard but not all-out", if (is.finite(hr_vt2)) paste0(" (above VT2 at ", fmt0(hr_vt2), " bpm; heart rate lags in short efforts, so go by effort)") else "",
                      if (is.finite(st_l)) paste0("; on a treadmill, about stage ", st_l, " of this test") else ""),
               "Pair A: barbell Romanian deadlift (lower body, pull) and bench press (upper body, push). Pair B: barbell back squat (lower body, push) and bent-over row (upper body, pull)",
               paste0("Circuit A: ", pairs$A$circuit, ". Circuit B: ", pairs$B$circuit, ". 8–12 reps, RPE 5–6"),
               sprintf("About %d min of aerobic time in week 1, rising to about %d min", aer_first, aer_peak), "8–12 weeks"),
    Dose = c(if (low) "3 days throughout, plus an optional easy day from week 5; 2 IWT days a week (O'Shea, 1987), never back to back" else if (high) "4 days, then 5 from week 5; 2 IWT days a week (O'Shea, 1987), never back to back" else
               "3 days, then 4 from week 5; 2 IWT days a week (O'Shea, 1987), never back to back",
             sprintf("%d min to start, building to %d min; 1–2 days a week", e_start, e_cap),
             paste0("Every IWT day in weeks 1–4 to learn the lifts; 4 pieces of 2 min building to 3 min", if (is.finite(rec_hr)) paste0(", then easy walking until heart rate falls to about ", fmt0(rec_hr), " bpm (1–3 min)") else ", 1–3 min easy walking after each"),
             paste0("From week 5", if (e_pri) ", most IWT weeks (priority: lactate metabolism)" else "", "; 4 pieces of ", if (low) "2 to 2.5 min" else if (e_pri) "2 to 3 min, then 4 min in weeks 10–11" else "2 to 3 min",
                    if (is.finite(rec_hr)) paste0(", then easy walking until heart rate falls to about ", fmt0(rec_hr), " bpm (1–3 min)") else ", 1–3 min easy walking after each"),
             paste0(if (l_pri) "From week 5, every week (priority: anaerobic capacity)" else if (base_need) "From week 9, most weeks (base days come first)" else "From week 6 in most weeks", if (low) "; 4 × 20 s building to 4 × 30 s" else "; 4 × 20 s building to 6 × 30 s, then 6 × 45 s in weeks 10–11", if (is.finite(rec_hr)) paste0(", then easy walking until heart rate falls to about ", fmt0(rec_hr), " bpm (2–3 min)") else ", 2–3 min easy walking after each"),
             "Two blocks per session (after O'Shea, 1987): all rounds of the first lift, each set followed straight away by a free-exercise piece (run, row, bike or ski), then 3 min easy walking, then all rounds of the second lift. Pairs alternate session by session. Start at about 50% of 5-RM (55% on lactic days) and add 5% of 5-RM every 2 weeks.",
             sprintf("After the two lift blocks; each round ends with 2 min of free exercise below VT1 (after O'Shea's interval circuit). 1 round in weeks 1–4, then up to %d; extra rounds are dropped first if a session would pass %d min, but one round always stays", if (low) 2 else 3, ses_cap),
             "Rises gradually, with lighter weeks 4, 8 and 12",
             "Repeat the test on the same protocol to update zones and the next program"),
    Basis = c("Garber et al. (2011)", "Achten and Jeukendrup (2004); Garber et al. (2011)", "O'Shea (1987); Weatherwax et al. (2024)",
              "O'Shea (1987); Weatherwax et al. (2024); Jamnick et al. (2020)", "O'Shea (1987); Gillen et al. (2014); Hood et al. (2011); Wen et al. (2019)",
              "O'Shea (1987); Weatherwax et al. (2024)", "Weatherwax et al. (2024); Garber et al. (2011)", "Garber et al. (2011); Batacan et al. (2017)", "Mann et al. (2013)"),
    check.names = FALSE)

  program <- data.frame(Week = vapply(weeks, `[[`, 0, "week"), Phase = vapply(weeks, `[[`, "", "phase"),
                        Plan = vapply(weeks, function(z) paste(vapply(z$days, function(d) paste0(d$day, ": ", d$title), ""), collapse = " | "), ""),
                        `Aerobic time (min)` = vapply(weeks, `[[`, 0, "minutes"), check.names = FALSE)
  need_txt <- c(
    sprintf("%s fitness for age and sex, so %d training days a week to start and %d from week 5.", tools::toTitleCase(fit_lvl), n_days(1), n_days(6)),
    if (base_need) "The aerobic base needs work (low fitness, an early VT1 or a low Fatmax), so base IWT days continue through week 8." else NULL,
    if (e_pri) "RER reaches 1.0 only after VT2 (Workbench index: lactate metabolism), so endurance IWT days come most often." else
      if (l_pri) "Time above VT2 was short (Workbench index: anaerobic capacity), so a lactic IWT day comes every week." else
      paste0("No Workbench index is flagged, so each week from week ", if (base_need) 9 else 6, " has one endurance and one lactic IWT day."),
    if (is.na(thr_hr)) "VT2 was not identified, so endurance days are replaced by base days; retest to set the heavy domain." else NULL)
  program_notes <- c(
    paste("Why this plan:", paste(need_txt, collapse = " ")),
    "Interval weight training follows the structure of O'Shea (1987): each lift is its own block, every set goes straight into a piece of free exercise, recovery lasts until heart rate falls to a set value, the second lift's block follows after 3 min of easy walking, and the accessory circuit ends each round with a short treadmill piece. O'Shea wrote for trained athletes (pieces of 1.5–3 min at 90–95% of age-predicted maximum heart rate after lifts at 60–90% of 1-RM), so the Workbench keeps his structure but uses threshold-anchored, general-population doses. Base days stay below VT1, endurance days sit between VT1 and VT2, and lactic days go above VT2. Pieces below VT2 last 2–3 min, and efforts above VT2 last 20–45 s with at least three times as much recovery (Gillen et al., 2014; Wen et al., 2019).",
    "Each IWT session pairs a lower-body lift with an upper-body lift, one push and one pull, and the two pairs alternate. One barbell serves the whole session. If the empty bar is more than the target load, use dumbbells until it is not.",
    "Free exercise is O'Shea's term for the continuous piece after each set. It can be running, rowing, cycling (an air bike included) or skiing; heart rate and RPE set the effort on any of them. The heart rates come from a treadmill test, and on a bike, rower or ski ergometer heart rate at the same effort usually runs somewhat lower, so let RPE lead there. On a treadmill, the stages listed in the prescription give a starting speed and grade.",
    "Move to the next week only when the current week felt manageable; repeat a week after illness, poor sleep or unusual fatigue.",
    if (!chrono_ok && !is.na(pct_apmhr)) "Heart rate rose less than expected on this test, so use the RPE targets if heart rate seems out of line." else NULL,
    "Stop and seek medical advice for chest pain, unusual breathlessness, dizziness or palpitations.")

  # Readings matched to the findings (DOIs checked)
  rd <- function(cite, doi, why, when = TRUE) if (isTRUE(when)) data.frame(cite = cite, doi = doi, why = why)
  readings <- rbind(
    rd("Garber, C. E., et al. (2011). Quantity and quality of exercise for developing and maintaining cardiorespiratory, musculoskeletal, and neuromotor fitness in apparently healthy adults. <i>Medicine & Science in Sports & Exercise, 43</i>(7), 1334-1359.",
       "10.1249/MSS.0b013e318213fefb", "ACSM position stand on frequency, intensity, time and type; the frame for any prescription."),
    rd("O'Shea, P. (1987). Interval weight training: a scientific approach to cross-training for athletic strength fitness. <i>National Strength & Conditioning Association Journal, 9</i>(2), 53-57.",
       "10.1519/0744-0049(1987)009<0053:IWTASA>2.3.CO;2", "The original interval weight training format (a lift followed directly by a cardio piece), used here at general-population doses."),
    rd("Weatherwax, R. M., Nelson, M. C., & Dalleck, L. C. (2024). The impact of personalized versus standardized cardiorespiratory and muscular training on health-related outcomes and rate of responders. <i>Journal of Sports Science and Medicine, 23</i>, 209-218.",
       "10.52082/jssm.2024.209", "Randomized trial in inactive adults: threshold-anchored aerobic training with functional resistance training raised VO2max about twice as much as heart-rate-reserve training, the model for this program."),
    rd("Mann, T., Lamberts, R. P., & Lambert, M. I. (2013). Methods of prescribing relative exercise intensity: physiological and practical considerations. <i>Sports Medicine, 43</i>(7), 613-625.",
       "10.1007/s40279-013-0045-x", "Why threshold-anchored intensities (as in this report) fit individuals better than fixed percentages of HRmax or VO2max."),
    rd("Bassett, D. R., Jr., & Howley, E. T. (2000). Limiting factors for maximum oxygen uptake and determinants of endurance performance. <i>Medicine & Science in Sports & Exercise, 32</i>(1), 70-84.",
       "10.1097/00005768-200001000-00012", "Which system limits VO2max in healthy people, and how threshold and economy shape performance."),
    rd("Seiler, S. (2010). What is best practice for training intensity and duration distribution in endurance athletes? <i>International Journal of Sports Physiology and Performance, 5</i>(3), 276-291.",
       "10.1123/ijspp.5.3.276", "The case for most training below VT1 with a small amount of high intensity."),
    rd("Stöggl, T., & Sperlich, B. (2014). Polarized training has greater impact on key endurance variables than threshold, high intensity, or high volume training. <i>Frontiers in Physiology, 5</i>, 33.",
       "10.3389/fphys.2014.00033", "Training study comparing intensity distributions, including effects on VO2peak and thresholds."),
    rd("Hood, M. S., Little, J. P., Tarnopolsky, M. A., Myslik, F., & Gibala, M. J. (2011). Low-volume interval training improves muscle oxidative capacity in sedentary adults. <i>Medicine & Science in Sports & Exercise, 43</i>(10), 1849-1856.",
       "10.1249/MSS.0b013e3182199834", "Low-volume intervals in sedentary middle-aged adults; the basis for keeping the hard work short."),
    rd("Wen, D., Utesch, T., Wu, J., Robertson, S., Liu, J., Hu, G., & Chen, H. (2019). Effects of different protocols of high intensity interval training for VO2max improvements in adults: a meta-analysis of randomised controlled trials. <i>Journal of Science and Medicine in Sport, 22</i>(8), 941-947.",
       "10.1016/j.jsams.2019.01.013", "Short, low-volume intervals raise VO2max in the general population; longer intervals and more volume raise it more."),
    rd("Batacan, R. B., Jr., Duncan, M. J., Dalbo, V. J., Tucker, P. S., & Fenning, A. S. (2017). Effects of high-intensity interval training on cardiometabolic health: a systematic review and meta-analysis of intervention studies. <i>British Journal of Sports Medicine, 51</i>(6), 494-503.",
       "10.1136/bjsports-2015-095841", "Interval training under and over 12 weeks: effects on VO2max, blood pressure and other health markers in adults."),
    rd("Helgerud, J., et al. (2007). Aerobic high-intensity intervals improve VO2max more than moderate training. <i>Medicine & Science in Sports & Exercise, 39</i>(4), 665-671.",
       "10.1249/mss.0b013e3180304570", "Longer (4 × 4 min) intervals and their gains in VO2max and stroke volume; a next step after this program."),
    rd("Milanović, Z., Sporiš, G., & Weston, M. (2015). Effectiveness of high-intensity interval training (HIT) and continuous endurance training for VO2max improvements. <i>Sports Medicine, 45</i>(10), 1469-1481.",
       "10.1007/s40279-015-0365-0", "Meta-analysis of interval versus continuous training for raising VO2max."),
    rd("Jamnick, N. A., Pettitt, R. W., Granata, C., Pyne, D. B., & Bishop, D. J. (2020). An examination and critique of current methods to determine exercise intensity. <i>Sports Medicine, 50</i>(10), 1729-1756.",
       "10.1007/s40279-020-01322-8", "How the intensity domains behind the zones are defined and where VT2 sits.", !is.null(vt2) && vt2$pct < 85),
    rd("Achten, J., & Jeukendrup, A. E. (2004). Optimizing fat oxidation through exercise and diet. <i>Nutrition, 20</i>(7-8), 716-727.",
       "10.1016/j.nut.2004.04.005", "Training and nutrition factors that raise fat oxidation and the Fatmax intensity."),
    rd("Venables, M. C., Achten, J., & Jeukendrup, A. E. (2005). Determinants of fat oxidation during exercise in healthy men and women: a cross-sectional study. <i>Journal of Applied Physiology, 98</i>(1), 160-167.",
       "10.1152/japplphysiol.00662.2003", "Typical Fatmax and fat oxidation values in 300 adults, for comparison with this test."),
    rd("Iannetta, D., Marinari, G., & Murias, J. M. (2023). Can the heart rate response at the respiratory compensation point be used to retrieve the maximal metabolic steady state? <i>Journal of Sports Sciences, 41</i>(10), 1025-1032.",
       "10.1080/02640414.2023.2259206", "Why heart rate at VT2 is a poor target for long efforts, and why hard work here is set by effort."),
    rd("Brooks, G. A. (2018). The science and translation of lactate shuttle theory. <i>Cell Metabolism, 27</i>(4), 757-785.",
       "10.1016/j.cmet.2018.03.008", "Lactate as a fuel and signal; background for reading RER 1.0 and VT2 together."),
    rd("Gillen, J. B., Percival, M. E., Skelly, L. E., Martin, B. J., Tan, R. B., Tarnopolsky, M. A., & Gibala, M. J. (2014). Three minutes of all-out intermittent exercise per week increases skeletal muscle oxidative capacity and improves cardiometabolic health. <i>PLoS ONE, 9</i>(11), e111489.",
       "10.1371/journal.pone.0111489", "A 10-min session with three 20-s efforts in overweight adults; the basis for the short efforts on lactic days."),
    rd("Gibala, M. J., Little, J. P., MacDonald, M. J., & Hawley, J. A. (2012). Physiological adaptations to low-volume, high-intensity interval training in health and disease. <i>Journal of Physiology, 590</i>(5), 1077-1084.",
       "10.1113/jphysiol.2011.224725", "What short, very hard intervals change in muscle and fitness.", anaer_area),
    rd("Lundby, C., Montero, D., & Joyner, M. (2017). Biology of VO2max: looking under the physiology lamp. <i>Acta Physiologica, 220</i>(2), 218-228.",
       "10.1111/apha.12827", "Central (stroke volume) versus peripheral limits to VO2max and how training changes them.",
       (!is.na(o2p_pct) && o2p_pct < 90) || o2p_pattern %in% c("Plateaus", "Turns downward")),
    rd("Brubaker, P. H., & Kitzman, D. W. (2011). Chronotropic incompetence: causes, consequences, and management. <i>Circulation, 123</i>(9), 1010-1020.",
       "10.1161/CIRCULATIONAHA.110.940577", "Definitions, causes (including medications) and management of a blunted HR response.", !chrono_ok && !is.na(pct_apmhr) && rer_effort),
    rd("Johnson, B. D., Weisman, I. M., Zeballos, R. J., & Beck, K. C. (1999). Emerging concepts in the evaluation of ventilatory limitation during exercise: the exercise tidal flow-volume loop. <i>Chest, 116</i>(2), 488-503.",
       "10.1378/chest.116.2.488", "Beyond breathing reserve: how expiratory flow limitation is judged.", !is.na(br_val) && br_val < 15),
    rd("Illi, S. K., Held, U., Frank, I., & Spengler, C. M. (2012). Effect of respiratory muscle training on exercise performance in healthy individuals: a systematic review and meta-analysis. <i>Sports Medicine, 42</i>(8), 707-724.",
       "10.2165/11631670-000000000-00000", "What respiratory muscle training can and cannot do in healthy people.", !is.na(br_val) && br_val < 15),
    rd("Weston, K. S., Wisløff, U., & Coombes, J. S. (2014). High-intensity interval training in patients with lifestyle-induced cardiometabolic disease: a systematic review and meta-analysis. <i>British Journal of Sports Medicine, 48</i>(16), 1227-1234.",
       "10.1136/bjsports-2013-092576", "Interval training for people starting from low fitness.", low_band))

  interp <- list(review = review[, c("System", "Measure", "Finding", "Rating")], summary = trimws(summary_txt),
                 areas = areas, rx = rx, readings = readings, weakest = weakest,
                 program = program, program_weeks = weeks, program_notes = program_notes)
  write_tab(interp$review, "interpretation_system_review"); write_tab(rx, "suggested_prescription"); write_tab(program, "twelve_week_program")
}


refs <- c(
  "Achten, J., Gleeson, M., & Jeukendrup, A. E. (2002). Determination of the exercise intensity that elicits maximal fat oxidation. <i>Medicine & Science in Sports & Exercise, 34</i>(1), 92-97.",
  "Arena, R., Myers, J., Harber, M., Wisloff, U., Stensvold, D., & Kaminsky, L. A. (2020). Peak oxygen pulse responses during maximal cardiopulmonary exercise testing: reference standards from FRIEND. <i>International Journal of Cardiology, 300</i>, 245-249.",
  "Arena, R., Myers, J., Harber, M., Phillips, S. A., Severin, R., Ozemek, C., Peterman, J. E., & Kaminsky, L. A. (2021). The VE/VCO2 slope during maximal treadmill cardiopulmonary exercise testing: reference standards from FRIEND. <i>Journal of Cardiopulmonary Rehabilitation and Prevention, 41</i>, 194-198.",
  "Beaver, W. L., Wasserman, K., & Whipp, B. J. (1986). A new method for detecting anaerobic threshold by gas exchange. <i>Journal of Applied Physiology, 60</i>(6), 2020-2027.",
  "Bowerman, C., et al. (2023). A race-neutral approach to the interpretation of lung function measurements. <i>American Journal of Respiratory and Critical Care Medicine, 207</i>(6), 768-774.",
  "Brooks, G. A., & Mercier, J. (1994). Balance of carbohydrate and lipid utilization during exercise: the \"crossover\" concept. <i>Journal of Applied Physiology, 76</i>(6), 2253-2261.",
  "Glaab, T., & Taube, C. (2022). Practical guide to cardiopulmonary exercise testing in adults. <i>Respiratory Research, 23</i>(1), 9.",
  "Jamnick, N. A., Pettitt, R. W., Granata, C., Pyne, D. B., & Bishop, D. J. (2020). An examination and critique of current methods to determine exercise intensity. <i>Sports Medicine, 50</i>(10), 1729-1756.",
  "Jeukendrup, A. E., & Wallis, G. A. (2005). Measurement of substrate oxidation during exercise by means of gas exchange measurements. <i>International Journal of Sports Medicine, 26</i>(Suppl 1), S28-S37.",
  "Kaminsky, L. A., Arena, R., & Myers, J. (2015). Reference standards for cardiorespiratory fitness measured with cardiopulmonary exercise testing: data from FRIEND. <i>Mayo Clinic Proceedings, 90</i>(11), 1515-1523.",
  "Kaminsky, L. A., Harber, M. P., Imboden, M. T., Arena, R., & Myers, J. (2018). Peak ventilation reference standards from exercise testing: from the FRIEND registry. <i>Medicine & Science in Sports & Exercise, 50</i>(12), 2603-2608.",
  "Kaminsky, L. A., Arena, R., Myers, J., Peterman, J. E., Bonikowske, A. R., Harber, M. P., Medina Inojosa, J. R., Lavie, C. J., & Squires, R. W. (2022). Updated reference standards for cardiorespiratory fitness measured with cardiopulmonary exercise testing: data from FRIEND. <i>Mayo Clinic Proceedings, 97</i>(2), 285-293.",
  "Keir, D. A., Iannetta, D., Mattioni Maturana, F., Kowalchuk, J. M., & Murias, J. M. (2022). Identification of non-invasive exercise thresholds: methods, strategies, and an online app. <i>Sports Medicine, 52</i>(2), 237-255.",
  "Martin-Rincon, M., et al. (2019). Impact of data averaging strategies on VO2max assessment: mathematical modelling and reliability. <i>Scandinavian Journal of Medicine & Science in Sports, 29</i>(10), 1473-1488.",
  "Mattioni Maturana, F. whippr: tools for manipulating gas exchange data (R package). https://fmmattioni.github.io/whippr/",
  "Robergs, R. A., Dwyer, D., & Astorino, T. (2010). Recommendations for improved data processing from expired gas analysis indirect calorimetry. <i>Sports Medicine, 40</i>(2), 95-111.",
  "Seiler, S. (2010). What is best practice for training intensity and duration distribution in endurance athletes? <i>International Journal of Sports Physiology and Performance, 5</i>(3), 276-291.",
  "Vainshelboim, B., Arena, R., Kaminsky, L. A., & Myers, J. (2020). Reference standards for ventilatory threshold measured with cardiopulmonary exercise testing: the FRIEND registry. <i>Chest, 157</i>(6), 1531-1537.",
  "Zuccarelli, L., Porcelli, S., Rasica, L., Marzorati, M., & Grassi, B. (2018). Comparison between slow components of HR and VO2 kinetics: functional significance. <i>Medicine & Science in Sports & Exercise, 50</i>(8), 1649-1657.")

if (!is.null(interp)) {
  key <- function(x) sub("^(.{30}).*", "\\1", gsub("<[^>]+>", "", x))
  extra <- interp$readings$cite[!key(interp$readings$cite) %in% key(refs)]
  refs <- c(refs, extra); refs <- refs[order(gsub("<[^>]+>", "", refs))]
}

css <- sprintf("
  body { font-family: 'Helvetica Neue', Arial, sans-serif; color: %7$s; margin: 0; background: %8$s; }
  h1, h2, h3, .card .value { font-family: Georgia, 'Times New Roman', serif; }
  .bar { background: %1$s; color: %8$s; padding: 20px 48px 16px; border-bottom: 6px solid %9$s; position: relative; }
  .bar .org { margin: 0 0 4px; color: %9$s; font-size: 13px; letter-spacing: .6px; text-transform: uppercase; }
  .bar h1 { margin: 0; font-size: 27px; font-weight: normal; }
  .bar .who { margin: 6px 0 0; color: %8$s; font-size: 15px; }
  .pdf { position: absolute; right: 48px; top: 24px; background: %2$s; color: %8$s; border: 0; padding: 10px 16px;
         font: bold 14px 'Helvetica Neue', Arial, sans-serif; cursor: pointer; border-radius: 3px; }
  .pdf:hover { background: %4$s; }
  .pdfnote { position: absolute; right: 48px; top: 64px; color: %3$s; font-size: 11px; }
  .guide { position: absolute; right: 48px; top: 26px; background: %9$s; color: %1$s; padding: 9px 15px; border-radius: 3px;
           font: bold 14px 'Helvetica Neue', Arial, sans-serif; text-decoration: none; }
  .guide:hover { background: %8$s; color: %1$s; }
  @media (max-width: 900px) { .guide { position: static; display: inline-block; margin-top: 12px; } }
  .tabs { position: sticky; top: 0; z-index: 10; background: %10$s; border-bottom: 1px solid %3$s;
          box-shadow: 0 2px 6px rgba(0,0,0,.08); display: flex; flex-wrap: wrap; justify-content: center; padding: 0 16px; }
  .tabs button { flex: 0 0 auto; background: none; border: 0; border-bottom: 4px solid transparent; padding: 13px 8px 9px;
                 font: bold 13px 'Helvetica Neue', Arial, sans-serif; color: %5$s; cursor: pointer; white-space: nowrap; }
  .tabs button .n { display: inline-block; width: 20px; height: 20px; line-height: 20px; border-radius: 50%%; margin-right: 5px;
                    background: %6$s; color: %10$s; font-size: 11px; text-align: center; }
  .tabs button:hover { color: %2$s; }
  .tabs button.active { color: %1$s; border-bottom-color: %9$s; }
  .tabs button.active .n { background: %1$s; }
  main { max-width: 1060px; margin: 0 auto; padding: 4px 48px 48px; }
  .tab-panel { display: none; } .tab-panel.active { display: block; }
  h2 { color: %1$s; border-bottom: 2px solid %9$s; padding-bottom: 4px; margin-top: 28px; font-weight: normal; font-size: 25px; }
  h3 { margin: 26px 0 6px; color: %1$s; }
  .lead { color: %5$s; font-size: 14.5px; margin: 6px 0 4px; }
  figure { margin: 16px 0; } figcaption { color: %5$s; font-size: 12.5px; margin-top: 4px; }
  .grid { display: grid; grid-template-columns: 1fr 1fr; gap: 22px; }
  .cards { display: grid; grid-template-columns: repeat(4, 1fr); gap: 12px; margin-top: 14px; }
  .card { background: %10$s; border: 1px solid %3$s; border-top: 4px solid %1$s; padding: 10px 12px; }
  .card.accent { border-top-color: %2$s; }
  .card .label { font-size: 11.5px; color: %5$s; text-transform: uppercase; letter-spacing: .4px; }
  .card .value { font-size: 26px; font-weight: bold; margin: 4px 0 2px; color: %1$s; }
  .card .value small { font-size: 13px; font-weight: normal; color: %5$s; }
  .card .sub { font-size: 12px; color: %5$s; }
  .note { background: %11$s; border-left: 5px solid %2$s; padding: 9px 14px; font-size: 13.5px; margin: 10px 0; }
  code { background: %11$s; padding: 1px 4px; }
  ol.refs { font-size: 12.5px; padding-left: 18px; } ol.refs li { margin-bottom: 4px; }
  .note.summary { font-size: 15px; line-height: 1.5; padding: 14px 18px; }
  ul.areas { font-size: 14.5px; line-height: 1.5; padding-left: 20px; } ul.areas li { margin-bottom: 6px; }
  ol.readings { font-size: 13.5px; padding-left: 20px; } ol.readings li { margin-bottom: 10px; }
  table.program { width: 100%%; border-collapse: collapse; font-size: 13px; margin: 8px 0 12px; border-top: 3px solid %9$s; background: %10$s; }
  table.program th { background: %1$s; color: %8$s; text-align: left; padding: 6px 8px; }
  table.program td { border-bottom: 1px solid %3$s; padding: 6px 8px; vertical-align: top; }
  table.program tr.light td { background: %11$s; }
  table.program td.wk { font-weight: bold; font-size: 16px; color: %1$s; width: 42px; }
  table.program td.tot { white-space: nowrap; width: 70px; }
  table.program ul { margin: 0; padding-left: 16px; } table.program li { margin-bottom: 2px; }
  ol.readings a { color: %2$s; } ol.readings .why { color: %5$s; font-size: 13px; margin-top: 2px; }
  ul.methods { font-size: 13px; padding-left: 18px; } ul.methods li { margin-bottom: 3px; }
  .weekpick { margin: 12px 0 6px; font-size: 15px; } .weekpick select { font: inherit; padding: 6px 10px; border: 1px solid %1$s; background: %10$s; color: %1$s; }
  .week { display: none; } .week.on { display: block; }
  .week h3 .wkmin { font: normal 13px 'Helvetica Neue', Arial, sans-serif; color: %5$s; margin-left: 10px; }
  .day { display: grid; grid-template-columns: 64px 1fr; border-top: 1px solid %3$s; background: %10$s; }
  .day .dname { font: bold 15px Georgia, serif; color: %1$s; padding: 12px 10px; border-left: 5px solid %3$s; }
  .day.iwt .dname { border-left-color: %1$s; } .day.easy .dname { border-left-color: %9$s; } .day.retest .dname { border-left-color: %2$s; }
  .day .dbody { padding: 10px 12px; } .day .dtitle { font-weight: bold; color: %1$s; }
  .day .dmin { font-weight: normal; color: %5$s; font-size: 13px; margin-left: 8px; }
  .day ol { margin: 6px 0 0; padding-left: 20px; font-size: 13.5px; line-height: 1.45; } .day ol li { margin-bottom: 3px; }
  .day.rest { background: %11$s; } .day.rest .dtitle { font-weight: normal; color: %5$s; }
  footer { color: %5$s; font-size: 12px; border-top: 2px solid %9$s; margin-top: 40px; padding-top: 10px; line-height: 1.5; }
  a { color: %2$s; }
  @page { size: letter; margin: 0.45in; }
  @media print {
    body { -webkit-print-color-adjust: exact; print-color-adjust: exact; }
    .pdf, .pdfnote, .tabs, .guide { display: none; }
    .bar { padding: 14px 24px 12px; }
    main { max-width: none; padding: 0 6px; }
    .tab-panel { display: block !important; break-before: page; page-break-before: always; }
    .week { display: block !important; break-inside: avoid; } .weekpick { display: none; }
    .tab-panel:first-of-type { break-before: auto; page-break-before: auto; }
    h2 { break-after: avoid; page-break-after: avoid; }
    figure, table, .card, .note { break-inside: avoid; page-break-inside: avoid; }
  }
", WB[["brown"]], WB[["cardinal"]], WB[["rule"]], WB[["dark_cardinal"]], WB[["muted"]], WB[["gray"]],
   WB[["ink"]], WB[["cream"]], WB[["gold"]], WB[["panel"]], WB[["sand"]])

tab_js <- "
(function () {
  var panels = document.querySelectorAll('.tab-panel'), buttons = document.querySelectorAll('.tabs button');
  function show(id, scroll) {
    panels.forEach(function (p) { p.classList.toggle('active', p.id === id); });
    buttons.forEach(function (b) { b.classList.toggle('active', b.getAttribute('data-tab') === id); });
    try { history.replaceState(null, '', '#' + id); } catch (e) {}
    if (scroll) window.scrollTo(0, 0);
  }
  buttons.forEach(function (b) { b.addEventListener('click', function () { show(b.getAttribute('data-tab'), true); }); });
  var sel = document.getElementById('weeksel');
  if (sel) {
    var showWeek = function () { document.querySelectorAll('.week').forEach(function (d) { d.classList.toggle('on', d.getAttribute('data-week') === sel.value); }); };
    sel.addEventListener('change', showWeek); showWeek();
  }
  var start = (location.hash || '').replace('#', '');
  show(document.getElementById(start) && document.getElementById(start).classList.contains('tab-panel') ? start : panels[0].id, false);
})();"

tabs <- c(glance = "At a glance", fitness = "Fitness", thresholds = "Thresholds", cardio = "Cardiovascular",
          vent = "Ventilatory", rer = "Metabolic (RER)", fat = "Fat oxidation", zones = "Training zones",
          if (!is.null(interp)) c(interp = "Interpretation", plan = "Weekly plan"), data = "Data & methods")
if (!is.null(TABS_SHOWN)) tabs <- tabs[names(tabs) %in% TABS_SHOWN]     # staged versions show only the unlocked tabs
panel <- function(id, title, ...) if (!id %in% names(tabs)) NULL else div(class = "tab-panel", id = id, tags$h2(title), ...)
lead <- function(...) tags$p(class = "lead", HTML(paste0(...)))

report <- tags$html(
  tags$head(tags$meta(charset = "utf-8"), tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
            tags$title(paste(if (is.null(interp)) "CPET report:" else "CPET Interpretation and Prescription Report:", participant)), tags$style(HTML(css))),
  tags$body(
    div(class = "bar",
        div(class = "org", paste0("CPET Workbench", if (!is.null(STAGE_LABEL) && nzchar(STAGE_LABEL)) paste0(" · ", STAGE_LABEL) else "",
                                  if (!is.null(LAB_NAME) && nzchar(LAB_NAME)) paste0(" · ", LAB_NAME) else "")),
        tags$h1(if (is.null(interp)) "Cardiopulmonary Exercise Test and Exercise Prescription" else
          "CPET Interpretation and Prescription Report"),
        div(class = "who", paste0(participant, " · ", TEST_DATE, " · ", PROTOCOL_NAME)),
        if (!is.null(interp) && !is.null(GUIDE_URL) && nzchar(GUIDE_URL))
          tags$a(class = "guide", href = GUIDE_URL, target = "_blank", rel = "noopener", "How this prescription is built"),
        ),
    tags$nav(class = "tabs", lapply(seq_along(tabs), function(i)
      tags$button(`data-tab` = names(tabs)[i], span(class = "n", i), tabs[[i]]))),
    tags$main(
      panel("glance", "Results at a glance",
        div(class = "grid", HTML(wb_gt(participant_tab, "Client")), HTML(wb_gt(test_tab, "Test"))),
        cards,
        if (length(auto_notes)) note(paste(auto_notes, collapse = " ")),
        HTML(wb_gt(norm_tab, "Normative comparison", NA)),
        lead("Each call is a direct read of the value against its benchmark. Values within mean ± 1 SD (VT1), within 85–90% (VT2), ",
             "within ±10% of predicted (O2 pulse) and within the 10th–90th percentile (peak VE/MVV) count as Meets.")),

      panel("fitness", "Cardiorespiratory fitness",
        HTML(wb_gt(rbind(peak_tab, data.frame(Measure = "FRIEND percentile band (2015 reference tables)",
                                               Value = paste0(vo2_band, " (", sex_lab, ", ", if (is.null(rv)) "–" else rv$age, ")"))),
                    paste0("Peak values (", peak$averaging, ")"))),
        img(figs$vo2max),
        img(figs$percentile, "FRIEND reference values (Kaminsky et al., 2022)."),
        HTML(wb_gt(avg_table, "Peak VO2 by averaging window (Martin-Rincon et al., 2019; Robergs et al., 2010)", 2)),
        if (!is.null(sec_crit)) {
          sc <- as.data.frame(sec_crit)[, intersect(c("criterion", "value", "cutoff", "met", "rule", "source"), names(sec_crit))]
          sc$value <- ifelse(sc$criterion == "RERmax", sprintf("%.2f", sc$value), sprintf("%.0f", sc$value))
          sc$cutoff <- ifelse(sc$criterion == "RERmax", sprintf("%.2f", sc$cutoff), sprintf("%.0f", sc$cutoff))
          sc$met <- ifelse(sc$met, "Yes", "No"); names(sc) <- tools::toTitleCase(names(sc))
          HTML(wb_gt(sc, "Secondary criteria"))
        }),

      panel("thresholds", "Ventilatory thresholds",
        lead("VT1 is where VE/VO2 begins a sustained rise while VE/VCO2 stays flat (PETO2 rises, PETCO2 is stable). ",
             "VT2 is where VE/VCO2 also rises (PETCO2 falls) (Beaver et al., 1986; Keir et al., 2022)."),
        HTML(wb_gt(wt, "VT1 and VT2", NA)),
        img(figs$equivalents), img(figs$petgas),
        tags$h3("How the thresholds were found"),
        HTML(wb_gt(ar, "Breakpoints by marker (10-s averages)", NA)),
        if (!is.null(ck)) HTML(wb_gt(ck, "Checks", NA)),
        img(figs$thresholds, "The same markers plotted against VO2.")),

      panel("cardio", "Cardiovascular: heart rate, O2 pulse and chronotropic response",
        lead("Chronotropic response is normal when peak HR is at least 85% of the age-predicted maximum and at least 80% of the HR reserve is used. ",
             "This test: ", if (is.na(pct_apmhr) || is.na(hrr_pct)) "not assessable." else if (chrono_ok) "both criteria met." else "at least one criterion not met."),
        HTML(wb_gt(cv_tab, "Heart rate and O2 pulse", NA)),
        img(figs$hr_o2p),
        lead("O2 pulse reflects stroke volume and the arteriovenous O2 difference together. ",
             "Peak values are the highest 30-s rolling averages.")),

      panel("vent", "Ventilatory: VT–VE, breathing reserve and VE/VCO2 slope",
        HTML(wb_gt(vent_tab, "Mechanical reserve", NA)),
        img(figs$vtve),
        lead("Breathing reserve and VT–VE show the mechanical room left; the VE/VCO2 slope shows ventilatory efficiency, which does not depend on FEV1 or MVV."),
        HTML(wb_gt(slope_tab, "Ventilatory efficiency", NA)),
        img(figs$slope)),

      panel("rer", "Metabolic: RER and relative intensity",
        HTML(wb_gt(met_tab, "RER", NA)),
        img(figs$rer),
        lead("The Workbench indices read RER reaching 1.0 well before VT2 (a dissociation of the two) as evidence of better lactate metabolism, ",
             "and the time spent above VT2 as a surrogate of anaerobic capacity. These are working heuristics developed for the CPET Workbench, not established standards; ",
             "neither measure, nor time above RER 1.0, has a normative range.")),

      panel("fat", "Fat oxidation",
        if (!is.null(fat_tab)) HTML(wb_gt(fat_tab, paste0("Fatmax and crossover (", fat_source, ")"), NA)),
        if (is.null(fat_whippr)) lead("Estimated from the graded test; a staged Fatmax test is preferred (Achten et al., 2002)."),
        img(figs$fatmax), img(figs$crossover), img(figs$substrate),
        HTML(wb_gt(sub_tab, "Whole test")),
        lead("Substrate rates assume a steady state (Jeukendrup and Wallis, 2005).")),

      panel("zones", "Training zones",
        lead("Zone boundaries are the heart rates at which VO2 reached each threshold (30-s rolling averages). ",
             "Heart rate drifts upward during steady exercise (Zuccarelli et al., 2018)."),
        if (show_fat && !is.null(fat_zone_tab)) HTML(wb_gt(fat_zone_tab, "Fat-burning zone (Fatmax band)", NA)),
        if (!is.null(zone_tab2)) tagList(
          tags$h3("Two-zone model"),
          lead("VT1 was not identifiable, so the zones split at VT2, the boundary between the heavy and severe domains (Jamnick et al., 2020; Keir et al., 2022)."),
          zone_html(zone_tab2, "Two zones: below and above VT2"), img(figs$zones2)),
        if (is.null(zone_tab3) && is.null(zone_tab2)) note(paste0("Zones need at least VT2. Enter ", paste(c(if (is.null(VO2_RCP)) "<code>VO2_RCP</code>", if (is.null(VO2_GET)) "<code>VO2_GET</code> (if identifiable)"), collapse = " and "), ".")),
        if (!is.null(zone_tab3)) tagList(
          tags$h3("Three-domain model"),
          zone_html(zone_tab3, "Intensity domains (Jamnick et al., 2020)"), img(figs$zones3))),

      if (!is.null(interp)) panel("interp", "Interpretation",
        div(class = "note summary", HTML(interp$summary)),
        tags$h3("System review"),
        HTML(wb_gt(interp$review, NULL, NA)),
        tags$p(class = "lead", "Ratings follow fixed rules. Strength and Area to improve compare the value with its benchmark; Check marks a value that needs a closer look before drawing a conclusion; Data limitation marks a marker that could not be found in this file. Systems are compared by their number of Area and Check ratings. Under the Workbench indices, RER 1.0 at least 10 points before VT2 is a Strength and after VT2 an Area to improve; time above VT2 under 2 min is an Area to improve and over 4 min a Strength."),
        tags$h3("Areas to improve"),
        tags$ul(class = "areas", lapply(interp$areas, function(a) tags$li(a))),
        tags$h3("Suggested starting prescription"),
        HTML(wb_gt(interp$rx, NULL, NA)),
        if (!is.null(GUIDE_URL) && nzchar(GUIDE_URL)) tags$p(class = "lead", HTML(paste0("Every rule behind this prescription and program is explained in <a href=\"",
          htmlEscape(GUIDE_URL, attribute = TRUE), "\" target=\"_blank\" rel=\"noopener\">How this prescription is built</a>."))),
        tags$p(class = "lead", "A starting point to adapt to the person's goals, health history and response to training, after pre-participation screening (Garber et al., 2011). Heart rate drifts upward during long sessions, so pace easy sessions by the low end of each range."),
        tags$h3("12-week program"),
        tags$p(class = "lead", "Starts below capacity and adds a little each week; weeks 4 and 8 are lighter, and week 12 ends with a retest. The Weekly plan tab gives each day's session in full."),
        tags$table(class = "program",
          tags$thead(tags$tr(tags$th("Week"), tags$th("Phase"), tags$th("Days"), tags$th("Aerobic time"))),
          tags$tbody(lapply(interp$program_weeks, function(z) tags$tr(class = if (grepl("lighter", z$phase)) "light" else NULL,
            tags$td(class = "wk", z$week), tags$td(z$phase),
            tags$td(tags$ul(lapply(z$days, function(d) tags$li(tags$b(d$day), " ", d$title, if (is.finite(d$minutes)) paste0(" (", d$minutes, " min)") else "")))),
            tags$td(class = "tot", paste(z$minutes, "min")))))),
        tags$ul(class = "areas", lapply(interp$program_notes, tags$li)),
        tags$h3("Recommended readings"),
        tags$ol(class = "readings", lapply(seq_len(nrow(interp$readings)), function(i) tags$li(
          HTML(interp$readings$cite[i]), " ",
          tags$a(href = paste0("https://doi.org/", utils::URLencode(interp$readings$doi[i])), target = "_blank", paste0("doi:", interp$readings$doi[i])),
          div(class = "why", interp$readings$why[i])))),
        tags$p(class = "lead", "This interpretation is an educational summary generated by rules from one test. It is not a medical diagnosis.")),

      if (!is.null(interp)) panel("plan", "Weekly plan",
        tags$p(class = "lead", "Choose the week you are in to see each day's session. Free exercise means any continuous mode (run, row, bike or ski); the heart rates and RPE come from this test."),
        div(class = "weekpick", tags$label(`for` = "weeksel", "Week "),
            tags$select(id = "weeksel", lapply(interp$program_weeks, function(z)
              tags$option(value = z$week, paste0("Week ", z$week, " · ", z$phase))))),
        lapply(interp$program_weeks, function(z) {
          all_days <- c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
          by_day <- setNames(z$days, vapply(z$days, `[[`, "", "day"))
          div(class = "week", `data-week` = z$week,
            tags$h3(paste0("Week ", z$week, ": ", z$phase), tags$span(class = "wkmin", paste0(z$minutes, " min of aerobic time"))),
            lapply(all_days, function(dn) {
              d <- by_day[[dn]]
              if (is.null(d)) return(div(class = "day rest", div(class = "dname", dn), div(class = "dbody", div(class = "dtitle", "Rest or an easy walk"))))
              div(class = paste("day", tolower(d$type)), div(class = "dname", dn),
                  div(class = "dbody", div(class = "dtitle", d$title, if (is.finite(d$minutes)) tags$span(class = "dmin", paste0("about ", d$minutes, " min")) else NULL),
                      tags$ol(lapply(d$steps, tags$li))))
            }))
        }),
        tags$p(class = "lead", "Keep at least one easy or rest day between interval weight training days. Stop and seek medical advice for chest pain, unusual breathlessness, dizziness or palpitations.")),

      panel("data", "Data and methods",
        HTML(wb_gt(quality_tab, "Data quality")),
        img(figs$outliers), img(figs$hr),
        img(figs$wasserman, "Nine-panel plot. Target values from Glaab and Taube (2022)."),
        tags$h3("Methods"),
        tags$ul(class = "methods",
          tags$li(paste0("Breath-by-breath data were analyzed with whippr ", packageVersion("whippr"), ", and breaths outside a 3-SD local band were removed as outliers.")),
          if (baseline_detected && baseline_found) tags$li(paste0("Exercise started at ", BASELINE_LENGTH, " s, the first point where the 15-s mean VO2 rose 0.15 L/min above the standing baseline and stayed there.")),
          tags$li(paste0("Peak values are the highest ", sub("^highest ", "", peak$averaging), " averages.")),
          if (CLEAN_HR) tags$li(paste0("Heart rate values of 0 bpm and chest strap dropouts or spikes (more than ", HR_TOL_BPM,
                                       " bpm from the rolling ", round(100 * HR_BAND_PROB), "th percentile) were removed.")),
          tags$li(if (all(thr_source == "entered")) "Thresholds were entered by the analyst." else
            "Thresholds were found by breakpoint regressions on 10-s averages with the criteria in the Thresholds tab."),
          tags$li("Zones are the heart rates at which the 30-s rolling VO2 reached each threshold."),
          tags$li(paste0("MVV was ", sub("^estimated as", "estimated as", mvv_source), "; breathing reserve is 1 − peak VE / MVV.")),
          tags$li(paste0("The VE/VCO2 slope is the least-squares slope of breath-by-breath VE on VCO2 from the start of the test to ",
                         if (!is.null(vt2)) "VT2" else "peak", ".")),
          tags$li("Substrate oxidation uses the equations of Jeukendrup and Wallis (2005)."),
          tags$li("Normative values come from the FRIEND registry reference tables (Kaminsky et al.; Arena et al.; Vainshelboim et al.).")),
        tags$h3("References"),
        tags$ol(class = "refs", lapply(refs, function(r) tags$li(HTML(r))))),

      tags$footer(
        div(paste0("CPET Workbench v", WORKBENCH_VERSION, ", developed by Derek A. Crawford, PhD. Generated ", format(Sys.time(), "%Y-%m-%d %H:%M"), " from ",
                   basename(DATA_FILE), " with whippr ", packageVersion("whippr"), " and R ", getRversion(), ".")),
        div(paste0("Cite as: Crawford, D. A. (2026). CPET Workbench (Version ", WORKBENCH_VERSION, ") [Computer software]. ",
                   "Code under the MIT License; interpretation text and rules under CC BY-NC 4.0. Educational use; not a medical diagnosis.")))
    ),
    tags$script(HTML(tab_js))
  )
)

report_file <- file.path(OUTPUT_DIR, paste0(if (is.null(interp)) "CPET_report_" else "CPET_interpretation_",
                                            gsub("[^A-Za-z0-9]+", "_", participant), ".html"))
save_html(report, report_file)
message("Report written to ", normalizePath(report_file))
if (interactive() && !in_browser) utils::browseURL(report_file)
