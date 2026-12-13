# mfte_cost_vs_av_history.R
# Redo of the MFTE cost-to-AV ratio using each project's full AV history.
#
# Why: the "1st Yr Appr Imp AV" in Levy Admin's "Jims Data" tab is often a
# partial-construction value (July 31 percent-complete rule), so first-year
# AV / development cost understates what the building is worth once complete.
#
# Inputs
#   MFTE_XLSX   Levy Admin's "Updated MFTE Project.xlsx"
#   AV history  av_history_cln (in .GlobalEnv or the .rds below): one row per
#               parcel x tax year, with improvement appraised value
#
# Outputs (in OUT_DIR)
#   mfte_cost_vs_av_by_project.csv   2024+ starts with development cost
#   mfte_first_year_jump_all.csv     every Seattle MFTE project since FIRST_START
#   console summary of the ratios
#
# Tax year convention: tax_yr N = values as of Jan 1 of N-1 (NC as of July 31).

suppressPackageStartupMessages({
  library(data.table)
  library(readxl)
})

# ---- settings ---------------------------------------------------------------
MFTE_XLSX   <- "data/kca/mfte/Updated MFTE Project.xlsx"
AV_RDS      <- "data/cache/av_history_cln.rds"
OUT_DIR     <- "ad_hoc/output/mfte"
FIRST_START <- 2010     # earliest MFTE start year for the first-year-jump table
JUMP_FLAG   <- 1.25     # AV(start+1)/AV(start) above this = partial first year

# column names in av_history_cln; NULL = auto-detect
AV_ID_COL   <- NULL     # e.g. "parcel_id"
AV_YR_COL   <- NULL     # e.g. "tax_yr"
AV_IMP_COL  <- NULL     # e.g. "appr_imps_val"

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

# ---- helpers ----------------------------------------------------------------
pick_col <- function(dt, given, candidates, what) {
  if (!is.null(given)) return(given)
  hit <- intersect(candidates, names(dt))
  if (!length(hit)) stop("Can't find the ", what, " column in av_history_cln. ",
                         "Set it at the top of the script. Columns: ",
                         paste(head(names(dt), 40), collapse = ", "))
  hit[1]
}

# "798740-0150" / "7987400150" / "798740 0150" -> "7987400150"
norm_pin <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x))
  ifelse(nchar(x) == 10, x, NA_character_)
}

# every parcel number in a free-text cell, e.g. "199120-0270, 0271 killed ..."
all_pins <- function(x) {
  m <- regmatches(x, gregexpr("\\d{6}\\s*-?\\s*\\d{4}", x))[[1]]
  unique(norm_pin(m))
}

clean_names <- function(dt) {
  setnames(dt, gsub("\\s+", " ", trimws(names(dt))))
  dt
}

q <- function(x, p) unname(quantile(x, p, na.rm = TRUE))

# ---- AV history -------------------------------------------------------------
if (exists("av_history_cln", envir = .GlobalEnv)) {
  av <- as.data.table(get("av_history_cln", envir = .GlobalEnv))
} else {
  av <- as.data.table(readRDS(AV_RDS))
}
id_col  <- pick_col(av, AV_ID_COL,  c("parcel_id", "pin", "PIN", "parcel", "Parcel"), "parcel id")
yr_col  <- pick_col(av, AV_YR_COL,  c("tax_yr", "TaxYr", "tax_year"), "tax year")
imp_col <- pick_col(av, AV_IMP_COL, c("appr_imps_val", "ApprImpsVal", "appr_imp_val"), "improvement value")

av <- av[, .(pin = norm_pin(get(id_col)),
             tax_yr = as.integer(get(yr_col)),
             imp = as.numeric(get(imp_col)))]
av <- av[!is.na(pin) & !is.na(tax_yr)]
av <- av[, .(imp = sum(imp, na.rm = TRUE)), by = .(pin, tax_yr)]
LATEST <- max(av$tax_yr)
cat("AV history:", uniqueN(av$pin), "parcels, tax years",
    min(av$tax_yr), "to", LATEST, "\n")

# sum improvement AV across a project's parcels for one tax year
proj_imp <- function(pins, yr) {
  v <- av[pin %in% pins & tax_yr == yr, imp]
  if (!length(v)) NA_real_ else sum(v)
}

# ---- 1. 2024+ starts with development cost ("Jims Data") --------------------
jd <- clean_names(as.data.table(read_excel(MFTE_XLSX, sheet = "Jims Data",
                                           .name_repair = "unique_quiet")))
jd <- jd[!is.na(`Project Name`) & trimws(Jurisdiction) == "Seattle" &
         trimws(Tenure) == "Rental"]
jd[, `:=`(start   = as.integer(`Start Year`),
          cost    = as.numeric(`Development Cost Amount on DOA Checklist`),
          units   = as.numeric(`Total Units`),
          imp_t0_file = as.numeric(`1st Yr Appr Imp AV`),
          pin     = norm_pin(`Main Parcel Number`))]
jd <- jd[!is.na(cost) & cost > 0 & !is.na(pin)]

# phases on one parcel (e.g. The Ayer and The Ayer Phase 2) share one AV
# history, so combine them into one building: summed cost and units, earliest
# start. Their first-full-year value may still be partial; use latest or peak.
jd <- jd[, .(`Project Name` = paste(unique(`Project Name`), collapse = " + "),
             start = min(start), cost = sum(cost), units = sum(units),
             imp_t0_file = imp_t0_file[which.min(start)],
             combined_phases = .N > 1), by = pin]

proj <- jd[, {
  s <- start
  t0 <- proj_imp(pin, s); t1 <- proj_imp(pin, s + 1); t2 <- proj_imp(pin, s + 2)
  lat <- proj_imp(pin, LATEST)
  yrs <- s:LATEST
  path <- vapply(yrs, function(y) proj_imp(pin, y), numeric(1))
  .(project = `Project Name`, units, cost,
    imp_t0_file, imp_t0 = t0, imp_t1 = t1, imp_t2 = t2,
    imp_latest = lat, imp_peak = suppressWarnings(max(path, na.rm = TRUE)),
    latest_yr = LATEST, combined_phases)
}, by = .(pin, start)]
proj[is.infinite(imp_peak), imp_peak := NA_real_]

proj[, `:=`(r_t0     = imp_t0 / cost,
            r_full   = imp_t1 / cost,      # first full year = start + 1
            r_latest = imp_latest / cost,
            r_peak   = imp_peak / cost,
            jump     = imp_t1 / imp_t0,
            partial_first_year = (imp_t1 / imp_t0) > JUMP_FLAG,
            av_per_unit_full = imp_t1 / units,
            t0_matches_file = abs(imp_t0 - imp_t0_file) <= 1000)]
# a start year past the latest roll has no full year yet
proj[start + 1 > LATEST, `:=`(r_full = NA_real_, jump = NA_real_,
                              partial_first_year = NA)]
setorder(proj, start, r_full)
fwrite(proj, file.path(OUT_DIR, "mfte_cost_vs_av_by_project.csv"))

use <- proj
cat("\n=== Seattle rental MFTE, development cost vs improvement AV ===\n")
cat("Projects:", nrow(use), "(", sum(proj$combined_phases), "with phases combined on one parcel )\n")
cat("First-year AV matches the file for", sum(use$t0_matches_file, na.rm = TRUE),
    "of", sum(!is.na(use$imp_t0)), "\n\n")
summ <- function(x, lab) {
  x <- x[is.finite(x)]
  cat(sprintf("%-22s n=%-3d median %.2f   middle half %.2f-%.2f   at/above cost %2.0f%%\n",
              lab, length(x), median(x), q(x, .25), q(x, .75), 100 * mean(x >= 1)))
}
summ(use$r_t0,     "First tax year")
summ(use$r_full,   "First full year (+1)")
summ(use$r_latest, paste0("Latest (TY", LATEST, ")"))
summ(use$r_peak,   "Peak to date")
cat(sprintf("\nPartial first year (AV +%d%% or more the next year): %d of %d\n",
            round(100 * (JUMP_FLAG - 1)), sum(use$partial_first_year, na.rm = TRUE),
            sum(!is.na(use$partial_first_year))))
cat("\nFirst-full-year ratio by start year:\n")
print(use[!is.na(r_full), .(n = .N, median = round(median(r_full), 2),
                             weighted = round(sum(imp_t1) / sum(cost), 2)), by = start])

# ---- 2. every Seattle MFTE project: how big is the first-year jump? ---------
# No development cost before 2024 in this file, but the AV history alone shows
# how often the first exemption year is a partial value.
sf <- clean_names(as.data.table(read_excel(MFTE_XLSX, sheet = "Seattle Full",
                                           .name_repair = "unique_quiet")))
sf <- sf[!is.na(`Project Name`)]
sf[, start := suppressWarnings(as.integer(Start))]
sf <- sf[!is.na(start) & start >= FIRST_START & start + 1 <= LATEST]

hist <- sf[, {
  pins <- all_pins(`Parcel Number(s)`)
  t0 <- proj_imp(pins, start); t1 <- proj_imp(pins, start + 1)
  t2 <- proj_imp(pins, start + 2)
  .(project = `Project Name`, parcels = paste(pins, collapse = ";"),
    n_parcels = length(pins), imp_t0 = t0, imp_t1 = t1, imp_t2 = t2)
}, by = .(row = seq_len(nrow(sf)), start)]
hist <- hist[n_parcels > 0 & !is.na(imp_t0) & imp_t0 > 0 & !is.na(imp_t1)]
hist[, `:=`(jump = imp_t1 / imp_t0, partial_first_year = imp_t1 / imp_t0 > JUMP_FLAG)]
fwrite(hist, file.path(OUT_DIR, "mfte_first_year_jump_all.csv"))

cat("\n=== All Seattle MFTE projects since", FIRST_START, "(AV history only) ===\n")
cat("Projects with AV in both years:", nrow(hist), "\n")
cat(sprintf("Partial first year: %.0f%% of projects; median next-year jump x%.2f\n",
            100 * mean(hist$partial_first_year), median(hist$jump)))
print(hist[, .(n = .N, share_partial = round(mean(partial_first_year), 2),
               median_jump = round(median(jump), 2)), by = .(period = cut(start,
               c(FIRST_START - 1, 2014, 2019, 2023, 2100),
               labels = c(paste0(FIRST_START, "-14"), "2015-19", "2020-23", "2024+")))])

cat("\nWrote:", file.path(OUT_DIR, "mfte_cost_vs_av_by_project.csv"), "\n",
    "     ", file.path(OUT_DIR, "mfte_first_year_jump_all.csv"), "\n")
