## ==========================================================================
## NCD-R-01  Step 1 of every render: write the tables the report reads into outputs/.
##
## Run by the first chunk of report_musculoskeletal_depth.qmd (or by hand: Rscript R/10_effective_tables.R, from analysis/).
## Reads   data/frozen/engine_2026-09-05/*.csv   the aggregate tables of the engine run of 5 September 2026
##         musculoskeletal_jkn_aggregates.rds     the same run's bundle, with the patient table `pt` (stays at this path:
##                                                paper-build/build_numbers_tables.R reads it there)
##         data/raw/msk_fkrtl_claims.csv.gz       optional: raw hospital claims, written by R/00_extract.R
## Writes  outputs/*.csv                          one file per table, the names the slide deck reads
##         outputs/basis.json                     which route was taken and which checks passed
##         outputs/cost_claimed_vs_verified.csv, outputs/cost_field_coverage.csv   (raw-claims route only)
##
## Without raw claims (route "frozen"): every table is the frozen one except four that are corrected from what the frozen
## files already hold:
##   * comorbidity shares are over the 121,308 patients with a hospital claim (R/comorbidity.R explains why);
##   * the comorbidity count table is bounded: patients with empty diagnosis fields were filed under "3+", so rows 0, 1 and 2
##     are lower bounds and "3+" has an upper bound that follows from the condition counts;
##   * the concentration indices and the concentration curve are recomputed from the patient table (R/concentration.R).
##   Spending stays on FKL47 (claimed) because FKL48 (verified) needs the raw claims.
## With raw claims (route "claims"): the rows must first reproduce the frozen comorbidity counts and, summed on FKL47, the
## frozen spending tables, or this script stops. Then comorbidity is exact, and spending and everything derived from it
## is recomputed on FKL48.
## ==========================================================================
suppressPackageStartupMessages(library(bit64))

## ---- work from analysis/ whatever the working directory is ------------------------------------------------
ROOT <- local({
  d <- normalizePath(getwd())
  while (!dir.exists(file.path(d, "data", "frozen")) || !dir.exists(file.path(d, "R"))) {
    p <- dirname(d)
    if (p == d) stop("Run this from inside the analysis folder of NCD-R-01 (it holds data/ and R/).")
    d <- p
  }
  d
})
setwd(ROOT)
FROZEN <- file.path("data", "frozen", "engine_2026-09-05"); OUT <- "outputs"
RAWCL  <- file.path("data", "raw", "msk_fkrtl_claims.csv.gz"); BUNDLE <- "musculoskeletal_jkn_aggregates.rds"
if (!dir.exists(FROZEN)) stop("Missing ", FROZEN, " (see README.md).")
if (!file.exists(BUNDLE)) stop("Missing ", BUNDLE, " in analysis/ (the engine bundle of 5 September 2026; see README.md).")
dir.create(OUT, showWarnings = FALSE)
source("R/comorbidity.R"); source("R/concentration.R"); source("R/costs.R")

fix64 <- function(x) {
  if (is.data.frame(x)) { x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); x }
  else if (is.list(x)) lapply(x, fix64) else if (inherits(x, "integer64")) as.numeric(x) else x }
wr  <- function(d, name) utils::write.csv(as.data.frame(d), file.path(OUT, paste0(name, ".csv")), row.names = FALSE)
rd  <- function(name) utils::read.csv(file.path(FROZEN, paste0(name, ".csv")), check.names = FALSE, stringsAsFactors = FALSE)
json <- function(l) paste0("{", paste(sprintf("\"%s\": %s", names(l), vapply(l, function(v)
  if (is.character(v)) sprintf("\"%s\"", gsub("\"", "'", v)) else if (is.logical(v)) tolower(as.character(v)) else format(v, scientific = FALSE), "")), collapse = ", "), "}")

## ---- 1. every frozen table to outputs/ ---------------------------------------------------------------------
invisible(file.copy(list.files(FROZEN, pattern = "\\.csv$", full.names = TRUE), OUT, overwrite = TRUE))

A  <- fix64(readRDS(BUNDLE)); pt <- A$pt
N_HOSP <- as.numeric(A$meta$case_pids)                        # patients with at least one hospital (FKRTL) claim
fz <- lapply(setNames(nm = c("x_province_profile", "x_island_profile", "x_age_profile", "x_cost_decomposition",
                             "x_cost_by_subgroup", "x_lorenz_cost")), rd)
stopifnot(N_HOSP == 121308, nrow(pt) == 435510)               # the bundle is the engine run of 5 September 2026

## ---- 2. the claims route, if the raw hospital claims are there --------------------------------------------
claims <- NULL
if (file.exists(RAWCL)) {
  message("raw claims found: ", RAWCL)
  chr <- c("pid", "fkl15a", "fkl16", "fkl17a", "fkl18", "fkl19a", "sdx", "adm_date")
  if (requireNamespace("data.table", quietly = TRUE)) {
    claims <- as.data.frame(data.table::fread(RAWCL, na.strings = "", colClasses = list(character = chr), showProgress = FALSE))
  } else {
    claims <- utils::read.csv(RAWCL, na.strings = "", colClasses = c(pid = "character", year = "integer", w = "numeric",
      adm_date = "character", fkl10 = "integer", fkl15a = "character", fkl16 = "character", fkl17a = "character",
      fkl18 = "character", fkl19a = "character", sdx = "character", fkl47 = "numeric", fkl48 = "numeric"))
  }
}
ROUTE <- if (is.null(claims)) "frozen" else "claims"

## ---- 3. comorbidity -----------------------------------------------------------------------------------------
fz_com <- rd("eng_comorbid"); fz_cnt <- rd("eng_comorbid_count")
if (ROUTE == "claims") {
  g <- comorbidity_from_claims(claims)
  if (g$n_hosp != N_HOSP) stop("The raw claims hold ", g$n_hosp, " patients, the engine ", N_HOSP, ".")
  chk <- merge(fz_com[, c("komorbid", "n_pts")], g$comorbid[, c("komorbid", "n_pts")], by = "komorbid", suffixes = c("_engine", "_raw"))
  if (nrow(chk) != nrow(fz_com) || any(chk$n_pts_engine != chk$n_pts_raw))
    stop("The raw claims do not reproduce the engine's per-condition patient counts; do not render until this is explained.")
  fb <- setNames(fz_cnt$n_pts, fz_cnt$n_komorbid); nb <- setNames(g$comorbid_count$n_pts, g$comorbid_count$n_komorbid)
  if (any(fb[c("0", "1", "2")] > nb[c("0", "1", "2")]) || nb[["3+"]] > fb[["3+"]])
    stop("The raw claims contradict the bounds the frozen count table implies; do not render until this is explained.")
  com <- g$comorbid; cnt <- g$comorbid_count; cnt$bound <- "exact"
} else {
  com <- fz_com; com$pct <- round(100 * com$n_pts / N_HOSP, 1)
  five <- com$n_pts[match(COMORB$komorbid[COMORB$counted], com$komorbid)]
  cnt  <- fz_cnt[, c("n_komorbid", "n_pts")]
  cnt$n_pts[4] <- floor((sum(five) - cnt$n_pts[2] - 2 * cnt$n_pts[3]) / 3)   # a patient with three or more uses at least three records
  cnt$pct <- round(100 * cnt$n_pts / N_HOSP, 1); cnt$bound <- c("at least", "at least", "at least", "at most")
}
wr(com, "eng_comorbid"); wr(cnt, "eng_comorbid_count")

## ---- 4. spending ------------------------------------------------------------------------------------------
ci_fz <- concentration_tables(pt)                               # frozen patient spending (FKL47), corrected estimator
ci_fz <- list(x_concentration_index = ci_fz$index, x_concentration_curve_arth = ci_fz$curve)
COST_FIELD <- "FKL47"; checks <- c("comorbidity table recomputed from the frozen counts")
if (ROUTE == "claims") {
  co47 <- cost_objects(claims, pt, "fkl47"); ex47 <- cost_extras(co47, pt, A, fz)
  bad  <- cost_check_against_frozen(co47, ex47, A, fz, pt, ci_fz)
  if (length(bad)) stop("The claimed amounts (FKL47) of the raw claims do not reproduce the frozen tables: ", toString(bad),
                        ". Do not render until this is explained.")
  co <- cost_objects(claims, pt, "fkl48"); ex <- cost_extras(co, pt, A, fz)
  for (n in c("cost_year", "surg_cost_year", "cost_setting", "cbg_top", "arth_cost_per_ep", "pareto")) wr(co[[n]], paste0("eng_", n))
  for (n in names(ex)) wr(ex[[n]], n)
  wr(data.frame(yr = co47$cost_year$yr, n_claims_claimed = co47$cost_year$n_claims, claimed_bil_idr = co47$cost_year$total_bil_idr,
                n_claims_verified = co$cost_year$n_claims[match(co47$cost_year$yr, co$cost_year$yr)],
                verified_bil_idr = co$cost_year$total_bil_idr[match(co47$cost_year$yr, co$cost_year$yr)]), "cost_claimed_vs_verified")
  m47 <- msk_claims(claims, "fkl47"); m48 <- msk_claims(claims, "fkl48")
  cov <- do.call(rbind, lapply(sort(unique(m47$yr)), function(y) { a <- m47[m47$yr == y, ]; b <- m48[m48$yr == y, ]
    data.frame(yr = y, msk_claims = nrow(a), with_fkl47 = sum(!is.na(a$cost)), with_fkl48 = sum(!is.na(b$cost)),
               fkl48_missing_where_fkl47 = sum(!is.na(a$cost) & is.na(b$cost)),
               fkl48_below_fkl47 = sum(!is.na(a$cost) & !is.na(b$cost) & b$cost < a$cost)) }))
  wr(cov, "cost_field_coverage")
  COST_FIELD <- "FKL48"
  checks <- c(checks, "raw claims reproduce the per-condition patient counts", "raw claims respect the count-table bounds",
              "FKL47 rebuild equals the frozen spending tables and the tables derived from them")
} else {
  ## frozen route: spending is the frozen FKL47 one; only the concentration tables are corrected
  wr(ci_fz$x_concentration_index, "x_concentration_index"); wr(ci_fz$x_concentration_curve_arth, "x_concentration_curve_arth")
}

writeLines(json(list(route = ROUTE, cost_field = COST_FIELD, n_hosp = N_HOSP, n_patients = nrow(pt),
                     claims_rows = if (is.null(claims)) 0 else nrow(claims), checks = paste(checks, collapse = "; "))),
           file.path(OUT, "basis.json"))
message("effective tables written; route = ", ROUTE, ", spending on ", COST_FIELD)
