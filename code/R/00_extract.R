## ==========================================================================
## NCD-R-01  Musculoskeletal disorders in JKN claims: DATABASE STEP (raw rows only, no analytic decisions)
##
## Who runs it: an authorised person, once, with read access to the BPJS Kesehatan sample database (BPJS_DB_NAME).
## The report does NOT need it; it renders from data/frozen/engine_2026-09-05/. What this step adds is the raw hospital
## claims of the case patients. As soon as data/raw/msk_fkrtl_claims.csv.gz exists, the report recomputes from it
##   * pillar G (comorbidity): the "three or more conditions" row and the share denominators are corrected
##     (a missing diagnosis field is not a diagnosis; shares are over the patients whose hospital claims were scanned);
##   * pillar H (spending) and everything derived from a patient's spending: every amount switches from FKL47 (claimed)
##     to FKL48 (verified), PI decision of 7 Nov 2026. The same rows are first summed on FKL47 and must reproduce the
##     frozen tables before the FKL48 figures are used.
##
## Run from the analysis/ folder (or from RStudio with NCD-R-01.Rproj open):
##     Sys.setenv(PGPASSWORD = "<ask the data steward>")    # in the console only; never in a file
##     source("R/00_extract.R")
## Connection: the BPJS Kesehatan sample database (BPJS_DB_NAME), host/port/user from BPJS_DB_HOST / BPJS_DB_PORT / BPJS_DB_USER (defaults
## the database host, $BPJS_DB_PORT, $BPJS_DB_USER). The password is read by the PostgreSQL client library from PGPASSWORD or ~/.pgpass;
## this script never reads, prints or stores it. Every statement is a SELECT: nothing is written to the database.
##
## Which rows: the engine's own case pids. A patient is a case when any hospital (FKRTL) claim 2015-2024 carries an ICD-10
## code of the musculoskeletal set (M05-M08, M10-M19, M45, M47-M48, M50-M54, M70-M79, M80-M81) in FKL15A, FKL16, FKL17A,
## FKL18 or SDX (the same fragment as the engine, copied below). ALL hospital claims 2015-2024 of those patients are written,
## so which claim counts (diagnosis fields, procedure strings) stays a decision in R.
##
## Writes (data/raw/, patient-level: stays in this folder, never goes to a Research Hub card):
##   msk_fkrtl_claims.csv.gz   all FKRTL claims 2015-2024 of the case pids, the columns pillars G and H read
##   extract_log.csv           what was written, row counts, md5, the date
## Expected from the engine run of 5 September 2026: 121,308 case pids, and 1,146,792 claims that carry a musculoskeletal
## diagnosis and a claimed amount above zero (the sum of n_claims in the cost tables). The step stops if either differs
## (set ARC_ALLOW_DRIFT=1 to continue after a data refresh and report the new counts to the PI).
## ==========================================================================
suppressPackageStartupMessages({ library(DBI); library(RPostgres) })

## ---- work from analysis/ whatever the working directory is -----------------------------------------------
ROOT <- local({
  d <- normalizePath(getwd())
  while (!dir.exists(file.path(d, "data", "frozen")) || !dir.exists(file.path(d, "R"))) {
    p <- dirname(d)
    if (p == d) stop("Run this from inside the analysis folder of NCD-R-01 (it holds data/, R/).")
    d <- p
  }
  d
})
setwd(ROOT)
RAW <- file.path("data", "raw"); dir.create(RAW, recursive = TRUE, showWarnings = FALSE)

## ---- connection: no password in the call; libpq takes PGPASSWORD or ~/.pgpass -------------------------------
con <- dbConnect(RPostgres::Postgres(),
  dbname = Sys.getenv("BPJS_DB_NAME"), host = Sys.getenv("BPJS_DB_HOST"),
  port = as.integer(Sys.getenv("BPJS_DB_PORT")), user = Sys.getenv("BPJS_DB_USER"))
q <- function(sql) dbGetQuery(con, sql)

## ---- the case definition fragment, copied from the engine (R/sql_engine/01_engine_musculoskeletal.R) --------
MSK_RE <- 'M(0[5-8]|1[0-9]|45|4[78]|5[0-4]|7[0-9]|8[01])'
MSK_DX_BOOL <- sprintf("(upper(\"FKL15A\") ~ '^%1$s' OR upper(\"FKL16\") ~ '^%1$s' OR upper(\"FKL17A\") ~ '^%1$s' OR upper(\"FKL18\") ~ '^%1$s' OR upper(\"SDX\") ~ '(^|[^A-Z])%1$s')", MSK_RE)
CASE_PIDS <- paste0("SELECT DISTINCT (\"PSTV01\"::bigint)::text pid FROM reguler.fkrtl ",
                    "WHERE year BETWEEN 2015 AND 2024 AND ", MSK_DX_BOOL)

LOG <- data.frame(file = character(), rows = numeric(), md5 = character(), written = character())
save_gz <- function(df, name) {
  path <- file.path(RAW, name)
  con_gz <- gzfile(path, "w"); write.csv(df, con_gz, row.names = FALSE, na = ""); close(con_gz)
  LOG[nrow(LOG) + 1, ] <<- list(name, nrow(df), unname(tools::md5sum(path)), format(Sys.time(), "%Y-%m-%d %H:%M"))
  message(sprintf("wrote %s: %s rows", name, format(nrow(df), big.mark = ",")))
}

## ---- two counts to compare with the engine run before anything is written ----------------------------------
message("1/3 counts of the engine run")
n_case_pids <- as.numeric(q(paste0("SELECT count(*) n FROM (", CASE_PIDS, ") z"))$n)
n_dx_claims <- as.numeric(q(paste0("SELECT count(*) n FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND ",
                                   MSK_DX_BOOL, " AND \"FKL47\" > 0"))$n)
message(sprintf("   %s case pids and %s musculoskeletal-diagnosis claims with FKL47 > 0 (engine run of 5 Sep 2026: 121,308 and 1,146,792)",
                format(n_case_pids, big.mark = ","), format(n_dx_claims, big.mark = ",")))
if ((n_case_pids != 121308 || n_dx_claims != 1146792) && Sys.getenv("ARC_ALLOW_DRIFT") != "1")
  stop("Counts differ from the engine run of 5 Sep 2026 (", n_case_pids, " pids, ", n_dx_claims, " claims). ",
       "Report this to the PI; set ARC_ALLOW_DRIFT=1 only after a data refresh has been confirmed.")

## ---- all hospital claims of the case pids, one year at a time (raw columns; the engine's mskrtl) ------------
## FKL47 is the claimed (billed) amount and FKL48 the verified amount; both are written so the report can show that the
## claimed figures reproduce the frozen tables before it uses the verified ones.
message("2/3 hospital claims of the case pids, by year")
one_year <- function(y) q(sprintf("WITH cs AS (%s)
  SELECT (f.\"PSTV01\"::bigint)::text pid, f.year::int AS year, f.\"PSTV15\"::numeric w,
    f.\"FKL03\"::date adm_date, f.\"FKL10\"::int fkl10,
    f.\"FKL15A\" fkl15a, f.\"FKL16\" fkl16, f.\"FKL17A\" fkl17a, f.\"FKL18\" fkl18, f.\"FKL19A\" fkl19a,
    f.\"SDX\" sdx, f.\"FKL47\"::numeric fkl47, f.\"FKL48\"::numeric fkl48
  FROM reguler.fkrtl f JOIN cs ON (f.\"PSTV01\"::bigint)::text = cs.pid
  WHERE f.year = %d
  ORDER BY pid, adm_date", CASE_PIDS, y))
claims <- do.call(rbind, lapply(2015:2024, function(y) { d <- one_year(y); message("   ", y, ": ", format(nrow(d), big.mark = ",")); d }))
n_case <- length(unique(claims$pid)); n_rows <- nrow(claims)
message(sprintf("   %s case pids, %s claims", format(n_case, big.mark = ","), format(n_rows, big.mark = ",")))
if (n_case != n_case_pids)
  stop("The claims hold ", n_case, " patients but the case-pid query returned ", n_case_pids, "; do not use the file.")
save_gz(claims, "msk_fkrtl_claims.csv.gz"); rm(claims)

message("3/3 log")
write.csv(LOG, file.path(RAW, "extract_log.csv"), row.names = FALSE)
dbDisconnect(con)
message("Done. Re-render analysis/report_musculoskeletal_depth.qmd: pillars G and H are now recomputed from data/raw/.")
