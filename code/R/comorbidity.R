## ==========================================================================
## NCD-R-01  Pillar G (comorbidity) from raw hospital claims.
##
## Why this file exists: the engine counted the five conditions of the count table in SQL. A claim whose diagnosis fields
## were both empty came out as NULL, the sum of the five terms became NULL for a patient with no hit at all, and the CASE
## that bins the sum filed that patient under "3+". A missing field is not a diagnosis: here it counts as "no hit".
## The engine also divided the shares by all 435,510 patients although conditions were scanned only in the 121,308
## patients that have hospital claims (the other 314,202 are seen in primary care only); the denominator here is the
## patients with a hospital claim.
##
## Input: the hospital claims of the case patients written by R/00_extract.R (columns pid, fkl15a, sdx).
## Definition (same as the engine): a claim hits a condition when its main diagnosis FKL15A starts with the ICD-10 code
## or its secondary-diagnosis text SDX contains the code at a word start. A patient carries a condition when any of
## their hospital claims hits it. The per-condition table lists eight conditions; the count table counts the first five
## listed below (the engine's choice).
## Output: list(comorbid = per-condition table, comorbid_count = count table, n_hosp = patients with a hospital claim).
## ==========================================================================
COMORB <- data.frame(
  rx       = c("E66", "E1[0-4]", "I1[0-5]", "E78", "I2[0-5]", "I6", "N1[789]", "F3[0-3]"),
  komorbid = c("Obesitas (E66)", "Diabetes (E10-14)", "Hipertensi (I10-15)", "Dislipidemia (E78)",
               "Penyakit Jantung Iskemik (I20-25)", "Stroke (I60-69)", "Penyakit Ginjal Kronik (N17-19)",
               "Depresi/Mood (F30-33)"),
  counted  = c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE),
  stringsAsFactors = FALSE)

comorbidity_from_claims <- function(cl) {
  dx  <- toupper(cl$fkl15a); sdx <- toupper(cl$sdx)
  ## claim-by-condition hits; grepl() on a missing value is FALSE, which is the "missing is not a diagnosis" rule
  hit <- vapply(COMORB$rx, function(rx) grepl(paste0("^", rx), dx, perl = TRUE) |
                                         grepl(paste0("(^|[^A-Z])", rx), sdx, perl = TRUE), logical(nrow(cl)))
  pat <- rowsum(hit * 1L, cl$pid) > 0                       # patient-by-condition
  n_hosp <- nrow(pat)
  per <- data.frame(komorbid = COMORB$komorbid, n_pts = as.numeric(colSums(pat)), stringsAsFactors = FALSE)
  per$pct <- round(100 * per$n_pts / n_hosp, 1)
  per <- per[order(-per$n_pts), ]; rownames(per) <- NULL    # order() is stable: ties keep the engine's condition order
  ncc <- rowSums(pat[, COMORB$counted, drop = FALSE])
  bin <- ifelse(ncc >= 3, "3+", as.character(ncc))
  cnt <- data.frame(n_komorbid = c("0", "1", "2", "3+"), stringsAsFactors = FALSE)
  cnt$n_pts <- as.numeric(vapply(cnt$n_komorbid, function(b) sum(bin == b), numeric(1)))
  cnt$pct   <- round(100 * cnt$n_pts / sum(cnt$n_pts), 1)
  ## identity that the engine's table broke: the count table cannot hold more condition records than the per-condition table does
  stopifnot(sum(ncc) == sum(per$n_pts[match(COMORB$komorbid[COMORB$counted], per$komorbid)]))
  list(comorbid = per, comorbid_count = cnt, n_hosp = n_hosp)
}
