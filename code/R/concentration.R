## ==========================================================================
## NCD-R-01  Concentration indices and the concentration curve for joint replacement, from the patient table.
##
## Why this file exists: the extras script (R/sql_engine/02_extras_musculoskeletal.R) computed both with a dplyr summarise() that
## named the group total `w` and then used `w` again in the next expression of the same call:
##     summarise(w = sum(w), y = sum(x * w) / sum(w))
## The second `w` is the group total, not each patient's weight, so y became the raw count of patients with the
## indicator and not the weighted share; the curve's `a` was likewise group total times a raw count. Every index
## and the whole curve of the published edition were therefore wrong. Here the group total is `wt` and y is the weighted share.
##
## Method (unchanged): five membership segments ranked from the nationally subsidised (poorest) to formal-sector workers
## (best off); the index is 2 * sum(p * y * (cumulative rank - 0.5)) / mean(y), with p the projected share of the
## segment among the patients and y the weighted share of its patients with the indicator (for spending, the weighted mean).
## Input: pt (the frozen patient table: seg_lab, w, any_arth, any_img, any_inp, total_cost, n_years).
## Output: list(index = data frame of five indices, curve = data frame of the curve for joint replacement).
## ==========================================================================
SEG_RANK <- c("PBI APBN" = 1, "PBI APBD" = 2, "Bukan Pekerja" = 3, "PBPU (Mandiri)" = 4, "PPU" = 5)

concentration_tables <- function(pt) {
  p2 <- data.frame(seg_lab = pt$seg_lab, w = pt$w, arth = as.numeric(pt$any_arth), img = as.numeric(pt$any_img),
                   inp = as.numeric(pt$any_inp), cost = ifelse(is.na(pt$total_cost), 0, pt$total_cost),
                   multi = as.numeric(as.numeric(pt$n_years) >= 2), stringsAsFactors = FALSE)
  p2 <- p2[p2$seg_lab %in% names(SEG_RANK), ]
  p2$r <- SEG_RANK[as.character(p2$seg_lab)]
  by_seg <- function(nm) {
    do.call(rbind, lapply(sort(unique(p2$r)), function(r) { x <- p2[p2$r == r, ]
      data.frame(r = r, seg_lab = x$seg_lab[1], wt = sum(x$w), y = sum(x[[nm]] * x$w) / sum(x$w), a = sum(x[[nm]] * x$w)) }))
  }
  ci_of <- function(nm) {
    g <- by_seg(nm); g$p <- g$wt / sum(g$wt); g$cw <- cumsum(g$p) - g$p / 2
    mu <- sum(g$p * g$y)
    round(2 * sum(g$p * (g$cw - 0.5) * g$y) / mu, 4)
  }
  index <- data.frame(indicator = c("Any joint replacement", "Any advanced imaging", "Any inpatient admission",
                                    "Spending per patient", "Care in two or more years"),
                      concentration_index = c(ci_of("arth"), ci_of("img"), ci_of("inp"), ci_of("cost"), ci_of("multi")),
                      stringsAsFactors = FALSE)
  g <- by_seg("arth")
  curve <- data.frame(r = g$r, seg_lab = g$seg_lab, w = g$wt, a = g$a,
                      cum_pop = round(cumsum(g$wt) / sum(g$wt), 4), cum_arth = round(cumsum(g$a) / sum(g$a), 4),
                      stringsAsFactors = FALSE)
  list(index = index, curve = curve)
}
