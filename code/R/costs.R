## ==========================================================================
## NCD-R-01  Pillar H (spending) and every figure derived from a patient's spending, from raw hospital claims, on a chosen
## amount column.
##
## Why this file exists: the engine summed FKL47 (the claimed, billed amount) inside the database, and the published report
## called it the verified amount. ARC JKN reports use FKL48, the verified amount (PI decision, 7 Nov 2026). With the raw
## claims written by R/00_extract.R the spending objects of the bundle (cost_year, surg_cost_year, cost_setting, cbg_top,
## arth_cost_per_ep, pareto, the three totals and the patient-level totals total_cost, arth_cost and spine_cost) are rebuilt
## here, in the engine's own definitions, for either column, and so are the tables of the extras step that read a
## patient's spending (cost decomposition, spending by diagnostic group, Lorenz curve, concentration index and curve, and the
## spending column of the province, island and age profiles). The report first rebuilds everything on FKL47 and requires it to equal
## the frozen tables, and only then uses FKL48.
##
## Definitions copied from the engine (R/sql_engine/01_engine_musculoskeletal.R):
##   * a claim counts when a diagnosis field holds a musculoskeletal code (M05-M08, M10-M19, M45, M47-M48, M50-M54, M70-M79,
##     M80-M81: FKL15A, FKL16, FKL17A, FKL18 at the start, or SDX at a word start): the engine's `mh` rows of source FKRTL;
##   * the amount of a claim is the column when it is above zero, otherwise missing; a missing amount is not a zero;
##   * the flags joint replacement, spinal surgery and advanced imaging read the INA-CBG string FKL19A (descriptive from 2017);
##   * weights are the claim's PSTV15 (w) for claim tables; patient weights come from the frozen patient table.
## Input: claims (columns pid, year, w, adm_date, fkl10, fkl15a, fkl16, fkl17a, fkl18, fkl19a, sdx, fkl47, fkl48),
##        pt (the frozen patient table: pid, w, grp, seg_lab, island, prov, age, any_*, n_years), field = "fkl48" or "fkl47".
## ==========================================================================
## PostgreSQL round() takes halves away from zero; R round() takes them to even. The SQL rounded these, so use this.
round_half_away <- function(x, d = 0) sign(x) * floor(abs(x) * 10^d + 0.5) / 10^d

MSK_RE <- "M(0[5-8]|1[0-9]|45|4[78]|5[0-4]|7[0-9]|8[01])"
BR <- c(-1, 14, 24, 34, 44, 54, 64, 74, Inf); LB <- c("0-14", "15-24", "25-34", "35-44", "45-54", "55-64", "65-74", "75+")

## The musculoskeletal hospital claims (the engine's mh rows of source FKRTL) with their flags and amount.
msk_claims <- function(claims, field = "fkl48") {
  up <- toupper
  at_start <- function(x) grepl(paste0("^", MSK_RE), up(x), perl = TRUE)
  dx <- at_start(claims$fkl15a) | at_start(claims$fkl16) | at_start(claims$fkl17a) | at_start(claims$fkl18) |
        grepl(paste0("(^|[^A-Z])", MSK_RE), up(claims$sdx), perl = TRUE)
  cb  <- up(claims$fkl19a); cbt <- trimws(cb)
  cost <- claims[[field]]; cost[!is.na(cost) & cost <= 0] <- NA        # CASE WHEN amount > 0 THEN amount END
  m <- data.frame(pid = claims$pid, yr = as.integer(claims$year), w = claims$w, d = as.Date(claims$adm_date),
                  inp = !is.na(claims$fkl10) & claims$fkl10 == 2, cost = cost,
                  cbg = ifelse(is.na(cbt), NA_character_, cbt),
                  arth = grepl("SENDI TUNGKAI.*MAYOR", cb, perl = TRUE),
                  spine = grepl("SPINAL FUSION|PROSEDUR TULANG BELAKANG", cb, perl = TRUE),
                  img = grepl("MAGNETIC RESONANCE|(^| |\\()MRI|CT SCAN|BESAR RADIOGRAFI", cb, perl = TRUE),
                  stringsAsFactors = FALSE)
  m[dx, , drop = FALSE]
}

## The spending objects of the engine bundle, for one amount column.
cost_objects <- function(claims, pt, field = "fkl48") {
  m  <- msk_claims(claims, field)
  mc <- m[!is.na(m$cost), ]                                 # rows with an amount: the base of the spending tables
  by_year <- split(mc, mc$yr)
  cost_year <- do.call(rbind, lapply(names(by_year), function(y) { g <- by_year[[y]]
    data.frame(yr = as.integer(y), n_claims = nrow(g), total_bil_idr = round_half_away(sum(g$cost * g$w) / 1e9, 1),
               mean_cost = round_half_away(mean(g$cost)), median_cost = median(g$cost)) }))
  surg_cost_year <- do.call(rbind, lapply(names(by_year), function(y) { g <- by_year[[y]]
    data.frame(yr = as.integer(y),
               arth_bil = if (any(g$arth)) round_half_away(sum((g$cost * g$w)[g$arth]) / 1e9, 1) else NA_real_,
               spine_bil = if (any(g$spine)) round_half_away(sum((g$cost * g$w)[g$spine]) / 1e9, 1) else NA_real_,
               all_msk_bil = round_half_away(sum(g$cost * g$w) / 1e9, 1), n_arth_claims = sum(g$arth)) }))
  kat <- ifelse(mc$arth, "Artroplasti (penggantian sendi)", ifelse(mc$spine, "Bedah tulang belakang",
         ifelse(mc$img, "Pencitraan lanjut (MRI/CT)", ifelse(mc$inp, "Rawat inap MSK (non-bedah)", "Rawat jalan MSK (non-bedah)"))))
  agg <- function(g) data.frame(n_claims = nrow(g), total_bil_idr = round_half_away(sum(g$cost * g$w) / 1e9, 2),
                                mean_cost = round_half_away(mean(g$cost)))
  cost_setting <- do.call(rbind, lapply(split(mc, kat), agg))
  cost_setting <- data.frame(kategori = rownames(cost_setting), cost_setting, row.names = NULL, stringsAsFactors = FALSE)
  cost_setting <- cost_setting[order(-cost_setting$total_bil_idr), ]; rownames(cost_setting) <- NULL
  ## the engine counts every claim of a case-mix group in n_claims (also those without an amount), and sums and averages the amounts present
  cg <- m[!is.na(m$cbg) & m$cbg != "", ]
  cbg_top <- do.call(rbind, lapply(split(cg, cg$cbg), function(g) {
    a <- g[!is.na(g$cost), ]
    data.frame(n_claims = nrow(g), total_bil_idr = round_half_away(sum(a$cost * a$w) / 1e9, 2),
               mean_cost = if (nrow(a)) round_half_away(mean(a$cost)) else NA_real_) }))
  cbg_top <- data.frame(cbg = rownames(cbg_top), cbg_top, row.names = NULL, stringsAsFactors = FALSE)
  cbg_top <- head(cbg_top[order(-cbg_top$total_bil_idr), ], 15); rownames(cbg_top) <- NULL
  ## a joint replacement episode = one patient and one admission date
  se <- mc[mc$arth & !is.na(mc$d), ]
  ep <- aggregate(cost ~ pid + d, data = se, FUN = sum)
  ep$yr <- as.integer(format(ep$d, "%Y"))
  arth_cost_per_ep <- do.call(rbind, lapply(split(ep, ep$yr), function(g)
    data.frame(yr = g$yr[1], n_episodes = nrow(g), mean_cost_per_ep = round_half_away(mean(g$cost)),
               median_cost_per_ep = median(g$cost))))
  rownames(arth_cost_per_ep) <- NULL
  ## patient level: the sum of the amounts present (missing when the patient has none), as the engine's SQL sum() does
  sum_or_na <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
  tc <- tapply(m$cost, m$pid, sum_or_na)
  ac <- tapply(ifelse(m$arth, m$cost, NA_real_), m$pid, sum_or_na)
  sc <- tapply(ifelse(m$spine, m$cost, NA_real_), m$pid, sum_or_na)
  ix <- match(pt$pid, names(tc))
  pt_cost <- data.frame(pid = pt$pid, total_cost = as.numeric(tc[ix]),
                        arth_cost = as.numeric(ac[match(pt$pid, names(ac))]),
                        spine_cost = as.numeric(sc[match(pt$pid, names(sc))]), stringsAsFactors = FALSE)
  p <- cbind(pt_cost, w = pt$w)
  pc <- p[!is.na(p$total_cost) & p$total_cost > 0, ]
  pc <- pc[order(-pc$total_cost), ]
  pc$cum <- cumsum(pc$total_cost * pc$w) / sum(pc$total_cost * pc$w); pc$cump <- cumsum(pc$w) / sum(pc$w)
  pareto <- data.frame(top_pct = c(1, 5, 10, 20),
    spend_share = sapply(c(.01, .05, .10, .20), function(q) round(100 * pc$cum[which(pc$cump >= q)[1]], 1)))
  list(cost_year = cost_year, surg_cost_year = surg_cost_year, cost_setting = cost_setting, cbg_top = cbg_top,
       arth_cost_per_ep = arth_cost_per_ep, pareto = pareto,
       cost_total_bil = round(sum(pt_cost$total_cost * pt$w, na.rm = TRUE) / 1e9, 1),
       arth_cost_total_bil = round(sum(pt_cost$arth_cost * pt$w, na.rm = TRUE) / 1e9, 1),
       spine_cost_total_bil = round(sum(pt_cost$spine_cost * pt$w, na.rm = TRUE) / 1e9, 1),
       pt_cost = pt_cost)
}

## The tables of the extras step that read a patient's spending, rebuilt on the spending of `co` (a cost_objects() result).
## `A` is the frozen bundle (prev_year_total, util_year), `fz` the frozen extras tables (named list of data frames).
cost_extras <- function(co, pt, A, fz) {   # returns the tables named as the files they replace
  pt$total_cost <- co$pt_cost$total_cost
  num <- function(x) as.numeric(x)
  ## cost decomposition (people x contacts x cost per contact)
  cy <- co$cost_year; py <- A$prev_year_total; uy <- A$util_year
  wv <- tapply(num(uy$wt_visits), num(uy$yr), sum)
  dec <- data.frame(yr = cy$yr, total_bil_idr = cy$total_bil_idr, mean_cost = cy$mean_cost)
  dec$wt_pts <- num(py$wt_pts)[match(dec$yr, num(py$yr))]
  dec$wt_visits <- as.numeric(wv[as.character(dec$yr)])
  dec$visits_per_patient <- round(dec$wt_visits / dec$wt_pts, 2)
  dec$cost_per_visit_juta <- round(dec$total_bil_idr * 1e9 / dec$wt_visits / 1e6, 3)
  dec$cost_per_patient_juta <- round(dec$total_bil_idr * 1e9 / dec$wt_pts / 1e6, 3)
  b <- dec[dec$yr == 2015, ]
  dec$idx_patients <- round(100 * dec$wt_pts / b$wt_pts, 1)
  dec$idx_visits_pp <- round(100 * dec$visits_per_patient / b$visits_per_patient, 1)
  dec$idx_cost_pv <- round(100 * dec$cost_per_visit_juta / b$cost_per_visit_juta, 1)
  dec$idx_total <- round(100 * dec$total_bil_idr / b$total_bil_idr, 1)
  ## spending by diagnostic group
  gl <- levels(pt$grp)[levels(pt$grp) %in% as.character(pt$grp)]
  sub <- do.call(rbind, lapply(gl, function(g) { d <- pt[as.character(pt$grp) == g, ]; ok <- !is.na(d$total_cost)
    data.frame(grp = g, wt_pts = sum(d$w), cost_bil = round(sum(d$total_cost * d$w, na.rm = TRUE) / 1e9, 1),
               mean_cost_juta = round(sum(d$total_cost[ok] * d$w[ok]) / sum(d$w[ok]) / 1e6, 3),
               median_cost_juta = round(median(d$total_cost, na.rm = TRUE) / 1e6, 3), stringsAsFactors = FALSE) }))
  sub$pct_of_spend <- round(100 * sub$cost_bil / sum(sub$cost_bil), 1)
  sub <- sub[order(-sub$cost_bil), ]; rownames(sub) <- NULL
  ## Lorenz curve of spending
  l <- pt[!is.na(pt$total_cost) & pt$total_cost > 0, ]; l <- l[order(l$total_cost), ]
  l$cw <- cumsum(l$w) / sum(l$w); l$cc <- cumsum(l$total_cost * l$w) / sum(l$total_cost * l$w)
  ix <- findInterval(seq(0, 1, by = .02), l$cw); ix[ix == 0] <- 1
  lor <- data.frame(pop_share = round(seq(0, 1, by = .02), 2), cost_share = round(l$cc[ix], 4))
  ## concentration indices over the segment ranking (R/concentration.R)
  cidx <- concentration_tables(pt)
  ## spending per patient in the province, island and age profiles (the other columns stay as they are)
  wmean <- function(x, w) { ok <- !is.na(x); round(sum(x[ok] * w[ok]) / sum(w[ok]) / 1e6, 3) }
  prof <- function(frozen, key, by) {
    out <- frozen
    out$cost_per_pt_juta <- sapply(out[[key]], function(k) { d <- pt[by == k & !is.na(by), ]; wmean(d$total_cost, d$w) })
    out
  }
  age_band <- cut(pt$age, BR, LB)
  list(x_cost_decomposition = dec, x_cost_by_subgroup = sub, x_lorenz_cost = lor, x_concentration_index = cidx$index, x_concentration_curve_arth = cidx$curve,
       x_province_profile = prof(fz$x_province_profile, "prov", pt$prov),
       x_island_profile = prof(fz$x_island_profile, "island", pt$island),
       x_age_profile = prof(fz$x_age_profile, "age_band", as.character(age_band)))
}

## Do two tables hold the same values? Counts must be equal; amounts may differ by `tol` (the rounding of the last printed digit).
same_table <- function(a, b, tol = 0) {
  a <- as.data.frame(a); b <- as.data.frame(b)
  if (nrow(a) != nrow(b) || !identical(names(a), names(b))) return(FALSE)
  for (k in names(a)) {
    if (is.numeric(a[[k]]) || is.numeric(b[[k]])) {
      x <- as.numeric(a[[k]]); y <- as.numeric(b[[k]])
      if (!identical(is.na(x), is.na(y)) || any(abs(x - y) > tol, na.rm = TRUE)) return(FALSE)
    } else if (!identical(as.character(a[[k]]), as.character(b[[k]]))) return(FALSE)
  }
  TRUE
}

## The claimed-amount rebuild must equal the engine's frozen tables before any verified figure is used. Counts must be equal;
## amounts may differ by the rounding of the last printed digit only. Returns the names of the objects that differ.
## `fz` holds the frozen extras tables; the concentration tables there carry the summarise() fault of R/concentration.R, so
## `ci_fz` (the same tables recomputed from the frozen patient table) stands in for them.
cost_check_against_frozen <- function(co47, ex47, A, fz, pt, ci_fz) {
  eqn <- function(a, b, tol) length(a) == length(b) && all(abs(as.numeric(a) - as.numeric(b)) <= tol)
  pc <- co47$pt_cost
  same_pid <- identical(is.na(pc$total_cost), is.na(pt$total_cost)) &&
              all(abs(pc$total_cost - pt$total_cost) <= 0.5, na.rm = TRUE)
  cs <- co47$cost_setting; fs <- A$cost_setting[match(cs$kategori, A$cost_setting$kategori), ]
  bad <- c(
    if (!same_pid) "patient totals (pt$total_cost)",
    if (!same_table(co47$cost_year[c("yr", "n_claims", "total_bil_idr", "mean_cost")], A$cost_year[c("yr", "n_claims", "total_bil_idr", "mean_cost")], 0.11) ||
        !eqn(co47$cost_year$median_cost, A$cost_year$median_cost, 1.01)) "cost_year",
    if (!same_table(co47$surg_cost_year, A$surg_cost_year, 0.11)) "surg_cost_year",
    if (nrow(cs) != nrow(A$cost_setting) || anyNA(fs$n_claims) || !eqn(cs$n_claims, fs$n_claims, 0) ||
        !eqn(cs$total_bil_idr, fs$total_bil_idr, 0.011)) "cost_setting",
    if (!setequal(co47$cbg_top$cbg, A$cbg_top$cbg)) "cbg_top",
    if (!same_table(co47$arth_cost_per_ep, A$arth_cost_per_ep, 1.01)) "arth_cost_per_ep",
    if (!same_table(co47$pareto, A$pareto, 0.11)) "pareto",
    if (!eqn(co47$cost_total_bil, A$cost_total_bil, 0.2) || !eqn(co47$arth_cost_total_bil, A$arth_cost_total_bil, 0.2) ||
        !eqn(co47$spine_cost_total_bil, A$spine_cost_total_bil, 0.2)) "cost totals",
    unlist(lapply(names(ex47), function(n) {
      ref <- if (n %in% names(ci_fz)) ci_fz[[n]] else fz[[n]]
      if (!same_table(ex47[[n]], ref, 0.0011)) n })))
  bad
}
