## ==========================================================================
## NCD-R-01  EXTRA AGGREGATES, step 2 after R/sql_engine/01_engine_musculoskeletal.R (kept for the record; the report does
## not run it). Run from analysis/ with PGPASSWORD set in the console; only SELECT statements reach the database.
## Changes of 7 November 2026: relative paths, no password argument (libpq reads PGPASSWORD or ~/.pgpass), and the two small
## tables that had no script in the folder (x_frame_by_edition, x_served_rate_year) are written here (section 12).
## ==========================================================================
## NCD-R-01 - EXTRA AGGREGATES for the depth rebuild
## Adds to the engine bundle: a case-definition specification band, household
## cluster-robust intervals for the headline proportions, age-sex structure,
## access models, concentration curves, a cost decomposition, and province
## profiles. Reads the engine bundle and the database; writes only aggregates.
## ==========================================================================
suppressPackageStartupMessages({
  library(DBI); library(RPostgres); library(bit64); library(dplyr); library(tidyr); library(readr)
})

AN <- local({ d <- normalizePath(getwd())
  while (!(dir.exists(file.path(d, "R")) && dir.exists(file.path(d, "data")))) { p <- dirname(d)
    if (p == d) stop("Run this from inside the analysis folder of NCD-R-01 (it holds R/ and data/).") ; d <- p }
  d })
OUT <- file.path(AN, "outputs")
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
W <- function(d, n) { readr::write_csv(as.data.frame(d), file.path(OUT, paste0(n, ".csv"))); invisible(d) }

A  <- readRDS(file.path(AN, "musculoskeletal_jkn_aggregates.rds"))
pt <- A$pt
cat("patients:", nrow(pt), "\n")

## ---- 1. every engine data.frame to CSV ------------------------------------
for (n in names(A)) {
  x <- A[[n]]
  if (is.data.frame(x) && n != "pt") W(x, paste0("eng_", n))
}

## ---- 2. age and sex structure ---------------------------------------------
BR <- c(-1, 14, 24, 34, 44, 54, 64, 74, Inf)
LB <- c("0-14", "15-24", "25-34", "35-44", "45-54", "55-64", "65-74", "75+")
pt <- pt |> mutate(age_band = cut(age, BR, LB))

age_sex <- pt |> filter(!is.na(age_band), sex_lab %in% c("Laki-laki", "Perempuan")) |>
  count(age_band, sex_lab, wt = w, name = "wt_pts") |>
  group_by(age_band) |> mutate(pct_within_band = round(100 * wt_pts / sum(wt_pts), 1)) |> ungroup() |>
  mutate(pct_all = round(100 * wt_pts / sum(wt_pts), 2))
W(age_sex, "x_age_sex")

age_grp <- pt |> filter(!is.na(age_band)) |>
  count(age_band, grp, wt = w, name = "wt_pts") |>
  group_by(grp) |> mutate(pct_within_grp = round(100 * wt_pts / sum(wt_pts), 1)) |> ungroup()
W(age_grp, "x_age_by_subgroup")

age_sex_ratio <- pt |> filter(!is.na(age_band), sex_lab %in% c("Laki-laki", "Perempuan")) |>
  count(age_band, sex_lab, wt = w, name = "wt") |>
  pivot_wider(names_from = sex_lab, values_from = wt) |>
  mutate(fm_ratio = round(Perempuan / `Laki-laki`, 2))
W(age_sex_ratio, "x_age_sex_ratio")

## ---- 3. care pathway -------------------------------------------------------
W(pt |> count(care_path, wt = w, name = "wt_pts") |>
     mutate(pct = round(100 * wt_pts / sum(wt_pts), 1),
            raw = as.numeric(table(pt$care_path)[care_path])), "x_care_path")
W(pt |> count(grp, care_path, wt = w, name = "wt_pts") |>
     group_by(grp) |> mutate(pct = round(100 * wt_pts / sum(wt_pts), 1)) |> ungroup(), "x_care_path_by_subgroup")

## ---- 4. visits per patient -------------------------------------------------
vd <- pt |> mutate(visits_total = as.numeric(visits_total), vb = cut(visits_total, c(-1, 0, 1, 2, 4, 9, 19, Inf),
                            c("0", "1", "2", "3-4", "5-9", "10-19", "20+"))) |>
  count(vb, wt = w, name = "wt_pts") |> mutate(pct = round(100 * wt_pts / sum(wt_pts), 1))
W(vd, "x_visits_per_patient")
W(pt |> mutate(vt = as.numeric(visits_total)) |> group_by(grp) |> summarise(
    n_pts = n(), mean_visits = round(weighted.mean(vt, w), 2),
    median_visits = median(vt),
    p90_visits = as.numeric(quantile(vt, .9)), .groups = "drop"), "x_visits_by_subgroup")

## ---- 5. served rate by age band against the general population -------------
## General-population weighted total from the engine Table 1 denominators.
gp_wt <- A$table1_n$wt[A$table1_n$kolom == "GeneralPop"]
gp_age <- A$genpop_dist |> filter(char == "Kelompok Usia") |>
  mutate(gp_wt = pct / 100 * gp_wt)
pt_broad <- pt |> mutate(band4 = case_when(age < 18 ~ "<18", age < 40 ~ "18-39",
                                           age < 60 ~ "40-59", TRUE ~ ">=60")) |>
  filter(!is.na(age)) |> count(band4, wt = w, name = "msk_wt")
W(pt_broad |> left_join(gp_age |> select(band4 = level, gp_wt), by = "band4") |>
    mutate(rate_per100k = round(msk_wt / gp_wt * 1e5, 0)), "x_served_rate_by_age")

## ---- 6. cost decomposition -------------------------------------------------
cy <- A$cost_year |> mutate(across(everything(), as.numeric))
py <- A$prev_year_total |> mutate(across(everything(), as.numeric))
uy <- A$util_year |> group_by(yr) |> summarise(wt_visits = sum(as.numeric(wt_visits)), .groups = "drop")
dec <- cy |> select(yr, total_bil_idr, mean_cost) |>
  left_join(py |> select(yr, wt_pts), by = "yr") |>
  left_join(uy, by = "yr") |>
  mutate(visits_per_patient = round(wt_visits / wt_pts, 2),
         cost_per_visit_juta = round(total_bil_idr * 1e9 / wt_visits / 1e6, 3),
         cost_per_patient_juta = round(total_bil_idr * 1e9 / wt_pts / 1e6, 3))
base <- dec |> filter(yr == 2015)
dec <- dec |> mutate(idx_patients = round(100 * wt_pts / base$wt_pts, 1),
                     idx_visits_pp = round(100 * visits_per_patient / base$visits_per_patient, 1),
                     idx_cost_pv   = round(100 * cost_per_visit_juta / base$cost_per_visit_juta, 1),
                     idx_total     = round(100 * total_bil_idr / base$total_bil_idr, 1))
W(dec, "x_cost_decomposition")

W(pt |> group_by(grp) |> summarise(
    wt_pts = sum(w), cost_bil = round(sum(total_cost * w, na.rm = TRUE) / 1e9, 1),
    mean_cost_juta = round(weighted.mean(total_cost, w, na.rm = TRUE) / 1e6, 3),
    median_cost_juta = round(median(total_cost, na.rm = TRUE) / 1e6, 3), .groups = "drop") |>
    mutate(pct_of_spend = round(100 * cost_bil / sum(cost_bil), 1)) |> arrange(desc(cost_bil)),
  "x_cost_by_subgroup")

## ---- 7. Lorenz curve of spending, and concentration indices ---------------
lor <- pt |> filter(!is.na(total_cost), total_cost > 0) |> arrange(total_cost) |>
  mutate(cw = cumsum(w) / sum(w), cc = cumsum(total_cost * w) / sum(total_cost * w))
idx <- findInterval(seq(0, 1, by = .02), lor$cw); idx[idx == 0] <- 1
W(data.frame(pop_share = round(seq(0, 1, by = .02), 2),
             cost_share = round(lor$cc[idx], 4)), "x_lorenz_cost")

## Concentration index over the segment ranking, poorest first.
seg_rank <- c("PBI APBN" = 1, "PBI APBD" = 2, "Bukan Pekerja" = 3, "PBPU (Mandiri)" = 4, "PPU" = 5)
ci_of <- function(d, num) {
  d <- d |> filter(seg_lab %in% names(seg_rank)) |>
    mutate(r = seg_rank[as.character(seg_lab)]) |>
    ## 7 Nov 2026: the group total is named wt. Before, it was called w, and y = sum(x * w) / sum(w) then used the group
    ## total instead of each patient's weight (y became a raw count): every concentration index was wrong.
    group_by(r) |> summarise(wt = sum(w), y = sum(.data[[num]] * w) / sum(w), .groups = "drop") |>
    arrange(r) |> mutate(p = wt / sum(wt), cw = cumsum(p) - p / 2)
  mu <- sum(d$p * d$y)
  round(2 * sum(d$p * (d$cw - 0.5) * d$y) / mu, 4)
}
pt2 <- pt |> mutate(one = 1, arth = as.numeric(any_arth), img = as.numeric(any_img),
                    inp = as.numeric(any_inp), cost = ifelse(is.na(total_cost), 0, total_cost),
                    multi = as.numeric(n_years >= 2))
W(data.frame(
  indicator = c("Any joint replacement", "Any advanced imaging", "Any inpatient admission",
                "Spending per patient", "Care in two or more years"),
  concentration_index = c(ci_of(pt2, "arth"), ci_of(pt2, "img"), ci_of(pt2, "inp"),
                          ci_of(pt2, "cost"), ci_of(pt2, "multi"))), "x_concentration_index")

## Concentration curve for joint replacement over the same ranking.
cc <- pt2 |> filter(seg_lab %in% names(seg_rank)) |>
  mutate(r = seg_rank[as.character(seg_lab)]) |> group_by(r, seg_lab) |>
  ## 7 Nov 2026: same fault as in ci_of() above: a = sum(arth * w) used the group total w. The group total is now wt.
  summarise(wt = sum(w), a = sum(arth * w), .groups = "drop") |> arrange(r) |>
  mutate(cum_pop = cumsum(wt) / sum(wt), cum_arth = cumsum(a) / sum(a)) |> rename(w = wt)
W(cc |> mutate(across(c(cum_pop, cum_arth), \(x) round(x, 4))), "x_concentration_curve_arth")

## ---- 8. who receives a joint replacement, among knee or hip OA -------------
oa <- pt |> filter(grp == levels(pt$grp)[grep("Lutut", levels(pt$grp))][1]) |>
  mutate(sex_lab = factor(sex_lab), seg_lab = relevel(factor(seg_lab), ref = "PBI APBN"),
         island = factor(island), age_c = (age - 60) / 10)
if (nrow(oa) > 500) {
  m <- glm(any_arth ~ age_c + sex_lab + seg_lab + island, data = oa, family = binomial(), weights = NULL)
  s <- summary(m)$coefficients
  W(data.frame(term = rownames(s), or = round(exp(s[, 1]), 3),
               lo = round(exp(s[, 1] - 1.96 * s[, 2]), 3), hi = round(exp(s[, 1] + 1.96 * s[, 2]), 3),
               p = signif(s[, 4], 3)), "x_model_arthroplasty")
  W(oa |> group_by(seg_lab) |> summarise(n = n(), operated = sum(any_arth),
        pct = round(100 * mean(any_arth), 2), .groups = "drop"), "x_arth_by_segment_oa")
  W(oa |> group_by(island) |> summarise(n = n(), operated = sum(any_arth),
        pct = round(100 * mean(any_arth), 2), .groups = "drop") |> arrange(desc(pct)),
    "x_arth_by_island_oa")
}

lbp <- pt |> filter(grp == levels(pt$grp)[grep("Punggung", levels(pt$grp))][1]) |>
  mutate(sex_lab = factor(sex_lab), seg_lab = relevel(factor(seg_lab), ref = "PBI APBN"),
         island = factor(island), age_c = (age - 50) / 10)
if (nrow(lbp) > 500) {
  m2 <- glm(any_img ~ age_c + sex_lab + seg_lab + island, data = lbp, family = binomial())
  s2 <- summary(m2)$coefficients
  W(data.frame(term = rownames(s2), or = round(exp(s2[, 1]), 3),
               lo = round(exp(s2[, 1] - 1.96 * s2[, 2]), 3), hi = round(exp(s2[, 1] + 1.96 * s2[, 2]), 3),
               p = signif(s2[, 4], 3)), "x_model_imaging")
  W(lbp |> group_by(seg_lab) |> summarise(n = n(), imaged = sum(any_img),
        pct = round(100 * mean(any_img), 2), .groups = "drop"), "x_imaging_by_segment_lbp")
}

## ---- 9. province profile ---------------------------------------------------
prov_extra <- pt |> group_by(prov) |> summarise(
    n_pts = n(), wt_pts = sum(w),
    pct_arth = round(100 * weighted.mean(any_arth, w), 3),
    pct_img  = round(100 * weighted.mean(any_img, w), 2),
    pct_inp  = round(100 * weighted.mean(any_inp, w), 2),
    pct_multiyr = round(100 * weighted.mean(n_years >= 2, w), 1),
    cost_per_pt_juta = round(weighted.mean(total_cost, w, na.rm = TRUE) / 1e6, 3), .groups = "drop")
W(A$served_rate_prov |> left_join(prov_extra, by = "prov") |>
    left_join(A$arth_rate_prov |> select(prov, arth_per100k = rate_per100k), by = "prov") |>
    arrange(desc(rate_per100k)), "x_province_profile")
W(pt |> group_by(island) |> summarise(
    wt_pts = sum(w), pct_arth = round(100 * weighted.mean(any_arth, w), 3),
    pct_img = round(100 * weighted.mean(any_img, w), 2),
    pct_inp = round(100 * weighted.mean(any_inp, w), 2),
    pct_multiyr = round(100 * weighted.mean(n_years >= 2, w), 1),
    cost_per_pt_juta = round(weighted.mean(total_cost, w, na.rm = TRUE) / 1e6, 3), .groups = "drop"),
  "x_island_profile")

## ---- 10. multimorbidity by age --------------------------------------------
W(pt |> filter(!is.na(age_band)) |> group_by(age_band) |> summarise(
    wt_pts = sum(w), pct_inp = round(100 * weighted.mean(any_inp, w), 2),
    pct_arth = round(100 * weighted.mean(any_arth, w), 3),
    cost_per_pt_juta = round(weighted.mean(total_cost, w, na.rm = TRUE) / 1e6, 3), .groups = "drop"),
  "x_age_profile")

## ==========================================================================
## 11. Database work: specification band and household clustering
## ==========================================================================
con <- dbConnect(RPostgres::Postgres(), dbname = Sys.getenv("BPJS_DB_NAME"), host = Sys.getenv("BPJS_DB_HOST"), port = as.integer(Sys.getenv("BPJS_DB_PORT")),
                 user = Sys.getenv("BPJS_DB_USER"))   # no password argument: libpq reads PGPASSWORD or ~/.pgpass
q <- function(s) dbGetQuery(con, s)

MSK <- "^(M0[5-8]|M1[0-9]|M45|M4[78]|M5[0-4]|M7[0-9]|M8[01])"
fld <- function(f) sprintf("upper(left(trim(\"%s\"),3)) ~ '%s'", f, MSK)
sdxm <- sprintf("upper(\"SDX\") ~ '(^|[^A-Z])(%s)'", substr(MSK, 2, nchar(MSK)))

spec <- function(where, label) {
  r <- q(sprintf("SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) pts, count(*) claims FROM reguler.fkrtl WHERE %s", where))
  data.frame(specification = label, patients = as.numeric(r$pts), claims = as.numeric(r$claims))
}
band <- bind_rows(
  spec(fld("FKL15A"), "Entry diagnosis only (FKL15A)"),
  spec(fld("FKL16"),  "Admission diagnosis only (FKL16)"),
  spec(fld("FKL17A"), "Primary diagnosis only (FKL17A)"),
  spec(sprintf("%s OR %s", fld("FKL15A"), fld("FKL16")), "Entry or admission diagnosis"),
  spec(sprintf("%s OR %s OR %s OR %s", fld("FKL15A"), fld("FKL16"), fld("FKL17A"), fld("FKL18")),
       "Any of the four diagnosis fields"),
  spec(sprintf("%s OR %s OR %s OR %s OR %s", fld("FKL15A"), fld("FKL16"), fld("FKL17A"), fld("FKL18"), sdxm),
       "Any diagnosis field or a secondary diagnosis (adopted)"))
W(band |> mutate(pct_of_adopted = round(100 * patients / max(patients), 1)), "x_specification_band")

## Field coverage by year, the reason the widest definition is the adopted one.
W(q("SELECT (\"year\")::int yr,
       round(100.0*avg((\"FKL15A\" IS NOT NULL)::int),1) pct_fkl15a,
       round(100.0*avg((\"FKL16\"  IS NOT NULL)::int),1) pct_fkl16,
       round(100.0*avg((\"FKL17A\" IS NOT NULL)::int),1) pct_fkl17a,
       round(100.0*avg((\"FKL18\"  IS NOT NULL)::int),1) pct_fkl18,
       round(100.0*avg((\"SDX\"    IS NOT NULL)::int),1) pct_sdx,
       round(100.0*avg((\"FKL19A\" ~ '^[0-9]')::int),1) pct_cbg_numeric
     FROM reguler.fkrtl GROUP BY 1 ORDER BY 1"), "x_field_coverage_year")

## Household clustering: the design effect the released identifiers permit.
hh <- q("SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
           (\"PSTV02\"::bigint)::text hh FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC")
pt3 <- pt |> mutate(pid = as.character(pid)) |> left_join(hh, by = "pid")
cat("household matched:", round(100 * mean(!is.na(pt3$hh)), 2), "per cent\n")

cluster_ci <- function(d, y) {
  d <- d |> filter(!is.na(hh)) |> mutate(yy = as.numeric(.data[[y]]))
  p  <- weighted.mean(d$yy, d$w)
  g  <- d |> group_by(hh) |> summarise(sw = sum(w), sy = sum(w * yy), .groups = "drop")
  n  <- nrow(g); Wt <- sum(g$sw)
  ## Linearised variance of a ratio estimator over household clusters.
  u  <- (g$sy - p * g$sw) / Wt
  v  <- n / (n - 1) * sum((u - mean(u))^2)
  se <- sqrt(v)
  se_srs <- sqrt(p * (1 - p) / sum(d$w) * sum(d$w^2) / sum(d$w))
  data.frame(indicator = y, estimate_pct = round(100 * p, 3),
             lo_pct = round(100 * (p - 1.96 * se), 3), hi_pct = round(100 * (p + 1.96 * se), 3),
             se_cluster = signif(se, 3), se_weight_only = signif(se_srs, 3),
             deff = round((se / se_srs)^2, 2), n_clusters = n)
}
W(bind_rows(lapply(c("any_arth", "any_img", "any_inp", "any_fktp", "any_spine"),
                   \(v) cluster_ci(pt3, v))), "x_design_effect")

## ---- 12. member frame by sample edition and the served rate against it -------------------------------------
## (no script for these two tables was found in the folder; reconstructed here from their contents. Check against
## data/frozen/engine_2026-09-05/x_frame_by_edition.csv and x_served_rate_year.csv after the first run.)
fr <- q("SELECT member_year, count(DISTINCT (\"PSTV01\"::bigint)::text) participants, round(sum(\"PSTV15\")) projected_members
         FROM reguler.member GROUP BY member_year ORDER BY member_year")
W(fr |> mutate(participants = as.numeric(participants), projected_members = as.numeric(projected_members)), "x_frame_by_edition")
fixed_frame <- max(as.numeric(fr$projected_members))      # the latest edition, 2024
ed_of <- function(y) ifelse(y <= 2016, "2015-2016", ifelse(y <= 2018, "2017-2018", ifelse(y <= 2020, "2019-2020", as.character(y))))
sry <- A$prev_year_total |> mutate(yr = as.numeric(yr), raw_pts = as.numeric(raw_pts), wt_pts = as.numeric(wt_pts),
         member_year = ed_of(yr)) |>
  left_join(fr |> transmute(member_year, projected_members = as.numeric(projected_members)), by = "member_year") |>
  mutate(rate_fixed_frame = round(wt_pts / fixed_frame * 1e5), rate_moving_frame = round(wt_pts / projected_members * 1e5)) |>
  select(yr, raw_pts, wt_pts, member_year, projected_members, rate_fixed_frame, rate_moving_frame)
W(sry, "x_served_rate_year")

dbDisconnect(con)
cat("EXTRAS DONE. files:", length(list.files(OUT, "\\.csv$")), "\n")
