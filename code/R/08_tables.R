# Step 8. Tables of the paper, one function per table. Each writes the data it shows to outputs/tables/<name>.csv (and the workbook) through
# ex_tab() of R/04_house.R and returns the pipe table that its chunk in the text prints. The title of each table is its caption in the text.
# The file names tbl_<name> are the names of the companion files of the edition before, so the companion files can be compared one to one.
# Reads the objects of R/03_load.R and R/06_numbers.R.

# a numeric column shows the decimals the data carry (0, 1 or at most 3); a year is never given a thousands separator
.decs <- function(x) { x <- x[is.finite(x)]
  if (!length(x) || all(abs(x - round(x)) < 1e-9)) return(0L)
  for (k in 1:4) if (all(abs(x * 10^k - round(x * 10^k)) < 1e-6)) return(k)
  4L }
xt <- function(d, name, right = NULL) {
  d <- as.data.frame(d, check.names = FALSE)
  num <- names(d)[vapply(d, is.numeric, logical(1))]
  num <- setdiff(num, intersect(num, c("Year", "yr", "year", "Year of death", "Province code", "Households")))
  ex_tab(d, name, digits = setNames(lapply(num, function(cn) .decs(d[[cn]])), num), right = right) }
rn <- function(d, ...) { m <- c(...); names(d)[match(m, names(d))] <- names(m); d }       # rename: new = "old"
sgm <- function(x) factor(x, levels = SEG_ORDER)
GSHORT <- c(back = "Back and spine disorders", oa_kh = "Knee and hip osteoarthritis", oa_other = "Other osteoarthritis", inflam = "Inflammatory arthritis",
            gout = "Gout", osteop = "Osteoporosis", soft = "Soft-tissue and other musculoskeletal")

# ---- Data -------------------------------------------------------------------------------------------------------------------------------------------------
t_flow <- function() { cf <- E$eng_cohort_flow
  d <- data.frame(Step = c("Sample members in the file", "Members with any referral-level claim, 2015 to 2024", "Members with a musculoskeletal diagnosis at referral level",
                           "Members with a musculoskeletal diagnosis in primary care", "Members with a joint replacement claim", "Members with a spinal surgery claim", "Analytic cohort, either route"),
                  People = c(cf$member_cohort, cf$any_fkrtl_claim, cf$msk_dx_pts, cf$fktp_msk_pts, cf$arth_pts, cf$spine_pts, cf$analytic_cohort))
  d$`Share of the member file` <- round(100 * d$People / cf$member_cohort, 2); xt(d, "tbl_flow") }
t_band <- function() xt(rn(E$x_specification_band, `Case definition` = "specification", People = "patients", Claims = "claims", `Share of the adopted definition, per cent` = "pct_of_adopted"), "tbl_band")
t_coverage <- function() xt(rn(E$x_field_coverage_year, Year = "yr", `Entry diagnosis` = "pct_fkl15a", `Admission diagnosis` = "pct_fkl16", `Primary diagnosis` = "pct_fkl17a",
                               `Discharge diagnosis` = "pct_fkl18", `Secondary diagnosis` = "pct_sdx", `Case-mix group is numeric` = "pct_cbg_numeric"), "tbl_coverage")
.anchor_set <- function(a) ifelse(a$gate == "in_gate", "Used to fix the specification", "Set aside before the run")
t_anchor <- function() { a <- E$anchor_results; a$Set <- .anchor_set(a)
  d <- a[, c("anchor_id", "Set", "table_no", "page", "characteristic", "level_label", "published_pct", "reproduced_pct", "pct_gap")]
  xt(rn(d, Id = "anchor_id", `Published table` = "table_no", Page = "page", Characteristic = "characteristic", Level = "level_label", `Published, per cent` = "published_pct",
        `Reproduced, per cent` = "reproduced_pct", `Gap, percentage points` = "pct_gap"), "tbl_anchor") }
t_heldout <- function() { a <- E$anchor_results; a <- a[a$gate == "held_out", c("anchor_id", "characteristic", "level_label", "published_n", "reproduced_n", "published_pct", "reproduced_pct", "pct_gap")]
  xt(rn(a, Id = "anchor_id", Characteristic = "characteristic", Level = "level_label", `Published count` = "published_n", `Reproduced count` = "reproduced_n", `Published, per cent` = "published_pct",
        `Reproduced, per cent` = "reproduced_pct", `Gap, percentage points` = "pct_gap"), "tbl_heldout") }
t_deff <- function() { d <- E$x_design_effect[, c("indicator", "estimate_pct", "lo_pct", "hi_pct", "se_cluster", "se_weight_only", "deff", "n_clusters")]
  names(d) <- c("Indicator", "Estimate, per cent", "Lower bound", "Upper bound", "Clustered standard error", "Weight-only standard error", "Variance ratio", "Households"); xt(d, "tbl_deff") }
t_excluded <- function() { x <- E$eng_excluded_codes
  xt(data.frame(`Code group` = c("Orthopaedic implant status, Z96.6", "Implant complication, T84"), People = c(x$z966_implant_pts, x$t84_implant_complic_pts), check.names = FALSE), "tbl_excluded") }
t_anchorsummary <- function() { a <- E$anchor_results
  d <- do.call(rbind, lapply(c("in_gate", "held_out"), function(g) data.frame(`Anchor set` = if (g == "in_gate") "Used to fix the specification" else "Set aside before the run",
        `Published values` = sum(a$gate == g), `Largest gap, percentage points` = max(abs(a$pct_gap[a$gate == g])), check.names = FALSE)))
  d <- d[order(d$`Anchor set`, decreasing = TRUE), ]; d <- d[c(2, 1), ]; xt(d, "tbl_anchorsummary") }

# ---- Table 1 and representation ---------------------------------------------------------------------------------------------------------------------------
t_table1 <- function() { d <- E$eng_table1; d$level <- short_grp_all(d$level)
  xt(rn(d, Characteristic = "char", Level = "level", `Primary care, per cent` = "FKTP", `Referral care, per cent` = "FKRTL", `Whole cohort, per cent` = "Overall", `General insured population, per cent` = "GeneralPop"), "tbl_table1") }
short_grp_all <- function(x) ifelse(x %in% unname(GRP_FULL), short_grp(x), x)
t_table1n <- function() xt(rn(E$eng_table1_n, Column = "kolom", `Projected people` = "wt", `Sample records` = "raw"), "tbl_table1n")
t_repr <- function() { d <- E$eng_repr_index; xt(rn(d, Characteristic = "char", Level = "level", `Served cohort, per cent` = "Overall", `Insured population, per cent` = "GeneralPop", `Representation index` = "repr"), "tbl_repr") }

# ---- RQ1 ---------------------------------------------------------------------------------------------------------------------------------------------------
t_prev <- function() { d <- E$x_served_rate_year[, c("yr", "raw_pts", "wt_pts", "projected_members", "rate_fixed_frame", "rate_moving_frame")]
  names(d) <- c("Year", "Sample records", "Projected people served", "Projected members in the frame", "Per 100,000, fixed 2024 base", "Per 100,000, base of the year"); xt(d, "tbl_prev") }
t_inc <- function() xt(rn(E$eng_incidence, Year = "yr", `Projected first contacts` = "wt_new", `Sample records` = "raw_new"), "tbl_inc")
t_stable <- function() xt(rn(E$eng_stable_prev, Year = "yr", `Sample records` = "raw_pts", `Projected people served` = "wt_pts"), "tbl_stable")
t_strata <- function() { d <- E$eng_strata_patient; d$grp <- short_grp(d$grp); xt(rn(d, `Diagnostic group` = "grp", `Projected people` = "weighted", `Sample records` = "raw", `Share, per cent` = "pct_w"), "tbl_strata") }
t_grpyear <- function() { gy <- E$eng_grp_year; gy$g <- short_grp(gy$grp)
  w <- tidyr::pivot_wider(aggregate(wt_pts ~ yr + g, gy, sum), names_from = g, values_from = wt_pts, values_fill = 0)
  w <- w[order(w$yr), ]; sh <- as.data.frame(w[, -1] / rowSums(w[, -1]) * 100); sh <- round(sh, 1); sh <- sh[, unname(GSHORT[c("back", "oa_kh", "oa_other", "inflam", "gout", "osteop", "soft")])]
  xt(cbind(Year = w$yr, sh), "tbl_grpyear") }

# ---- RQ2 ---------------------------------------------------------------------------------------------------------------------------------------------------
t_agesex <- function() { d <- E$x_age_sex; xt(rn(d, `Age band` = "age_band", Sex = "sex_lab", `Projected people` = "wt_pts", `Share of the band, per cent` = "pct_within_band", `Share of all served, per cent` = "pct_all"), "tbl_agesex") }
t_fmratio <- function() xt(rn(E$x_age_sex_ratio, `Age band` = "age_band", `Male, projected` = "Laki-laki", `Female, projected` = "Perempuan", `Female to male ratio` = "fm_ratio"), "tbl_fmratio")
t_agerate <- function() { d <- rn(E$x_served_rate_by_age, `Age band` = "band4", `Projected people served` = "msk_wt", `Projected members in the band` = "gp_wt", `Served per 100,000` = "rate_per100k")
  xt(d[order(-d$`Served per 100,000`), ], "tbl_agerate") }
t_ageprofile <- function() xt(rn(E$x_age_profile, `Age band` = "age_band", `Projected people` = "wt_pts", `Admitted, per cent` = "pct_inp", `Joint replacement, per cent` = "pct_arth", `Spending per patient, million rupiah` = "cost_per_pt_juta"), "tbl_ageprofile")
t_island <- function() { d <- E$eng_served_rate_island; d <- d[d$island != "Unknown", ]
  xt(rn(d, `Island group` = "island", `Projected people served` = "msk_wt", `Projected members` = "genpop_wt", `Served per 100,000` = "rate_per100k"), "tbl_island") }
t_islandprofile <- function() { d <- E$x_island_profile; d <- d[d$island != "Unknown", ]
  xt(rn(d, `Island group` = "island", `Projected people served` = "wt_pts", `Joint replacement, per cent` = "pct_arth", `Advanced imaging, per cent` = "pct_img", `Admitted, per cent` = "pct_inp",
        `Care in two or more years, per cent` = "pct_multiyr", `Spending per patient, million rupiah` = "cost_per_pt_juta"), "tbl_islandprofile") }
t_provrate <- function() { p <- E$x_province_profile; p <- p[p$prov != 99, ]
  d <- p[, c("prov_name", "island", "wt_pts", "rate_per100k", "arth_per100k", "pct_img", "pct_inp", "pct_multiyr", "cost_per_pt_juta")]
  names(d) <- c("Province", "Island group", "Projected people served", "Served per 100,000", "Joint replacement per 100,000", "Advanced imaging, per cent", "Admitted, per cent",
                "Care in two or more years, per cent", "Spending per patient, million rupiah")
  xt(d[order(-d$`Served per 100,000`), ], "tbl_provrate") }
t_arthprov <- function() { d <- E$eng_arth_rate_prov
  d <- rn(d, Province = "prov_name", `Island group` = "island", `Projected joint replacements` = "arth_wt", `Projected members` = "genpop_wt", `Joint replacements per 100,000` = "rate_per100k")
  d <- d[, c("Province", "Island group", "Projected joint replacements", "Projected members", "Joint replacements per 100,000")]
  xt(d[order(-d$`Joint replacements per 100,000`), ], "tbl_arthprov") }
t_district <- function() { dp <- E$eng_district_prev
  xt(data.frame(Measure = c("Districts with any served patient", "Median served patients per district, sample", "Districts with fewer than 100 sample patients", "Districts with fewer than 30 sample patients", "Largest district count, sample"),
                Value = c(nrow(dp), median(dp$raw_pts), sum(dp$raw_pts < 100), sum(dp$raw_pts < 30), max(dp$raw_pts))), "tbl_district") }

# ---- RQ3 ---------------------------------------------------------------------------------------------------------------------------------------------------
t_carelevel <- function() xt(rn(E$eng_coverage, `Care level reached` = "grpc", `Projected people` = "wt", `Sample records` = "raw", `Share, per cent` = "pct"), "tbl_carelevel")
.path_levels <- c("Non-surgical musculoskeletal care", "Physiotherapy, conservative", "Joint replacement", "Spinal surgery", "Both operations")
t_pathgrp <- function() { d <- E$x_care_path_by_subgroup; d$g <- short_grp(d$grp)
  w <- tidyr::pivot_wider(aggregate(pct ~ g + care_path, d, sum), names_from = care_path, values_from = pct, values_fill = 0)
  w <- as.data.frame(w[match(unname(GSHORT[c("back", "oa_kh", "oa_other", "inflam", "gout", "osteop", "soft")]), w$g), ]); w <- w[, c("g", intersect(.path_levels, names(w)))]
  xt(rn(w, `Diagnostic group` = "g"), "tbl_pathgrp") }
t_path <- function() { d <- rn(E$x_care_path, Pathway = "care_path", `Projected people` = "wt_pts", `Share, per cent` = "pct", `Sample records` = "raw")
  xt(d[order(-d$`Projected people`), ], "tbl_path") }
t_fktpdx <- function() { d <- E$eng_fktp_dx; d$grp <- short_grp(d$grp); d$`Share, per cent` <- round(100 * d$wt / sum(d$wt), 1)
  xt(rn(d, `Diagnostic group` = "grp", `Sample records` = "raw", `Projected contacts` = "wt")[, c("Diagnostic group", "Sample records", "Projected contacts", "Share, per cent")], "tbl_fktpdx") }
t_fktpyear <- function() xt(rn(E$eng_fktp_year, Year = "yr", `Sample records` = "raw", `Projected contacts` = "wt"), "tbl_fktpyear")
t_visits <- function() xt(rn(E$x_visits_per_patient, `Contacts in ten years` = "vb", `Projected people` = "wt_pts", `Share, per cent` = "pct"), "tbl_visits")
t_visitsgrp <- function() { d <- E$x_visits_by_subgroup; d$grp <- short_grp(d$grp)
  d <- rn(d, `Diagnostic group` = "grp", `Sample records` = "n_pts", `Mean contacts` = "mean_visits", `Median contacts` = "median_visits", `Ninetieth percentile` = "p90_visits"); xt(d[order(-d$`Mean contacts`), ], "tbl_visitsgrp") }
t_setting <- function() { d <- rn(E$eng_setting_split, Setting = "setting", `Claims, sample` = "raw", `Claims, projected` = "wt"); d$`Share of claims, per cent` <- round(100 * d$`Claims, sample` / sum(d$`Claims, sample`), 2); xt(d, "tbl_setting") }
t_util <- function() { uy <- E$eng_util_year; w <- tidyr::pivot_wider(uy[, c("yr", "level", "wt_visits")], names_from = level, values_from = wt_visits, values_fill = 0)
  w <- as.data.frame(w[order(w$yr), c("yr", "Primary care", "Referral inpatient", "Referral outpatient")]); w[, -1] <- round(w[, -1]); xt(rn(w, Year = "yr"), "tbl_util") }
t_losgrp <- function() { lg <- E$eng_los; lg$`Diagnostic group` <- ifelse(lg$grank == 9, "Unclassified, no musculoskeletal rank assigned", short_grp(lg$grp))
  d <- lg[, c("Diagnostic group", "n_inp", "mean_los", "median_los", "q1", "q3")]; names(d) <- c("Diagnostic group", "Admissions, sample", "Mean stay, days", "Median stay, days", "First quartile", "Third quartile"); xt(d, "tbl_losgrp") }
t_losclass <- function() xt(rn(E$eng_los_class, `Hospital class` = "kelas_rs", `Admissions, sample` = "n_inp", `Mean stay, days` = "mean_los", `Median stay, days` = "median_los"), "tbl_losclass")
t_ownership <- function() { d <- rn(E$eng_ownership, Ownership = "owner", `Claims, sample` = "raw", `Claims, projected` = "wt"); d$`Share, per cent` <- round(100 * d$`Claims, sample` / sum(d$`Claims, sample`), 2); xt(d, "tbl_ownership") }
t_refrate <- function() xt(rn(E$eng_referral_rate_year, Year = "yr", `Linked to a primary-care visit, per cent` = "pct_via_fktp"), "tbl_refrate")
t_referrer <- function() { d <- aggregate(cbind(raw, pct) ~ perujuk, E$eng_referrer_type, sum); d <- rn(d, `Referring facility` = "perujuk", `Claims, sample` = "raw", `Share, per cent` = "pct")
  xt(d[order(-d$`Claims, sample`), ], "tbl_referrer") }
t_refgeo <- function() { rg <- E$eng_referral_geo
  d <- data.frame(`Referral geography` = c("Within the patient's district", "Across a district boundary", "Across a province boundary"), Events = c(rg$same_kab, rg$cross_kab, rg$cross_prov), check.names = FALSE)
  d$`Share, per cent` <- round(100 * d$Events / rg$tot, 2); xt(d, "tbl_refgeo") }
t_emerg <- function() xt(rn(E$eng_emergency_year, Year = "yr", `Emergency claims, sample` = "raw_igd", `All referral claims, sample` = "tot_fkrtl", `Emergency, projected` = "wt_igd", `Emergency, per cent` = "pct_igd"), "tbl_emerg")
t_mfgeo <- function() xt(rn(E$eng_mf_geo, `Members with a resolvable registration` = "tot", `Same province, per cent` = "same_prov", `Same district, per cent` = "same_kab"), "tbl_mfgeo")
t_mfprov <- function() { mp <- rn(E$eng_mf_geo_prov, `Province code` = "prov", Members = "members", `Registered in own district, per cent` = "pct_same_kab")
  nm <- E$eng_geo_prov[, c("prov", "prov_name")]; names(nm) <- c("Province code", "Province"); nm <- nm[!is.na(nm$`Province code`), ]
  mp <- merge(mp, nm, by = "Province code", all.x = TRUE, sort = FALSE)
  xt(mp[order(mp$`Registered in own district, per cent`), c("Province", "Members", "Registered in own district, per cent")], "tbl_mfprov") }

# ---- RQ4 ---------------------------------------------------------------------------------------------------------------------------------------------------
t_surgvol <- function() { av <- rn(E$eng_arth_vol_year, Year = "yr", `Joint replacement episodes, sample` = "raw_episodes", `Joint replacement, projected` = "wt_episodes", `Patients, sample` = "raw_pts")
  sv <- rn(E$eng_spine_vol_year, Year = "yr", `Spinal surgery episodes, sample` = "raw_episodes", `Spinal surgery, projected` = "wt_episodes", `Spine patients, sample` = "raw_pts"); xt(merge(av, sv, by = "Year"), "tbl_surgvol") }
t_site <- function() xt(rn(E$eng_arth_site, `Joint site proxy` = "site", `Patients, sample` = "n_pts", `Share, per cent` = "pct"), "tbl_site")
t_dxarth <- function() xt(rn(E$eng_dx_to_arth, `Patients with knee or hip osteoarthritis` = "n_oa", `Of whom operated` = "n_operated", `Operated, per cent` = "pct_operated", `Median days from diagnosis to operation` = "median_days_dx_to_surg"), "tbl_dxarth")
t_daycase <- function() xt(rn(E$eng_daycase_year, Year = "yr", `Day-case surgical claims` = "raw_daycase", `Inpatient surgical claims` = "raw_inpat", `All surgical claims` = "raw_surg_claims", `Day case, per cent` = "pct_daycase"), "tbl_daycase")
t_arthlos <- function() xt(rn(E$eng_arth_los, `Inpatient episodes` = "n_inp", `Mean stay, days` = "mean_los", `Median stay, days` = "median_los", `Ninetieth percentile, days` = "p90_los"), "tbl_arthlos")
t_lbpimg <- function() xt(rn(E$eng_lbp_imaging, `Back or spine patients` = "n_lbp", `With advanced imaging at any time` = "n_any_img", `Any imaging, per cent` = "pct_any_img", `Imaged within 42 days of diagnosis` = "n_early_img", `Early imaging, per cent` = "pct_early_img"), "tbl_lbpimg")
t_imgyear <- function() xt(rn(E$eng_img_year, Year = "yr", `Imaging claims, sample` = "raw_img", `Imaging claims, projected` = "wt_img", `Patients imaged, sample` = "raw_img_pts"), "tbl_imgyear")
t_imgseg <- function() { d <- rn(E$x_imaging_by_segment_lbp, `Membership segment` = "seg_lab", `Back or spine patients` = "n", Imaged = "imaged", `Imaged, per cent` = "pct"); xt(d[order(-d$`Imaged, per cent`), ], "tbl_imgseg") }
TERM <- c("(Intercept)" = "Baseline odds", "age_c" = "Per ten years of age", "sex_labPerempuan" = "Female against male",
          "seg_labBukan Pekerja" = "Non-worker against nationally subsidised", "seg_labPBI APBD" = "Regionally subsidised against nationally subsidised",
          "seg_labPBPU (Mandiri)" = "Self-paying informal against nationally subsidised", "seg_labPPU" = "Formal worker against nationally subsidised",
          "seg_labMissing" = "Segment not recorded", "islandJawa" = "Java against Bali and Nusa Tenggara", "islandKalimantan" = "Kalimantan against Bali and Nusa Tenggara",
          "islandMaluku-Papua" = "Maluku and Papua against Bali and Nusa Tenggara", "islandSulawesi" = "Sulawesi against Bali and Nusa Tenggara",
          "islandSumatera" = "Sumatra against Bali and Nusa Tenggara", "islandTidak diketahui" = "Island not resolvable")
model_tbl <- function(m, name) { m <- m[!m$term %in% c("seg_labMissing", "islandTidak diketahui"), ]; d <- data.frame(Term = unname(TERM[m$term]), `Odds ratio` = m$or, `Lower bound` = m$lo, `Upper bound` = m$hi, `p value` = m$p, check.names = FALSE)
  ex_tab(d, name, digits = list(`Odds ratio` = 3, `Lower bound` = 3, `Upper bound` = 3, `p value` = 3)) }
t_imgmodel <- function() model_tbl(E$x_model_imaging, "tbl_imgmodel")
t_arthmodel <- function() model_tbl(E$x_model_arthroplasty, "tbl_arthmodel")

# ---- RQ5 ---------------------------------------------------------------------------------------------------------------------------------------------------
t_retention <- function() { d <- E$eng_retention; d$grp <- short_grp(d$grp); d <- rn(d, `Diagnostic group` = "grp", `Patients, sample` = "n_pts", `Projected patients` = "wt_pts", `Seen in two or more years` = "n_multi", `Retained, per cent` = "pct_multiyr", `Mean contacts` = "mean_visits")
  xt(d[order(-d$`Retained, per cent`), ], "tbl_retention") }
t_gap <- function() xt(rn(E$eng_visit_gap, `Consecutive contact pairs` = "n_gaps", `Median gap, days` = "median_gap", `Gaps longer than a year, per cent` = "pct_gap_gt365"), "tbl_gap")
t_gout <- function() xt(rn(E$eng_gout_continuity, `Gout patients` = "n_gout", `Mean gout contacts` = "mean_visits", `Median gout contacts` = "median_visits", `Seen in two or more years, per cent` = "pct_multiyr"), "tbl_gout")
t_ra <- function() xt(rn(E$eng_ra_continuity, `Inflammatory arthritis patients` = "n_ra", `Mean referral contacts` = "mean_fkrtl_visits", `Median referral contacts` = "median_fkrtl_visits", `Engaged in two or more years, per cent` = "pct_multiyr"), "tbl_ra")
t_cfr <- function() xt(rn(E$eng_cfr_inp, `Musculoskeletal admissions` = "n_inp", `In-hospital deaths` = "n_death", `Case fatality, per cent` = "cfr_pct"), "tbl_cfr")
t_mortyear <- function() xt(rn(E$eng_mort_inhosp, Year = "yr", `In-hospital deaths, sample` = "raw_deaths", `Projected deaths` = "wt_deaths"), "tbl_mortyear")
t_mortmember <- function() xt(rn(E$eng_mort_pstv18, `Year of death` = "dyear", `Deaths, sample` = "raw_deaths", `Projected deaths` = "wt_deaths"), "tbl_mortmember")
t_implant <- function() { d <- rn(E$eng_implant_complic, `Joint replacement patients` = "n_arth_pts", `With an implant complication code` = "n_t84_pts"); d$`Complication rate, per cent` <- round(100 * d$`With an implant complication code` / d$`Joint replacement patients`, 2); xt(d, "tbl_implant") }

# ---- RQ6 ---------------------------------------------------------------------------------------------------------------------------------------------------
t_comorb <- function() xt(rn(E$eng_comorbid, Comorbidity = "komorbid", Patients = "n_pts", `Share, per cent` = "pct"), "tbl_comorb")
t_comorbcount <- function() { d <- rn(E$eng_comorbid_count, `Number of counted conditions` = "n_komorbid", Patients = "n_pts", `Share of patients with a hospital claim, per cent` = "pct"); xt(d[, 1:3], "tbl_comorbcount") }

# ---- RQ7 ---------------------------------------------------------------------------------------------------------------------------------------------------
t_costyear <- function() xt(rn(E$eng_cost_year, Year = "yr", `Referral claims, sample` = "n_claims", `Projected spending, billion rupiah` = "total_bil_idr", `Mean cost per claim, rupiah` = "mean_cost", `Median cost per claim, rupiah` = "median_cost"), "tbl_costyear")
t_surgcost <- function() xt(rn(E$eng_surg_cost_year, Year = "yr", `Joint replacement, billion rupiah` = "arth_bil", `Spinal surgery, billion rupiah` = "spine_bil", `All musculoskeletal, billion rupiah` = "all_msk_bil", `Joint replacement claims, sample` = "n_arth_claims"), "tbl_surgcost")
t_decomp <- function() { d <- E$x_cost_decomposition[, c("yr", "wt_pts", "visits_per_patient", "cost_per_visit_juta", "cost_per_patient_juta", "idx_patients", "idx_visits_pp", "idx_cost_pv", "idx_total")]
  names(d) <- c("Year", "People served, projected", "Contacts per patient", "Cost per contact, million rupiah", "Spending per patient, million rupiah", "People index", "Contacts per patient index", "Cost per contact index", "Total spending index"); xt(d, "tbl_decomp") }
t_costgrp <- function() { d <- E$x_cost_by_subgroup; d$grp <- short_grp(d$grp); xt(rn(d, `Diagnostic group` = "grp", `Projected patients` = "wt_pts", `Spending, billion rupiah` = "cost_bil", `Mean per patient, million rupiah` = "mean_cost_juta",
        `Median per patient, million rupiah` = "median_cost_juta", `Share of spending, per cent` = "pct_of_spend"), "tbl_costgrp") }
t_pareto <- function() xt(rn(E$eng_pareto, `Top share of patients, per cent` = "top_pct", `Share of spending, per cent` = "spend_share"), "tbl_pareto")
t_costsetting <- function() xt(rn(E$eng_cost_setting, `Service category` = "kategori", `Claims, sample` = "n_claims", `Projected spending, billion rupiah` = "total_bil_idr", `Mean cost per claim, rupiah` = "mean_cost"), "tbl_costsetting")
t_cbg <- function() xt(rn(E$eng_cbg_top, `Case-mix group` = "cbg", `Claims, sample` = "n_claims", `Projected spending, billion rupiah` = "total_bil_idr", `Mean cost per claim, rupiah` = "mean_cost"), "tbl_cbg")
t_arthcost <- function() xt(rn(E$eng_arth_cost_per_ep, Year = "yr", `Episodes, sample` = "n_episodes", `Mean cost per episode, rupiah` = "mean_cost_per_ep", `Median cost per episode, rupiah` = "median_cost_per_ep"), "tbl_arthcost")
t_h0 <- function() xt(rn(E$cost_claimed_vs_verified[, 1:5], Year = "yr", `Claims with a claimed amount` = "n_claims_claimed", `Claimed (FKL47), billion rupiah` = "claimed_bil_idr", `Claims with a verified amount` = "n_claims_verified", `Verified (FKL48), billion rupiah` = "verified_bil_idr"), "tbl_h0_claimed_verified")

# ---- RQ8 ---------------------------------------------------------------------------------------------------------------------------------------------------
t_segrate <- function() { d <- rn(E$eng_ses_gradient, `Membership segment` = "segmen", `Subsidy status` = "pbi", `Projected people served` = "msk_wt", `Projected members` = "genpop_wt", `Served per 1,000 members` = "rate_per1000")
  xt(d[, c("Membership segment", "Subsidy status", "Projected people served", "Projected members", "Served per 1,000 members")], "tbl_segrate") }
t_segarth <- function() { d <- rn(E$eng_ses_gradient_arth, `Membership segment` = "segmen", `Subsidy status` = "pbi", `Projected joint replacements` = "arth_wt", `Projected members` = "genpop_wt", `Joint replacements per 100,000` = "rate_per100k")
  xt(d[, c("Membership segment", "Subsidy status", "Projected joint replacements", "Projected members", "Joint replacements per 100,000")], "tbl_segarth") }
t_arthoa <- function() { d <- rn(E$x_arth_by_segment_oa, `Membership segment` = "seg_lab", `Knee or hip osteoarthritis patients` = "n", Operated = "operated", `Operated, per cent` = "pct"); xt(d[order(-d$`Operated, per cent`), ], "tbl_arthoa") }
t_arthisland <- function() { d <- rn(E$x_arth_by_island_oa, `Island group` = "island", `Knee or hip osteoarthritis patients` = "n", Operated = "operated", `Operated, per cent` = "pct"); xt(d[d$`Island group` != "Unknown", ], "tbl_arthisland") }
t_ci <- function() { d <- rn(E$x_concentration_index, Service = "indicator", `Concentration index` = "concentration_index"); xt(d[order(-d$`Concentration index`), ], "tbl_ci") }
t_cccurve <- function() { d <- rn(E$x_concentration_curve_arth, `Membership segment` = "seg_lab", `Projected served patients` = "w", `Projected patients with a joint replacement` = "a", `Cumulative share of served patients` = "cum_pop", `Cumulative share of operations` = "cum_arth")
  xt(d[, c("Membership segment", "Projected served patients", "Projected patients with a joint replacement", "Cumulative share of served patients", "Cumulative share of operations")], "tbl_cccurve") }
t_inverse <- function() { a <- E$eng_ses_gradient; b <- E$eng_ses_gradient_arth
  m <- merge(a[, c("segmen", "genpop_wt", "rate_per1000")], b[, c("segmen", "rate_per100k")], by = "segmen")
  ref_s <- m$rate_per1000[m$segmen == "Formal-sector worker"]; ref_a <- m$rate_per100k[m$segmen == "Formal-sector worker"]
  m$`Share of membership, per cent` <- round(100 * m$genpop_wt / sum(m$genpop_wt), 1); m$`Served, relative to formal workers` <- round(m$rate_per1000 / ref_s, 2); m$`Operated, relative to formal workers` <- round(m$rate_per100k / ref_a, 2)
  m <- rn(m, `Membership segment` = "segmen", `Served per 1,000` = "rate_per1000", `Joint replacements per 100,000` = "rate_per100k")
  m <- m[, c("Membership segment", "Share of membership, per cent", "Served per 1,000", "Joint replacements per 100,000", "Served, relative to formal workers", "Operated, relative to formal workers")]
  xt(m[order(-m$`Served per 1,000`), ], "tbl_inverse") }

# ---- Quality, instrument, variables and software (text tables) -----------------------------------------------------------------------------------------------
t_blind <- function() xt(data.frame(
  `What is not observable` = c("People who never sought care", "Care paid for out of pocket outside the scheme", "Pain severity, function and radiographic grade", "Dispensed medication",
                               "The individual hospital or surgeon", "Whether an operation was offered and declined", "Care delivered by informal or traditional providers"),
  `Consequence for this paper` = c("Every rate is a served rate, not a prevalence", "Access gradients are lower bounds on the true treatment gradient",
                                   "Clinical indication cannot be held constant beyond the diagnosis code", "Continuity is measured by contacts, not by adherence",
                                   "No provider-level variation and no volume-outcome analysis", "Refusal and rationing produce the same pattern in the data",
                                   "The soft-tissue group is understated by an unknown amount"), check.names = FALSE), "tbl_blind")
t_quality <- function() { ip <- E$x_island_profile; unk <- ip$wt_pts[ip$island == "Unknown"]; tot <- sum(ip$wt_pts)
  xt(data.frame(`Quality item` = c("Projected cohort with no resolvable province", "Sample patients with a joint replacement", "Sample patients with spinal surgery", "Sample patients with osteoporosis",
                                   "Sample patients with an implant complication among the operated", "Districts contributing fewer than 100 sample patients",
                                   "Years in which the entry diagnosis field is empty", "Years in which the referral link field is unusable"),
                Value = c(round(100 * unk / tot, 2), E$eng_cohort_flow$arth_pts, E$eng_cohort_flow$spine_pts, E$eng_strata_patient$raw[E$eng_strata_patient$grp == G$osteop],
                          E$eng_implant_complic$n_t84_pts, sum(E$eng_district_prev$raw_pts < 100), 2, 4),
                Unit = c("per cent", "people", "people", "people", "people", "districts", "years", "years"), check.names = FALSE), "tbl_quality") }
t_artefacts <- function() xt(data.frame(
  `Appears to be` = c("Gatekeeping introduced in 2018", "No joint replacement before 2017", "No day-case joint replacement, ever", paste0("Depression in ", N$cm_dep$text, " of patients"),
                      paste0("A membership of ", N$frame24$text, " in 2024"), "An eighth diagnostic group in the length-of-stay table"),
  `Actually is` = c("The referral link field becoming populated", "The case-mix group being numeric until the end of 2016", "Unresolved: either true practice or a service-level coding convention",
                    "The rate at which a mood disorder is coded alongside a musculoskeletal claim", "The weight projection, which exceeds the published membership",
                    "The fallback category, relabelled here and flagged for repair in the processing of the claims"),
  `Where it appears` = c("RQ3, referral link", "RQ4, operations", "RQ4, operations", "RQ6, comorbidity", "RQ1, size and trend", "RQ3, length of stay"), check.names = FALSE), "tbl_artefacts")
t_vars <- function() xt(data.frame(
  Concept = c("Participant identity", "Household", "Weight", "Sex", "Date of birth", "Membership segment", "Ward class", "Residence province and district", "Registered facility ownership and type",
              "Diagnosis fields", "Secondary diagnosis", "Case-mix group", "Level of care", "Discharge status", "Verified claim amount", "Admission and discharge dates", "Facility ownership", "Facility type"),
  Field = c("PSTV01", "PSTV02", "PSTV15", "PSTV05", "PSTV03", "PSTV08", "PSTV07", "PSTV09 and PSTV10", "PSTV11 and PSTV12", "FKL15A, FKL16, FKL17A, FKL18", "SDX", "FKL19A", "FKL10", "FKL14", "FKL48", "FKL03 and FKL04", "FKL07", "FKL08"),
  Note = c("Text in the referral file and numeric elsewhere, cast on both sides of every join", "Cluster identifier for design-based variance", "Projects to the national membership", "1 male, 2 female",
           "Age is derived from it; the age column itself is mostly empty", "1 non-worker, 2 nationally subsidised, 3 regionally subsidised, 4 self-paying informal, 5 formal worker", "1, 2, 3 and 9 for missing",
           "Statistical office codes", "Value dictionary mapped", "Entry and primary are empty in 2015 and 2016", "Multi-code string, matched at a word start", "Numeric until the end of 2016 and descriptive text afterwards",
           "1 outpatient, 2 inpatient", "3 is death", "The amount used for every cost figure; FKL47, the claimed amount, is kept to check the rebuild", "Length of stay is their difference", "Value dictionary mapped", "Value dictionary mapped"),
  check.names = FALSE), "tbl_vars")
t_software <- function() xt(data.frame(
  Component = c("Aggregate engine", "Extra aggregates and models", "Anchor gate", "Paper source", "Frozen aggregate tables", "Database"),
  Artefact = c("R/sql_engine/01_engine_musculoskeletal.R", "R/sql_engine/02_extras_musculoskeletal.R", "R/sql_engine/03_anchor_gate_musculoskeletal.R", "report_musculoskeletal_EN.qmd and sections/",
               "data/frozen/engine_2026-09-05, 91 comma-separated files", "PostgreSQL, schema reguler"),
  Language = c("R", "R", "R", "Quarto with R", "not applicable", "SQL"), check.names = FALSE), "tbl_software")
