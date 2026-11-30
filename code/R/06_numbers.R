# Step 6. The register of every number quoted in the text. Each number is computed once here from the tables of list E (R/03_load.R) or is an
# external figure, with its source on the same line, and is registered with num(); the text reads it as N$key$text, so no number is typed by hand.
# A qualitative statement of the text (an ordering, "lowest", "no trend") is checked in STOP_IF so that a change of the data cannot leave a sentence
# that is no longer true. Reads list E (R/03_load.R) and the helpers of R/05_text_helpers.R; writes nothing (outputs/_numbers.csv is written at
# the end of the render).

n0 <- function(key, v) num(key, v, f(v, 0))                 # a count
p1 <- function(key, v, d = 1) num(key, v, pct(v, d))        # a share already in per cent
d1 <- function(key, v, d = 1) num(key, v, f(v, d))          # a number with decimals
ys <- function(key, v) num(key, v, as.character(v))        # a year, without a thousands separator
hu <- function(key, v, d = 3) num(key, v, f(round(v + sign(v) * 1e-9, d), d))   # a number rounded half up (the concentration indices of the earlier editions)
mil <- function(key, v, d = 2) num(key, v, paste(f(v / 1e6, d), "million"))   # a count in millions
bnr <- function(key, v, d = 0) num(key, v, f(v, d))         # billion rupiah, the unit is written in the text
yv <- function(d, y, col, ycol = "yr") d[[col]][d[[ycol]] == y]
words_ <- c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten", "eleven", "twelve")
nw <- function(n) if (n >= 1 && n <= 12) words_[n] else f(n, 0)
STOP_IF <- function(cond, msg) if (!isTRUE(cond)) stop("A statement of the text no longer holds on these data: ", msg, ". Edit the sentence; do not force the render.", call. = FALSE)
sg <- function(d, col, key, kcol) d[[col]][d[[kcol]] == key]   # a value of a table by the label of its row

## ---- External figures (source on the line) ----------------------------------------------------------------------------------------------
num("lbp_cases", 619, "619 million"); num("lbp_year", 2020, "2020")                       # Ferreira et al. 2023 (GBD 2021): people with low back pain worldwide in 2020
num("msk_rehab", 1.71, "1.71 billion"); num("lbp_countries", 134, "134"); num("countries_n", 204, "204")   # Cieza et al. 2020 (GBD 2019): people with musculoskeletal conditions amenable to rehabilitation; low back pain most prevalent in 134 of 204 countries
num("chou_trials", 6, "six"); num("chou_n", 1804, "1,804")                                 # Chou et al. 2009: randomised trials and patients of routine immediate lumbar imaging
num("copcord_pct", 15, "15.0%"); num("copcord_n", 3597, "3,597"); num("copcord_cities", 15, "15")   # Kurniari et al. 2025: knee osteoarthritis prevalence, adults in 15 Indonesian cities, 2023
num("oa_ina_pct", 143, "143%"); num("oa_ina_m", 153, "153%")                               # Butarbutar et al. 2024: increase of osteoarthritis cases in Indonesia 1990-2019 (women 143%, men 153%)
num("swain_k", 42, "42"); num("swain_pr3", 1.94, "1.94")                                   # Swain et al. 2020: studies; prevalence ratio of three or more comorbidities in osteoarthritis
num("cookson_en", 1.35, "1.35"); num("cookson_es", 1.43, "1.43")                           # Cookson et al. 2015: hip replacement, richest against poorest area fifth in England and Spain, 2009
num("pollock_k", 17, "17")                                                                 # Pollock et al. 2016: studies of outpatient hip and knee arthroplasty in the review (about 79,500 patients)

## ---- Cohort and case definition (Data) ------------------------------------------------------------------------------------------------------
cf <- E$eng_cohort_flow; cv <- E$eng_coverage; t1n <- E$eng_table1_n; bd <- E$x_specification_band; fc <- E$x_field_coverage_year
n0("n_member", cf$member_cohort); n0("n_any_rtl", cf$any_fkrtl_claim); n0("n_hosp", cf$msk_dx_pts); n0("n_fktp", cf$fktp_msk_pts)
n0("n_cohort", cf$analytic_cohort); n0("n_arth", cf$arth_pts); n0("n_spine", cf$spine_pts)
STOP_IF(cf$msk_dx_pts == N_HOSP, "the hospital cohort differs from the patients with a hospital claim")
d1("fktp_to_hosp", cf$fktp_msk_pts / cf$msk_dx_pts, 1)
p1("share_fktp_only", cv$pct[cv$grpc == "Primary care only"]); p1("share_both", cv$pct[cv$grpc == "Both primary and referral care"]); p1("share_rtl_only", cv$pct[cv$grpc == "Referral care only"])
mil("w_fktp_only", cv$wt[cv$grpc == "Primary care only"], 1); mil("w_hosp_any", sum(cv$wt[cv$grpc != "Primary care only"]), 2)
mil("w_cohort", t1n$wt[t1n$kolom == "Overall"], 1); mil("w_fktp", t1n$wt[t1n$kolom == "FKTP"], 1); mil("w_rtl", t1n$wt[t1n$kolom == "FKRTL"], 1); mil("w_gp", t1n$wt[t1n$kolom == "GeneralPop"], 1)
n0("n_narrow", bd$patients[grepl("^Primary diagnosis only", bd$specification)]); n0("n_adopted", bd$patients[grepl("adopted", bd$specification)])
d1("band_ratio", bd$patients[grepl("adopted", bd$specification)] / bd$patients[grepl("^Primary diagnosis only", bd$specification)], 1)
n0("n_four_fields", bd$patients[bd$specification == "Any of the four diagnosis fields"])
p1("cbg_num_2017", fc$pct_cbg_numeric[fc$yr == 2017], 1)
n0("excl_z966", E$eng_excluded_codes$z966_implant_pts); n0("excl_t84", E$eng_excluded_codes$t84_implant_complic_pts)

## the anchor gate: 66 published values of the BPJS Kesehatan sample book, 36 used to fix the specification and 30 set aside
an <- E$anchor_results; av <- E$anchor_variants
n0("anc_n", nrow(an)); n0("anc_gate", sum(an$gate == "in_gate")); n0("anc_held", sum(an$gate == "held_out"))
d1("anc_maxgap", max(abs(an$pct_gap)), 2)
STOP_IF(all(abs(an$pct_gap) <= 0.05), "a published value is no longer reproduced within 0.05 percentage points")
n0("anc_frame", an$published_n[an$anchor_id == "A01"]); n0("anc_visits_pub", an$published_n[an$anchor_id == "H01"]); n0("anc_visits_rep", an$reproduced_n[an$anchor_id == "H01"])
n0("anc_visits_gap", an$published_n[an$anchor_id == "H01"] - an$reproduced_n[an$anchor_id == "H01"])
d1("anc_visits_pct", 100 * (an$published_n[an$anchor_id == "H01"] - an$reproduced_n[an$anchor_id == "H01"]) / an$published_n[an$anchor_id == "H01"], 2)
mil("anc_weight_total", av$value[av$variant == "sum(PSTV15) over the frame"], 0)
d1("anc_unw_gap", av$value[av$variant == "unweighted record share"], 1)
p1("anc_pbi_apbn", an$published_pct[an$anchor_id == "A14"], 2); p1("anc_pbpu", an$published_pct[an$anchor_id == "A16"], 2)
p1("anc_m54", an$published_pct[an$anchor_id == "H25"], 2); p1("anc_private", an$published_pct[an$anchor_id == "H10"], 1)

## the design effect of the five headline binary indicators
de <- E$x_design_effect
d1("deff_lo", min(de$deff), 2); d1("deff_hi", max(de$deff), 2); n0("n_households", de$n_clusters[1])
d1("se_over_pct", 100 * (1 / sqrt(min(de$deff)) - 1), 0)
STOP_IF(all(de$deff < 1), "clustering no longer makes every headline variance smaller than the weight-only variance")

## ---- RQ1: size and trend ------------------------------------------------------------------------------------------------------------------------
py <- E$eng_prev_year_total; sr <- E$x_served_rate_year; inc <- E$eng_incidence; stb <- E$eng_stable_prev
mil("w15", yv(py, 2015, "wt_pts")); mil("w24", yv(py, 2024, "wt_pts"))
n0("raw15", yv(py, 2015, "raw_pts")); n0("raw24", yv(py, 2024, "raw_pts"))
d1("w_fold", yv(py, 2024, "wt_pts") / yv(py, 2015, "wt_pts"), 2)
n0("rate_fix15", yv(sr, 2015, "rate_fixed_frame")); n0("rate_fix24", yv(sr, 2024, "rate_fixed_frame"))
n0("rate15", yv(sr, 2015, "rate_moving_frame")); n0("rate24", yv(sr, 2024, "rate_moving_frame"))
d1("rate_fold", yv(sr, 2024, "rate_moving_frame") / yv(sr, 2015, "rate_moving_frame"), 2)
d1("frame_fold", yv(sr, 2024, "projected_members") / yv(sr, 2015, "projected_members"), 2)
mil("frame15", yv(sr, 2015, "projected_members"), 0); mil("frame24", yv(sr, 2024, "projected_members"), 0)
STOP_IF(abs(N$w_fold$value - N$rate_fold$value * N$frame_fold$value) < 0.02, "the growth of the number served is no longer the product of the growth of the rate and of the frame")
n0("rate19", yv(sr, 2019, "rate_moving_frame")); n0("rate20", yv(sr, 2020, "rate_moving_frame")); n0("rate18", yv(sr, 2018, "rate_moving_frame"))
p1("pand_drop", 100 * (1 - yv(sr, 2020, "rate_moving_frame") / yv(sr, 2019, "rate_moving_frame")), 0)
ys("pass19", min(sr$yr[sr$yr > 2020 & sr$rate_moving_frame >= yv(sr, 2019, "rate_moving_frame")]))
mil("new17", yv(inc, 2017, "wt_new")); mil("new21", yv(inc, 2021, "wt_new")); mil("new24", yv(inc, 2024, "wt_new")); mil("new16", yv(inc, 2016, "wt_new"))
p1("new_share24", 100 * yv(inc, 2024, "wt_new") / yv(py, 2024, "wt_pts"), 0); p1("new_share16", 100 * yv(inc, 2016, "wt_new") / yv(py, 2016, "wt_pts"), 0)
STOP_IF(min(inc$wt_new[inc$yr >= 2017]) == yv(inc, 2021, "wt_new") && which.max(inc$wt_new) == which(inc$yr == 2024), "first contacts no longer have their low in 2021 and their high in 2024")
n0("n_stable", E_SCALARS$stable_n)
mil("st15", yv(stb, 2015, "wt_pts")); mil("st16", yv(stb, 2016, "wt_pts")); mil("st21", yv(stb, 2021, "wt_pts")); mil("st24", yv(stb, 2024, "wt_pts"))
d1("st_fold", yv(stb, 2024, "wt_pts") / yv(stb, 2015, "wt_pts"), 2); p1("st_vs_peak", 100 * yv(stb, 2024, "wt_pts") / yv(stb, 2016, "wt_pts"), 0)
STOP_IF(which.max(stb$wt_pts) == which(stb$yr == 2016) && which.min(stb$wt_pts) == which(stb$yr == 2021), "the stable cohort no longer peaks in 2016 and bottoms in 2021")

## diagnostic composition
sp <- E$eng_strata_patient; gy <- E$eng_grp_year
G <- list(soft = "Soft-tissue and other musculoskeletal (M70-M79)", back = "Back and spine disorders (M47, M48, M50, M51, M54)",
          inflam = "Inflammatory arthritis (M05-M08, M45)", oa_other = "Other osteoarthritis (M15, M18, M19)", gout = "Gout (M10, M11)",
          oa_kh = "Knee and hip osteoarthritis (M16, M17)", osteop = "Osteoporosis (M80, M81)")
for (k in names(G)) p1(paste0("pat_", k), sp$pct_w[sp$grp == G[[k]]])
n0("osteop_raw", sp$raw[sp$grp == G$osteop]); n0("osteop_wt", sp$weighted[sp$grp == G$osteop])
STOP_IF(identical(sp$grp[order(-sp$pct_w)][1:2], c(G$soft, G$back)), "the two largest diagnostic groups changed")
sh <- do.call(rbind, lapply(split(gy, gy$yr), function(z) data.frame(yr = z$yr[1], soft = 100 * z$wt_pts[z$grp == G$soft] / sum(z$wt_pts), back = 100 * z$wt_pts[z$grp == G$back] / sum(z$wt_pts))))
p1("soft15", sh$soft[sh$yr == 2015]); p1("soft24", sh$soft[sh$yr == 2024]); p1("back15", sh$back[sh$yr == 2015]); p1("back24", sh$back[sh$yr == 2024])
d1("back_fold", sh$back[sh$yr == 2024] / sh$back[sh$yr == 2015], 1)
STOP_IF(all(diff(sh$back[sh$yr >= 2017]) > -1) && sh$back[sh$yr == 2024] > sh$back[sh$yr == 2015] && sh$soft[sh$yr == 2024] < sh$soft[sh$yr == 2015], "the share of back and spine disorders no longer rises while the soft-tissue share falls")

## ---- RQ2: profile and geography ---------------------------------------------------------------------------------------------------------------
t1 <- E$eng_table1; ri <- E$eng_repr_index; asx <- E$x_age_sex; fm <- E$x_age_sex_ratio; ar <- E$x_served_rate_by_age; ap <- E$x_age_profile
t1v <- function(ch, lv, col) t1[[col]][t1$char == ch & t1$level == lv]
p1("fem_pat", t1v("Sex", "Female", "Overall")); p1("fem_gp", t1v("Sex", "Female", "GeneralPop"))
p1("a4059_pat", t1v("Age group", "40-59", "Overall")); p1("a4059_gp", t1v("Age group", "40-59", "GeneralPop"))
p1("a18_pat", t1v("Age group", "<18", "Overall")); p1("a18_gp", t1v("Age group", "<18", "GeneralPop"))
p1("a60_pat", t1v("Age group", ">=60", "Overall")); p1("a60_gp", t1v("Age group", ">=60", "GeneralPop"))
rv <- function(ch, lv) ri$repr[ri$char == ch & ri$level == lv]
d1("ri_fem", rv("Sex", "Female"), 2); d1("ri_4059", rv("Age group", "40-59"), 2); d1("ri_apbd", rv("Membership segment", "Regionally subsidised"), 2)
d1("ri_child", rv("Age group", "<18"), 2); d1("ri_mp", rv("Island group", "Maluku and Papua"), 2); d1("ri_ppu", rv("Membership segment", "Formal-sector worker"), 2)
d1("ri_class2", rv("Ward class", "Class II"), 2)
STOP_IF(ri$repr[ri$char == "Membership segment"][which.min(ri$repr[ri$char == "Membership segment"])] == N$ri_apbd$value, "the regionally subsidised segment is no longer the least represented segment")
p1("pat_apbd", t1v("Membership segment", "Regionally subsidised", "Overall")); p1("gp_apbd", t1v("Membership segment", "Regionally subsidised", "GeneralPop"))
p1("hosp_apbn", t1v("Membership segment", "Nationally subsidised", "FKRTL")); p1("gp_apbn", t1v("Membership segment", "Nationally subsidised", "GeneralPop"))
bm <- function(a) asx$pct_within_band[asx$age_band == a & asx$sex_lab == "Male"]; bf <- function(a) asx$pct_within_band[asx$age_band == a & asx$sex_lab == "Female"]
p1("male_u15", bm("0-14")); p1("fem_1524", bf("15-24"))
d1("fm_peak", max(fm$fm_ratio), 2); num("fm_peak_band", fm$age_band[which.max(fm$fm_ratio)], gsub("-", " to ", fm$age_band[which.max(fm$fm_ratio)])); d1("fm_u15", fm$fm_ratio[fm$age_band == "0-14"], 2)
STOP_IF(fm$age_band[which.max(fm$fm_ratio)] == "45-54", "the female excess no longer peaks at 45 to 54")
for (b in c("<18", "18-39", "40-59", ">=60")) n0(paste0("rate_age_", gsub("[<>=-]", "", b)), ar$rate_per100k[ar$band4 == b])
STOP_IF(ar$band4[which.max(ar$rate_per100k)] == "40-59" && ar$rate_per100k[ar$band4 == ">=60"] < max(ar$rate_per100k), "the served rate no longer turns down after 60")
p1("inp_75", ap$pct_inp[ap$age_band == "75+"], 1); p1("inp_0014", ap$pct_inp[ap$age_band == "0-14"], 1); d1("cost_pt_5564", ap$cost_per_pt_juta[ap$age_band == "55-64"], 2); d1("cost_pt_75", ap$cost_per_pt_juta[ap$age_band == "75+"], 2)
d1("cost_pt_0014", ap$cost_per_pt_juta[ap$age_band == "0-14"], 2)
STOP_IF(ap$age_band[which.max(ap$cost_per_pt_juta)] == "55-64" && ap$age_band[which.max(ap$pct_inp)] == "75+", "admission no longer rises to the oldest band or spending no longer peaks at 55 to 64")

## islands and provinces
isl <- E$eng_served_rate_island; isl <- isl[isl$island != "Unknown", ]; ip <- E$x_island_profile; pp <- E$x_province_profile; pp <- pp[pp$prov != 99, ]
for (k in c("Java", "Sumatra", "Sulawesi", "Bali and Nusa Tenggara", "Kalimantan", "Maluku and Papua")) n0(paste0("isl_", tolower(substr(gsub(" and .*| ", "", k), 1, 4))), isl$rate_per100k[isl$island == k])
d1("isl_ratio", max(isl$rate_per100k) / min(isl$rate_per100k), 1)
STOP_IF(isl$island[which.max(isl$rate_per100k)] == "Java" && isl$island[which.min(isl$rate_per100k)] == "Maluku and Papua", "Java and Maluku and Papua are no longer the extremes of the island gradient")
p1("inp_java", ip$pct_inp[ip$island == "Java"], 1); p1("inp_sul", ip$pct_inp[ip$island == "Sulawesi"], 1); p1("inp_mp", ip$pct_inp[ip$island == "Maluku and Papua"], 1)
STOP_IF(min(ip$pct_inp[ip$island != "Unknown"]) == ip$pct_inp[ip$island == "Java"], "Java no longer has the lowest admitted share")
po <- pp[order(-pp$rate_per100k), ]
for (i in 1:4) { num(paste0("prov_hi", i), po$prov_name[i], po$prov_name[i]); n0(paste0("prov_hi", i, "_rate"), po$rate_per100k[i]) }
for (i in 1:2) { j <- nrow(po) + 1 - i; num(paste0("prov_lo", i), po$prov_name[j], po$prov_name[j]); n0(paste0("prov_lo", i, "_rate"), po$rate_per100k[j]) }
num("prov_hi_name", po$prov_name[1], po$prov_name[1]); num("prov_lo_name", po$prov_name[nrow(po)], po$prov_name[nrow(po)])
d1("prov_ratio", po$rate_per100k[1] / po$rate_per100k[nrow(po)], 1); n0("n_prov", nrow(po))
ja <- pp[!is.na(pp$arth_per100k), ]; ja <- ja[order(-ja$arth_per100k), ]
d1("ja_top1", ja$arth_per100k[1], 1); num("ja_top1_name", ja$prov_name[1], ja$prov_name[1]); d1("ja_top2", ja$arth_per100k[2], 1); num("ja_top2_name", ja$prov_name[2], ja$prov_name[2])
d1("ja_top3", ja$arth_per100k[3], 1); num("ja_top3_name", ja$prov_name[3], ja$prov_name[3])
n0("ja_n_below5", sum(ja$arth_per100k < 5)); n0("ja_n_none", nrow(pp) - nrow(ja))
num("ja_none_names", paste(sort(pp$prov_name[is.na(pp$arth_per100k)]), collapse = " and "), paste(sort(pp$prov_name[is.na(pp$arth_per100k)]), collapse = " and "))
d1("ja_papua", pp$arth_per100k[pp$prov_name == "Papua"], 1)
d1("ja_bali", pp$arth_per100k[pp$prov_name == "Bali"], 1); n0("sr_bali", pp$rate_per100k[pp$prov_name == "Bali"]); d1("ja_diy", pp$arth_per100k[pp$prov_name == "DI Yogyakarta"], 1); n0("sr_diy", pp$rate_per100k[pp$prov_name == "DI Yogyakarta"])
d1("ja_jkt", pp$arth_per100k[pp$prov_name == "DKI Jakarta"], 1); n0("sr_jkt", pp$rate_per100k[pp$prov_name == "DKI Jakarta"])
d1("ja_sr_cor", cor(pp$rate_per100k[!is.na(pp$arth_per100k)], pp$arth_per100k[!is.na(pp$arth_per100k)], method = "spearman"), 2)
p1("unk_prov", 100 * E$x_island_profile$wt_pts[E$x_island_profile$island == "Unknown"] / sum(E$x_island_profile$wt_pts), 1)
dp <- E$eng_district_prev
n0("n_districts", nrow(dp)); n0("dist_median", median(dp$raw_pts)); n0("dist_lt100", sum(dp$raw_pts < 100)); n0("dist_lt30", sum(dp$raw_pts < 30)); n0("dist_max", max(dp$raw_pts))

## ---- RQ3: pathway, levels of care, referral ----------------------------------------------------------------------------------------------------
fd <- E$eng_fktp_dx; fy <- E$eng_fktp_year; vp <- E$x_visits_per_patient; vg <- E$x_visits_by_subgroup; ss <- E$eng_setting_split; uy <- E$eng_util_year
lo <- E$eng_los; lc <- E$eng_los_class; ow <- E$eng_ownership; rr <- E$eng_referral_rate_year; rt <- E$eng_referrer_type; rg <- E$eng_referral_geo
em <- E$eng_emergency_year; mg <- E$eng_mf_geo; mp <- E$eng_mf_geo_prov
fdv <- function(k) fd$raw[fd$grp == G[[k]]]
for (k in names(G)) n0(paste0("fktp_", k), fdv(k))
sh_f <- setNames(100 * fd$wt / sum(fd$wt), fd$grp)                                           # share of projected primary-care contacts
sh_p <- setNames(t1$FKTP[t1$char == "Diagnostic group"], t1$level[t1$char == "Diagnostic group"]); sh_h <- setNames(t1$FKRTL[t1$char == "Diagnostic group"], t1$level[t1$char == "Diagnostic group"])   # share of primary-care patients and of hospital patients
p1("fktp_sh_inflam", sh_p[[G$inflam]]); p1("hosp_sh_inflam", sh_h[[G$inflam]]); d1("ratio_inflam", sh_p[[G$inflam]] / sh_h[[G$inflam]], 1)
p1("fktp_sh_soft", sh_p[[G$soft]]); p1("hosp_sh_soft", sh_h[[G$soft]]); p1("fktp_sh_back", sh_p[[G$back]]); p1("hosp_sh_back", sh_h[[G$back]])
p1("fktp_ct_soft", sh_f[[G$soft]]); p1("fktp_ct_back", sh_f[[G$back]]); p1("fktp_ct_inflam", sh_f[[G$inflam]])
STOP_IF(which.max(sh_p / sh_h[names(sh_p)]) == which(names(sh_p) == G$inflam), "inflammatory arthritis no longer has the highest primary-care to hospital share ratio")
STOP_IF(sh_h[[G$back]] > sh_p[[G$back]], "back and spine disorders are no longer a larger share at referral level than in primary care")
mil("fy15", yv(fy, 2015, "wt"), 1); mil("fy24", yv(fy, 2024, "wt"), 1); d1("fy_fold", yv(fy, 2024, "wt") / yv(fy, 2015, "wt"), 1)
p1("vis1", vp$pct[vp$vb == "1"]); p1("vis2", vp$pct[vp$vb == "2"]); p1("vis10", sum(vp$pct[vp$vb %in% c("10-19", "20+")]))
d1("vis_oa", vg$mean_visits[vg$grp == G$oa_kh], 1); d1("vis_back", vg$mean_visits[vg$grp == G$back], 1); d1("vis_soft", vg$mean_visits[vg$grp == G$soft], 1)
d1("vis_inflam", vg$mean_visits[vg$grp == G$inflam], 1); d1("vis_gout", vg$mean_visits[vg$grp == G$gout], 1)
n0("rtl_claims", sum(ss$raw)); n0("rtl_out", ss$raw[ss$setting == "Outpatient referral care"]); n0("rtl_inp", ss$raw[ss$setting == "Inpatient referral care"])
p1("rtl_inp_pct", 100 * ss$raw[ss$setting == "Inpatient referral care"] / sum(ss$raw), 1)
mil("rtl_out_w", ss$wt[ss$setting == "Outpatient referral care"], 1); mil("rtl_inp_w", ss$wt[ss$setting == "Inpatient referral care"], 1)
ut <- function(l, y) uy$wt_visits[uy$level == l & uy$yr == y]
d1("util_out_fold", ut("Referral outpatient", 2024) / ut("Referral outpatient", 2015), 1); d1("util_inp_fold", ut("Referral inpatient", 2024) / ut("Referral inpatient", 2015), 1)
d1("util_fktp_fold", ut("Primary care", 2024) / ut("Primary care", 2015), 1)
STOP_IF(N$util_out_fold$value > N$util_fktp_fold$value && N$util_fktp_fold$value > N$util_inp_fold$value, "referral outpatient care no longer grew fastest, then primary care, then admissions")
p1("rtl_share15", 100 * sum(uy$wt_visits[uy$yr == 2015 & uy$level != "Primary care"]) / sum(uy$wt_visits[uy$yr == 2015]), 1)
p1("rtl_share24", 100 * sum(uy$wt_visits[uy$yr == 2024 & uy$level != "Primary care"]) / sum(uy$wt_visits[uy$yr == 2024]), 1)
d1("los_lo", min(lo$mean_los[lo$grank < 9]), 1); d1("los_hi", max(lo$mean_los[lo$grank < 9]), 1)
n0("los_med_lo", min(lo$median_los[lo$grank < 9])); n0("los_med_hi", max(lo$median_los[lo$grank < 9]))
d1("los_unclass", lo$mean_los[lo$grank == 9], 1); n0("n_unclass", lo$n_inp[lo$grank == 9]); n0("n_inp_adm", sum(lo$n_inp))
for (k in c("Class A", "Class B", "Class C", "Class D", "Specialist or other")) d1(paste0("los_", tolower(substr(k, nchar(k), nchar(k)))), lc$mean_los[lc$kelas_rs == k], 1)
d1("los_spec", lc$mean_los[lc$kelas_rs == "Specialist or other"], 1); n0("los_spec_med", lc$median_los[lc$kelas_rs == "Specialist or other"])
STOP_IF(identical(lc$kelas_rs[order(lc$mean_los)], c("Class D", "Class C", "Class B", "Class A", "Specialist or other")), "the mean stay no longer rises from class D to class A to specialist hospitals")
n0("own_priv", ow$raw[ow$owner == "Private"]); n0("own_pub", ow$raw[ow$owner == "Public"]); p1("own_priv_pct", 100 * ow$raw[ow$owner == "Private"] / sum(ow$raw), 1)
p1("ref0", yv(rr, 2015, "pct_via_fktp"), 0); p1("ref17", yv(rr, 2017, "pct_via_fktp")); p1("ref18", yv(rr, 2018, "pct_via_fktp"))
p1("ref_lo", min(rr$pct_via_fktp[rr$yr >= 2019])); p1("ref_hi", max(rr$pct_via_fktp[rr$yr >= 2019])); p1("ref24", yv(rr, 2024, "pct_via_fktp"))
rt2 <- aggregate(pct ~ perujuk, rt, sum); rp_ <- function(k) rt2$pct[rt2$perujuk == k]
p1("refr_phc", rp_("Primary health centre")); p1("refr_clinic", rp_("Primary clinic")); p1("refr_hosp", rp_("Hospital")); p1("refr_gp", rp_("General practitioner"))
p1("refr_out_phc", 100 - rp_("Primary health centre"), 1); STOP_IF(rt2$perujuk[which.max(rt2$pct)] == "Primary health centre", "the primary health centre is no longer the largest referrer")
n0("geo_tot", rg$tot); p1("geo_same", 100 * rg$same_kab / rg$tot); p1("geo_cross_kab", 100 * rg$cross_kab / rg$tot); p1("geo_cross_prov", 100 * rg$cross_prov / rg$tot)
p1("em15", yv(em, 2015, "pct_igd")); p1("em18", yv(em, 2018, "pct_igd")); p1("em24", yv(em, 2024, "pct_igd")); p1("em_max", max(em$pct_igd))
STOP_IF(which.max(em$pct_igd) == which(em$yr == 2018), "emergency entry no longer peaks in 2018")
p1("reg_prov", mg$same_prov); p1("reg_kab", mg$same_kab); n0("reg_n", mg$tot); p1("reg_out", 100 - mg$same_kab, 1)
mpn <- merge(mp, E$eng_geo_prov[!duplicated(E$eng_geo_prov$prov), c("prov", "prov_name")], by = "prov", all.x = TRUE); mpn <- mpn[!is.na(mpn$prov_name) & !mpn$prov %in% c(98, 99), ]
mpn <- mpn[order(mpn$pct_same_kab), ]; num("reg_low1", mpn$prov_name[1], mpn$prov_name[1]); p1("reg_low1_pct", mpn$pct_same_kab[1]); num("reg_low2", mpn$prov_name[2], mpn$prov_name[2]); p1("reg_low2_pct", mpn$pct_same_kab[2])
num("reg_low3", mpn$prov_name[3], mpn$prov_name[3]); p1("reg_low3_pct", mpn$pct_same_kab[3]); p1("reg_high", max(mpn$pct_same_kab))

## ---- RQ4: operations and imaging --------------------------------------------------------------------------------------------------------------------
av_ <- E$eng_arth_vol_year; sv <- E$eng_spine_vol_year; site <- E$eng_arth_site; dx <- E$eng_dx_to_arth; dcy <- E$eng_daycase_year; alos <- E$eng_arth_los
li <- E$eng_lbp_imaging; iy <- E$eng_img_year; isg <- E$x_imaging_by_segment_lbp; mi <- E$x_model_imaging; cp <- E$x_care_path
n0("arth17_raw", yv(av_, 2017, "raw_episodes")); n0("arth24_raw", yv(av_, 2024, "raw_episodes")); n0("arth17_w", yv(av_, 2017, "wt_episodes")); n0("arth24_w", yv(av_, 2024, "wt_episodes"))
n0("spine17_raw", yv(sv, 2017, "raw_episodes")); n0("spine24_raw", yv(sv, 2024, "raw_episodes")); n0("spine17_w", yv(sv, 2017, "wt_episodes")); n0("spine24_w", yv(sv, 2024, "wt_episodes"))
STOP_IF(yv(av_, 2020, "raw_episodes") == min(av_$raw_episodes), "joint replacement no longer dips in 2020")
STOP_IF(yv(av_, 2024, "raw_episodes") > 2 * yv(av_, 2021, "raw_episodes") && yv(sv, 2024, "raw_episodes") > 1.5 * yv(sv, 2021, "raw_episodes"), "both operations no longer grow steeply after 2021")
p1("site_knee", site$pct[site$site == "Knee, M17"]); p1("site_hip", site$pct[site$site == "Hip, M16"]); p1("site_both", site$pct[site$site == "Knee and hip, M16 and M17"]); p1("site_none", site$pct[site$site == "No knee or hip code in the record"])
n0("site_n", sum(site$n_pts))
n0("oa_dx_n", dx$n_oa); n0("oa_dx_op", dx$n_operated); p1("oa_dx_pct", dx$pct_operated, 2); n0("oa_dx_days", dx$median_days_dx_to_surg)
n0("day_zero", sum(dcy$raw_daycase)); n0("day_surg", sum(dcy$raw_surg_claims)); n0("alos_n", alos$n_inp); d1("alos_mean", alos$mean_los, 1); n0("alos_med", alos$median_los); n0("alos_p90", alos$p90_los)
STOP_IF(sum(dcy$raw_daycase) == 0, "a day-case joint replacement or spinal operation now appears in the claims")
d1("op_per_thousand", 1000 * sum(cp$wt_pts[cp$care_path %in% c("Joint replacement", "Spinal surgery", "Both operations")]) / sum(cp$wt_pts), 1)
p1("path_physio", cp$pct[cp$care_path == "Physiotherapy, conservative"], 1); p1("path_nonsurg", cp$pct[cp$care_path == "Non-surgical musculoskeletal care"], 1)
n0("lbp_n", li$n_lbp); n0("lbp_img", li$n_any_img); p1("lbp_img_pct", li$pct_any_img); n0("lbp_early", li$n_early_img); p1("lbp_early_pct", li$pct_early_img)
d1("lbp_early_one_in", 100 / li$pct_early_img, 0)
n0("img17_raw", yv(iy, 2017, "raw_img")); n0("img24_raw", yv(iy, 2024, "raw_img")); n0("img17_w", yv(iy, 2017, "wt_img")); n0("img24_w", yv(iy, 2024, "wt_img"))
d1("img_fold", yv(iy, 2024, "wt_img") / yv(iy, 2017, "wt_img"), 1)
d1("img_people_fold", yv(py, 2024, "wt_pts") / yv(py, 2017, "wt_pts"), 1)
d1("img_contact_fold", sum(uy$wt_visits[uy$yr == 2024]) / sum(uy$wt_visits[uy$yr == 2017]), 1)
STOP_IF(N$img_fold$value > N$img_contact_fold$value && N$img_contact_fold$value > N$img_people_fold$value, "advanced imaging no longer grew faster than contacts and people")
d1("img_over", N$img_fold$value / N$img_contact_fold$value, 1)
n0("seg_lbp_n", sum(isg$n)); n0("seg_lbp_img", sum(isg$imaged))
ig <- function(s) isg$pct[!is.na(isg$seg_lab) & isg$seg_lab == s]
p1("img_apbn", ig("Nationally subsidised"), 2); p1("img_apbd", ig("Regionally subsidised"), 2); p1("img_ppu", ig("Formal-sector worker"), 2); p1("img_nw", ig("Non-worker"), 2); p1("img_pbpu", ig("Self-paying informal"), 2)
d1("img_ratio", ig("Self-paying informal") / ig("Nationally subsidised"), 2); d1("img_quarter", ig("Nationally subsidised") / ig("Self-paying informal"), 2)
STOP_IF(which.min(c(ig("Nationally subsidised"), ig("Regionally subsidised"), ig("Formal-sector worker"), ig("Non-worker"), ig("Self-paying informal"))) == 1, "the nationally subsidised segment no longer has the lowest imaging rate")
or_ <- function(term, col = "or", d = mi) d[[col]][d$term == term]
d1("or_pbpu", or_("seg_labPBPU (Mandiri)"), 2); d1("or_nw", or_("seg_labBukan Pekerja"), 2); d1("or_ppu", or_("seg_labPPU"), 2); d1("or_apbd", or_("seg_labPBI APBD"), 2)
d1("or_sumatra", or_("islandSumatera"), 2); d1("or_sulawesi", or_("islandSulawesi"), 2); d1("or_mp", or_("islandMaluku-Papua"), 2); d1("or_fem", or_("sex_labPerempuan"), 2)
p1("or_age", 100 * (or_("age_c") - 1), 1)
STOP_IF(all(c(or_("seg_labPBPU (Mandiri)", "lo"), or_("seg_labBukan Pekerja", "lo"), or_("seg_labPPU", "lo"), or_("seg_labPBI APBD", "lo")) > 1), "a membership segment no longer has imaging odds above the nationally subsidised segment")

## ---- RQ5: continuity and outcomes ------------------------------------------------------------------------------------------------------------------------
rt_ <- E$eng_retention; vgap <- E$eng_visit_gap; gc <- E$eng_gout_continuity; ra <- E$eng_ra_continuity; cfr <- E$eng_cfr_inp; mi_ <- E$eng_mort_inhosp; mm <- E$eng_mort_pstv18; ic <- E$eng_implant_complic
for (k in names(G)) p1(paste0("ret_", k), rt_$pct_multiyr[rt_$grp == G[[k]]])
STOP_IF(identical(rt_$grp[order(-rt_$pct_multiyr)], G[c("oa_kh", "back", "oa_other", "inflam", "gout", "osteop", "soft")] |> unlist() |> unname()), "the order of the groups by continuity changed")
n0("gap_n", vgap$n_gaps); n0("gap_med", vgap$median_gap); p1("gap_year", vgap$pct_gap_gt365)
n0("gout_n", gc$n_gout); d1("gout_mean", gc$mean_visits, 1); n0("gout_med", gc$median_visits); p1("gout_multi", gc$pct_multiyr); p1("gout_single", 100 - gc$pct_multiyr)
n0("ra_n", ra$n_ra); d1("ra_mean", ra$mean_fkrtl_visits, 1); n0("ra_med", ra$median_fkrtl_visits); p1("ra_multi", ra$pct_multiyr)
n0("n_gout_group", rt_$n_pts[rt_$grp == G$gout])
n0("cfr_n", cfr$n_inp); n0("cfr_deaths", cfr$n_death); p1("cfr_pct", cfr$cfr_pct, 2)
n0("mort_lo", min(mm$raw_deaths)); n0("mort_hi", max(mm$raw_deaths)); ys("mort_y_lo", mm$dyear[which.min(mm$raw_deaths)]); ys("mort_y_hi", mm$dyear[which.max(mm$raw_deaths)])
ys("mort_first", min(mm$dyear)); n0("inh_lo", min(mi_$raw_deaths)); n0("inh_hi", max(mi_$raw_deaths)); n0("inh24", yv(mi_, 2024, "raw_deaths")); n0("inh15", yv(mi_, 2015, "raw_deaths"))
n0("imp_n", ic$n_arth_pts); n0("imp_t84", ic$n_t84_pts); p1("imp_pct", 100 * ic$n_t84_pts / ic$n_arth_pts, 1)

## ---- RQ6: comorbidity ------------------------------------------------------------------------------------------------------------------------------------
cm <- E$eng_comorbid; cc <- E$eng_comorbid_count
cmp <- function(k) cm$pct[cm$komorbid == k]
p1("cm_ht", cmp("Hypertension (I10-I15)")); p1("cm_dm", cmp("Diabetes (E10-E14)")); p1("cm_ihd", cmp("Ischaemic heart disease (I20-I25)")); p1("cm_dyl", cmp("Dyslipidaemia (E78)"))
p1("cm_stroke", cmp("Stroke (I60-I69)")); p1("cm_ckd", cmp("Chronic kidney disease (N17-N19)")); p1("cm_dep", cmp("Depression and mood disorder (F30-F33)")); p1("cm_obe", cmp("Obesity (E66)"))
d1("cm_dep_per_k", round(10 * cmp("Depression and mood disorder (F30-F33)")), 0); n0("cm_dep_n", cm$n_pts[cm$komorbid == "Depression and mood disorder (F30-F33)"]); n0("cm_ht_n", cm$n_pts[cm$komorbid == "Hypertension (I10-I15)"])
ccp <- function(k) cc$pct[cc$n_komorbid == k]
p1("cc0", ccp("0")); p1("cc1", ccp("1")); p1("cc2", ccp("2")); p1("cc3", ccp("3+")); n0("cc3_n", cc$n_pts[cc$n_komorbid == "3+"]); d1("cc3_one_in", 100 / ccp("3+"), 0)
STOP_IF(all(cc$bound == "exact"), "the comorbidity count table is bounded and no longer exact")

## ---- RQ7: cost (the verified amount, FKL48) ----------------------------------------------------------------------------------------------------------
cy <- E$eng_cost_year; sc <- E$eng_surg_cost_year; dc <- E$x_cost_decomposition; cg <- E$x_cost_by_subgroup; pa <- E$eng_pareto; cs <- E$eng_cost_setting
cba <- E$eng_cbg_top; ac <- E$eng_arth_cost_per_ep; cvv <- E$cost_claimed_vs_verified; cfc <- E$cost_field_coverage; cix <- E$x_concentration_index
bnr("sp15", yv(cy, 2015, "total_bil_idr"), 1); bnr("sp24", yv(cy, 2024, "total_bil_idr"), 1); bnr("sp_total", sum(cy$total_bil_idr), 0); d1("sp_trn", sum(cy$total_bil_idr) / 1e3, 1)
d1("sp_fold", yv(cy, 2024, "total_bil_idr") / yv(cy, 2015, "total_bil_idr"), 1); d1("sp_trn15", yv(cy, 2015, "total_bil_idr") / 1e3, 1); d1("sp_trn24", yv(cy, 2024, "total_bil_idr") / 1e3, 1)
n0("claims15", yv(cy, 2015, "n_claims")); n0("claims24", yv(cy, 2024, "n_claims"))
n0("mean15", yv(cy, 2015, "mean_cost")); n0("mean24", yv(cy, 2024, "mean_cost")); n0("med15", yv(cy, 2015, "median_cost")); n0("med24", yv(cy, 2024, "median_cost"))
d1("sp_arth_bn", cs$total_bil_idr[cs$kategori == "Joint replacement"], 0); d1("sp_spine_bn", cs$total_bil_idr[cs$kategori == "Spinal surgery"], 0)
d1("sp_ops_bn", sum(cs$total_bil_idr[cs$kategori %in% c("Joint replacement", "Spinal surgery")]), 0); p1("sp_ops_pct", 100 * sum(cs$total_bil_idr[cs$kategori %in% c("Joint replacement", "Spinal surgery")]) / sum(cs$total_bil_idr), 1)
d1("sp_img_bn", cs$total_bil_idr[cs$kategori == "Advanced imaging"], 0); d1("ops_over_img", sum(cs$total_bil_idr[cs$kategori %in% c("Joint replacement", "Spinal surgery")]) / cs$total_bil_idr[cs$kategori == "Advanced imaging"], 1)
d1("sp_out_bn", cs$total_bil_idr[cs$kategori == "Outpatient, non-surgical"], 0); d1("sp_inp_bn", cs$total_bil_idr[cs$kategori == "Inpatient, non-surgical"], 0)
p1("sp_out_pct", 100 * cs$total_bil_idr[cs$kategori == "Outpatient, non-surgical"] / sum(cs$total_bil_idr), 1); p1("sp_inp_pct", 100 * cs$total_bil_idr[cs$kategori == "Inpatient, non-surgical"] / sum(cs$total_bil_idr), 1)
p1("cl_out_pct", 100 * cs$n_claims[cs$kategori == "Outpatient, non-surgical"] / sum(cs$n_claims), 1); p1("cl_inp_pct", 100 * cs$n_claims[cs$kategori == "Inpatient, non-surgical"] / sum(cs$n_claims), 1)
n0("cl_out", cs$n_claims[cs$kategori == "Outpatient, non-surgical"]); n0("cl_inp", cs$n_claims[cs$kategori == "Inpatient, non-surgical"]); n0("cl_arth", cs$n_claims[cs$kategori == "Joint replacement"])
n0("cl_spine", cs$n_claims[cs$kategori == "Spinal surgery"]); n0("cl_img", cs$n_claims[cs$kategori == "Advanced imaging"])
mc <- function(k) cs$mean_cost[cs$kategori == k]
n0("mc_out", mc("Outpatient, non-surgical")); d1("mc_inp", mc("Inpatient, non-surgical") / 1e6, 1); d1("mc_arth", mc("Joint replacement") / 1e6, 1); d1("mc_spine", mc("Spinal surgery") / 1e6, 1); d1("mc_img", mc("Advanced imaging") / 1e6, 1)
n0("price_factor", floor(max(cs$mean_cost) / min(cs$mean_cost)))
STOP_IF(cs$kategori[which.max(cs$total_bil_idr)] == "Outpatient, non-surgical" && cs$kategori[which.max(cs$mean_cost)] == "Joint replacement" && cs$kategori[which.min(cs$mean_cost)] == "Outpatient, non-surgical", "the largest block of spending, the dearest claim or the cheapest claim changed")
ix <- function(col) dc[[col]][dc$yr == 2024]
d1("idx_total", ix("idx_total"), 0); d1("idx_pat", ix("idx_patients"), 0); d1("idx_vpp", ix("idx_visits_pp"), 0); d1("idx_cpv", ix("idx_cost_pv"), 0)
d1("vpp15", yv(dc, 2015, "visits_per_patient"), 2); d1("vpp24", yv(dc, 2024, "visits_per_patient"), 2)
d1("cpv15", 1000 * yv(dc, 2015, "cost_per_visit_juta"), 0); d1("cpv24", 1000 * yv(dc, 2024, "cost_per_visit_juta"), 0)
d1("cpp15", 1000 * yv(dc, 2015, "cost_per_patient_juta"), 0); d1("cpp24", 1000 * yv(dc, 2024, "cost_per_patient_juta"), 0)
STOP_IF(abs(ix("idx_total") / 100 - ix("idx_patients") / 100 * ix("idx_visits_pp") / 100 * ix("idx_cost_pv") / 100) < 0.02 * ix("idx_total") / 100, "the three indices no longer multiply to the total index")
d1("price_log_share", 100 * log(ix("idx_cost_pv") / 100) / log(ix("idx_total") / 100), 0)
STOP_IF(ix("idx_cost_pv") > 100 && N$price_log_share$value < 25, "the price share of the growth is no longer a minor share")
gs <- function(k, col) cg[[col]][cg$grp == G[[k]]]
p1("cost_back", gs("back", "pct_of_spend")); p1("cost_soft", gs("soft", "pct_of_spend")); p1("cost_oa_kh", gs("oa_kh", "pct_of_spend")); p1("cost_inflam", gs("inflam", "pct_of_spend")); p1("cost_gout", gs("gout", "pct_of_spend"))
d1("cost_mean_back", gs("back", "mean_cost_juta"), 1); d1("cost_mean_oa_kh", gs("oa_kh", "mean_cost_juta"), 1); d1("cost_mean_soft", gs("soft", "mean_cost_juta"), 1); d1("cost_med_back", gs("back", "median_cost_juta"), 1)
d1("cost_med_soft", gs("soft", "median_cost_juta"), 2)
STOP_IF(cg$grp[which.max(cg$pct_of_spend)] == G$back && gs("back", "pct_of_spend") > sp$pct_w[sp$grp == G$back], "back and spine disorders no longer carry a larger share of spending than of patients")
for (k in c(1, 5, 10, 20)) p1(paste0("top", k), pa$spend_share[pa$top_pct == k])
d1("arthep_lo", min(ac$mean_cost_per_ep) / 1e6, 1); d1("arthep_hi", max(ac$mean_cost_per_ep) / 1e6, 1); ys("arthep_hi_year", ac$yr[which.max(ac$mean_cost_per_ep)]); n0("arthep_hi_n", ac$n_episodes[which.max(ac$mean_cost_per_ep)])
d1("arthep_med_lo", min(ac$median_cost_per_ep) / 1e6, 1); d1("arthep_med_hi", max(ac$median_cost_per_ep) / 1e6, 1); n0("arthep_n_years", nrow(ac))
STOP_IF(ac$n_episodes[which.max(ac$mean_cost_per_ep)] == min(ac$n_episodes), "the dearest year of joint replacement is no longer the year with the fewest episodes")
n0("cbg_730", cba$n_claims[cba$cbg == "730"])
cvv$gap <- 100 * (cvv$verified_bil_idr / cvv$claimed_bil_idr - 1)
d1("cv_gap_max", max(abs(cvv$gap)), 2); bnr("cv_claimed_total", sum(cvv$claimed_bil_idr), 0); bnr("cv_verified_total", sum(cvv$verified_bil_idr), 0); d1("cv_total_gap", 100 * (1 - sum(cvv$verified_bil_idr) / sum(cvv$claimed_bil_idr)), 2)
bnr("cv_claimed24", yv(cvv, 2024, "claimed_bil_idr"), 1); bnr("cv_verified24", yv(cvv, 2024, "verified_bil_idr"), 1)
n0("cv_below", sum(cfc$fkl48_below_fkl47)); n0("cv_missing", sum(cfc$fkl48_missing_where_fkl47)); n0("cv_claims", sum(cfc$msk_claims))
STOP_IF(N$cv_missing$value == 0, "the verified amount is now missing where the claimed amount is present")

## ---- RQ8: inequality ------------------------------------------------------------------------------------------------------------------------------------
sga <- E$eng_ses_gradient; sar <- E$eng_ses_gradient_arth; oas <- E$x_arth_by_segment_oa; oai <- E$x_arth_by_island_oa; ma <- E$x_model_arthroplasty; ccv <- E$x_concentration_curve_arth; gps <- E$eng_genpop_seg
sgv <- function(s) sga$rate_per1000[sga$segmen == s]; sav <- function(s) sar$rate_per100k[sar$segmen == s]
d1("sv_ppu", sgv("Formal-sector worker"), 1); d1("sv_pbpu", sgv("Self-paying informal"), 1); d1("sv_nw", sgv("Non-worker"), 1); d1("sv_apbn", sgv("Nationally subsidised"), 1); d1("sv_apbd", sgv("Regionally subsidised"), 1)
d1("sv_ratio", max(sga$rate_per1000) / min(sga$rate_per1000), 1); d1("sv_apbd_rel", sgv("Regionally subsidised") / sgv("Formal-sector worker"), 2)
STOP_IF(sga$segmen[which.max(sga$rate_per1000)] == "Formal-sector worker" && sga$segmen[which.min(sga$rate_per1000)] == "Regionally subsidised", "the best-served and least-served segments changed")
d1("sa_pbpu", sav("Self-paying informal"), 1); d1("sa_nw", sav("Non-worker"), 1); d1("sa_ppu", sav("Formal-sector worker"), 1); d1("sa_apbd", sav("Regionally subsidised"), 1); d1("sa_apbn", sav("Nationally subsidised"), 1)
d1("sa_ratio", max(sar$rate_per100k) / min(sar$rate_per100k), 1); d1("sa_apbd_rel", sav("Regionally subsidised") / sav("Formal-sector worker"), 2); d1("sa_apbn_rel", sav("Nationally subsidised") / sav("Formal-sector worker"), 2)
STOP_IF(sar$segmen[which.max(sar$rate_per100k)] == "Self-paying informal" && sar$segmen[which.min(sar$rate_per100k)] == "Nationally subsidised", "the segments with the highest and lowest joint replacement rates changed")
n0("oa_seg_n", sum(oas$n)); n0("oa_seg_op", sum(oas$operated)); p1("oa_seg_pct", 100 * sum(oas$operated) / sum(oas$n), 2)
og <- function(s) oas$pct[!is.na(oas$seg_lab) & oas$seg_lab == s]
p1("oa_pbpu", og("Self-paying informal"), 2); p1("oa_nw", og("Non-worker"), 2); p1("oa_ppu", og("Formal-sector worker"), 2); p1("oa_apbd", og("Regionally subsidised"), 2); p1("oa_apbn", og("Nationally subsidised"), 2)
d1("oa_or", or_("seg_labPBPU (Mandiri)", "or", ma), 2); d1("oa_or_lo", or_("seg_labPBPU (Mandiri)", "lo", ma), 2); d1("oa_or_hi", or_("seg_labPBPU (Mandiri)", "hi", ma), 2)
segterms <- c("seg_labBukan Pekerja", "seg_labPBI APBD", "seg_labPPU")
STOP_IF(all(vapply(segterms, function(t) or_(t, "lo", ma) < 1 & or_(t, "hi", ma) > 1, TRUE)), "another segment now differs from the nationally subsidised segment")
## rule of 10: Maluku and Papua record fewer than 10 operated patients among the knee and hip osteoarthritis patients,
## so the island comparison pools them with Sulawesi (text and Table 83); the 218 operated patients are printed elsewhere
local({
  d <- E$x_arth_by_island_oa; i <- d$island %in% c("Sulawesi", "Maluku and Papua")
  p <- d[which(i)[1], , drop = FALSE]; p$island <- "Sulawesi, Maluku and Papua"
  p$n <- sum(d$n[i]); p$operated <- sum(d$operated[i]); p$pct <- round(100 * p$operated / p$n, 2)
  E$x_arth_by_island_oa <<- rbind(d[!i, , drop = FALSE], p)
})
oai <- E$x_arth_by_island_oa
if (any(oai$operated > 0 & oai$operated < 10 & oai$island != "Unknown")) stop("an island group of Table 83 holds fewer than 10 operated patients: pool it", call. = FALSE)
oi <- function(i) oai$pct[oai$island == i]
p1("oi_bali", oi("Bali and Nusa Tenggara"), 1); p1("oi_java", oi("Java"), 1); p1("oi_suma", oi("Sumatra"), 1); p1("oi_smp", oi("Sulawesi, Maluku and Papua"), 1)
d1("or_oa_suma", or_("islandSumatera", "or", ma), 2)
STOP_IF(all(ma$hi[grepl("^island", ma$term) & ma$term != "islandSumatera" & is.finite(ma$hi) & ma$term != "islandTidak diketahui"] > 1), "another island term now excludes one")
ci <- setNames(cix$concentration_index, cix$indicator)
for (k in names(ci)) hu(paste0("ci_", c("Any joint replacement" = "arth", "Any advanced imaging" = "img", "Any inpatient admission" = "inp", "Spending per patient" = "cost", "Care in two or more years" = "multi")[[k]]), ci[[k]], 3)
STOP_IF(all(ci > 0) && identical(names(sort(ci, decreasing = TRUE)), c("Any advanced imaging", "Spending per patient", "Any joint replacement", "Any inpatient admission", "Care in two or more years")), "the order of the concentration indices changed or one index is no longer positive")
cu <- setNames(ccv$cum_arth * 100, ccv$seg_lab); cpp <- setNames(ccv$cum_pop * 100, ccv$seg_lab)
p1("cu_apbn", cu[["Nationally subsidised"]]); p1("cu_apbd", cu[["Regionally subsidised"]]); p1("cu_nw", cu[["Non-worker"]]); p1("cu_pbpu", cu[["Self-paying informal"]])
p1("cp_apbn", cpp[["Nationally subsidised"]]); p1("cp_apbd", cpp[["Regionally subsidised"]]); p1("cp_nw", cpp[["Non-worker"]]); p1("cp_pbpu", cpp[["Self-paying informal"]])
STOP_IF(cu[["Nationally subsidised"]] < cpp[["Nationally subsidised"]] && cu[["Regionally subsidised"]] < cpp[["Regionally subsidised"]] && cu[["Non-worker"]] < cpp[["Non-worker"]] && cu[["Self-paying informal"]] > cpp[["Self-paying informal"]], "the concentration curve no longer sits below the diagonal until the self-paying informal segment")
p1("gm_sub", 100 * sum(gps$wt[gps$seg %in% c(2, 3)]) / sum(gps$wt), 1)

## ---- Discussion: comparison with the community survey (different denominators, so an order of magnitude only) ----------------------------------------------
oa_pat <- E$eng_strata_patient$weighted[E$eng_strata_patient$grp == G$oa_kh]
n0("oa_per100k", 1e5 * oa_pat / t1n$wt[t1n$kolom == "GeneralPop"]); n0("copcord_per100k", 15000)
p1("oa_vs_copcord", 100 * (1e5 * oa_pat / t1n$wt[t1n$kolom == "GeneralPop"]) / 15000, 1)

## membership segment not recorded (patients with no segment in the engine's patient table; they appear as their own rows)
n0("seg_na_lbp", sum(isg$n[is.na(isg$seg_lab) | isg$seg_lab == "Not recorded"])); p1("seg_na_lbp_pct", 100 * sum(isg$n[is.na(isg$seg_lab) | isg$seg_lab == "Not recorded"]) / sum(isg$n), 1)
n0("seg_na_oa", sum(oas$n[is.na(oas$seg_lab) | oas$seg_lab == "Not recorded"])); p1("seg_na_oa_pct", 100 * sum(oas$n[is.na(oas$seg_lab) | oas$seg_lab == "Not recorded"]) / sum(oas$n), 1)
