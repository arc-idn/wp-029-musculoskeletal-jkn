# Step 7. Figures of the paper, one function per figure. Each returns the ggplot that its chunk in the text prints; the title, the note and the
# source of each figure are written in its caption in the text. Reads the objects of R/03_load.R and R/06_numbers.R, the chart theme and the
# colours of R/04_house.R; every figure also writes the numbers it shows to outputs/tables/<figure>_fig<n>.csv. The axes are black lines on every
# chart (theme_arc). Province maps read geo/id_prov.topo.json and geo/provinces.csv.

# ---- small builders ----------------------------------------------------------------------------------------------------------------------------------------
# horizontal bars with the value written at the end of each bar; `lab` and `val` name the columns, `fill` is one colour or a column
hbar <- function(d, lab, val, fill = NAVY, xlab = NULL, digits = 1, expand = 0.16, order = TRUE, big = FALSE, suffix = "", lim = NULL) {
  d <- as.data.frame(d); d$.l <- if (order) reorder(d[[lab]], d[[val]]) else factor(d[[lab]], levels = rev(unique(d[[lab]])))
  d$.t <- paste0(formatC(d[[val]], format = "f", digits = digits, big.mark = ","), suffix)
  p <- ggplot(d, aes(x = .l, y = .data[[val]])) + geom_col(width = 0.62, fill = if (length(fill) == 1) fill else NULL) + coord_flip()
  if (length(fill) > 1) p <- ggplot(d, aes(x = .l, y = .data[[val]], fill = I(fill))) + geom_col(width = 0.62) + coord_flip()
  p + geom_text(aes(label = .t), hjust = -0.12, size = 3.3, colour = "#334155") +
    scale_y_continuous(expand = expansion(mult = c(0, expand)), labels = scales::comma, limits = lim) + labs(x = NULL, y = xlab) + th() }
vbar <- function(d, x, y, fill = NAVY, xlab = NULL, ylab = NULL, digits = 1, label = TRUE, width = 0.66, expand = 0.12, suffix = "") {
  d <- as.data.frame(d); d$.t <- paste0(formatC(d[[y]], format = "f", digits = digits, big.mark = ","), suffix)
  p <- ggplot(d, aes(x = .data[[x]], y = .data[[y]])) + geom_col(width = width, fill = if (length(fill) == 1) fill else NULL)
  if (length(fill) > 1) p <- ggplot(d, aes(x = .data[[x]], y = .data[[y]], fill = I(fill))) + geom_col(width = width)
  if (label) p <- p + geom_text(aes(label = .t), vjust = -0.4, size = 3.2, colour = "#334155")
  p + scale_y_continuous(expand = expansion(mult = c(0, expand)), labels = scales::comma) + labs(x = xlab, y = ylab) + th() }
yr_bars <- function(d, y, fill = NAVY, ylab = NULL, digits = 1, label = FALSE, br = 2015:2024) {
  d <- as.data.frame(d); p <- ggplot(d, aes(x = yr, y = .data[[y]])) + geom_col(width = 0.66, fill = if (length(fill) == 1) fill else NULL)
  if (length(fill) > 1) p <- ggplot(d, aes(x = yr, y = .data[[y]], fill = I(fill))) + geom_col(width = 0.66)
  if (label) p <- p + geom_text(aes(label = formatC(.data[[y]], format = "f", digits = digits, big.mark = ",")), vjust = -0.4, size = 3.1, colour = "#334155")
  p + yrx(br) + scale_y_continuous(expand = expansion(mult = c(0, 0.12)), labels = scales::comma) + labs(x = NULL, y = ylab) + th() }
lines_yr <- function(d, cols, labs, colours, ylab = NULL, br = 2015:2024, shapes = NULL) {
  long <- do.call(rbind, lapply(seq_along(cols), function(i) data.frame(yr = d$yr, v = d[[cols[i]]], k = labs[i])))
  long$k <- factor(long$k, levels = labs)
  ggplot(long, aes(x = yr, y = v, colour = k, group = k)) + geom_line(linewidth = 1.05) + geom_point(size = 2.2) +
    scale_colour_manual(values = setNames(colours, labs), name = NULL) + yrx(br) + scale_y_continuous(limits = c(0, NA), labels = scales::comma, expand = expansion(mult = c(0, 0.08))) + labs(x = NULL, y = ylab) + th() }
forest <- function(m, colour_rule = c("direction", "signif")) {
  colour_rule <- match.arg(colour_rule)
  m <- m[!m$term %in% c("(Intercept)", "seg_labMissing", "islandTidak diketahui"), ]; m$lab <- unname(TERM[m$term]); m <- m[order(m$or), ]; m$lab <- factor(m$lab, levels = m$lab)
  m$col <- if (colour_rule == "direction") ifelse(m$or > 1, GREEN, RED) else ifelse(m$lo > 1 | m$hi < 1, NAVY, LGREY)
  ggplot(m, aes(y = lab)) + geom_vline(xintercept = 1, colour = "#334155", linewidth = 0.5) +
    geom_linerange(aes(xmin = lo, xmax = hi), orientation = "y", colour = GREY, linewidth = 0.9) + geom_point(aes(x = or, colour = I(col)), size = 2.8) +
    scale_x_log10(breaks = c(0.1, 0.25, 0.5, 1, 2, 4, 8), labels = c("0.1", "0.25", "0.5", "1", "2", "4", "8")) + labs(x = "Odds ratio, log scale", y = NULL) + th(11) }

# ---- the map helper: province polygons from the vendored TopoJSON, joined to the data by the province code -----------------------------------------------
.geo <- local({ g <- NULL; function() { if (is.null(g)) { sh <- sf::st_read(file.path("geo", "id_prov.topo.json"), quiet = TRUE); key <- utils::read.csv(file.path("geo", "provinces.csv"))
    sh$prov <- key$gis_code[match(seq_len(nrow(sh)) - 1, key$topojson_idx)]; g <<- sh }; g } })
choropleth <- function(values, legend) {
  g <- .geo(); g$v <- values[match(g$prov, names(values))]; .fig_csv(data.frame(prov = g$prov, value = g$v)); sf::sf_use_s2(FALSE)
  ggplot2::ggplot(g) + ggplot2::geom_sf(ggplot2::aes(fill = v), colour = "white", linewidth = 0.15) +
    ggplot2::scale_fill_gradientn(colours = arc_palette("NCD", "seq"), na.value = "#e2e8f0", name = legend, labels = scales::comma,
                                  guide = ggplot2::guide_colourbar(barwidth = grid::unit(9, "lines"), barheight = grid::unit(0.6, "lines"))) +
    ggplot2::theme_void() + ggplot2::theme(legend.position = "bottom", legend.title = ggplot2::element_text(size = 10, vjust = 0.8), plot.background = ggplot2::element_rect(fill = "white", colour = NA)) }

# ---- Conceptual framework: no data ----------------------------------------------------------------------------------------------------------------------
# the pathway of a person with a musculoskeletal problem in JKN and what claims record at each step; reads nothing; writes outputs/tables/framework_fig1.csv.
f_framework <- function() {
  wrap <- function(x, w = 17) vapply(x, function(s) paste(strwrap(s, w), collapse = "\n"), "")
  step <- c("Musculoskeletal problem in the community", "Contact with primary care (FKTP)", "Referral to a hospital (FKRTL)", "Hospital care: clinic, imaging, admission, operation", "Care over the years")
  seen <- c("Not recorded: only the person who reaches a covered service appears", "Diagnosis code; capitation, so no fee per contact",
            "Referral link and type of the referring facility", "Diagnoses, case-mix group (operation, imaging), stay and verified amount", "Years with a claim, deaths in hospital, cost")
  hyp  <- c("H1", "H2, H3", "H3, H4", "H4, H5, H7", "H6, H7")
  xmin <- 1 + (0:4) * 19.8; w <- 17.8
  top  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 46, y1 = 66, lab = wrap(step), tag = hyp)
  mid  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 18, y1 = 38, lab = wrap(seen))
  out  <- data.frame(x0 = 1, x1 = 99, y0 = 3, y1 = 12,
    lab = "Outside claims: people who do not seek care, care paid out of pocket, medicines dispensed, pain and function scores, radiographic grade, informal and traditional care, deaths outside hospital")
  addXL("framework_fig1", rbind(data.frame(row = "pathway", label = step), data.frame(row = "recorded in claims", label = seen), data.frame(row = "outside claims", label = out$lab)))
  sz <- 3.5
  ggplot2::ggplot() +
    ggplot2::geom_rect(data = top, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = 69.5, label = tag), size = sz, fontface = "bold", colour = ARC_INK) +
    ggplot2::geom_segment(data = top[-5, ], ggplot2::aes(x = x1, xend = x1 + 2, y = 56, yend = 56), colour = "black", linewidth = 0.5, arrow = grid::arrow(length = grid::unit(2.2, "mm"), type = "closed")) +
    ggplot2::geom_segment(data = top, ggplot2::aes(x = (x0 + x1) / 2, xend = (x0 + x1) / 2, y = y0, yend = 38), colour = "black", linewidth = 0.4, linetype = "22") +
    ggplot2::geom_rect(data = mid, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = mid, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_rect(data = out, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5, linetype = "22") +
    ggplot2::geom_text(data = out, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = vapply(lab, function(s) paste(strwrap(s, 80), collapse = "\n"), "")), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::scale_x_continuous(limits = c(0, 100), expand = c(0, 0)) + ggplot2::scale_y_continuous(limits = c(0, 72), expand = c(0, 0)) +
    ggplot2::theme_void() + ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA), plot.margin = ggplot2::margin(4, 4, 4, 4)) }

# ---- Data -------------------------------------------------------------------------------------------------------------------------------------------------------
# the cohort by route; reads E$eng_cohort_flow
f_cohort <- function() { cf <- E$eng_cohort_flow
  d <- data.frame(lab = c("Member file", "Any referral claim", "Musculoskeletal diagnosis at referral level", "Musculoskeletal diagnosis in primary care", "Analytic cohort"),
                  n = c(cf$member_cohort, cf$any_fkrtl_claim, cf$msk_dx_pts, cf$fktp_msk_pts, cf$analytic_cohort))
  d$lab <- vapply(d$lab, function(s) paste(strwrap(s, 30), collapse = "\n"), ""); hbar(d, "lab", "n", fill = c(GREY, BLUE, NAVY, TEAL, AMBER), xlab = "People in the sample", digits = 0, order = TRUE, expand = 0.2) }
# the specification band; reads E$x_specification_band
f_band <- function() { b <- E$x_specification_band; b$ad <- grepl("adopted", b$specification); b$lab <- vapply(sub(" \\(adopted\\)", "", b$specification), function(s) paste(strwrap(s, 36), collapse = "\n"), "")
  b <- b[order(b$patients), ]; hbar(b, "lab", "patients", fill = ifelse(b$ad, NAVY, BLUE), xlab = "People identified at referral level", digits = 0, expand = 0.2) }
# field coverage by year; reads E$x_field_coverage_year
f_coverage <- function() lines_yr(E$x_field_coverage_year, c("pct_fkl15a", "pct_fkl16", "pct_fkl17a", "pct_sdx", "pct_cbg_numeric"),
  c("Entry diagnosis", "Admission diagnosis", "Primary diagnosis", "Secondary diagnosis", "Case-mix group numeric"), c(NAVY, TEAL, AMBER, GREEN, RED), "Per cent of claims populated") + scale_y_continuous(limits = c(0, 108), expand = c(0, 0)) + guides(colour = guide_legend(nrow = 2))
# the 66 published values and their reproductions; reads E$anchor_results
f_anchor <- function() { a <- E$anchor_results; a <- a[order(a$published_pct), ]; a$i <- seq_len(nrow(a))
  ggplot(a, aes(y = i)) + geom_segment(aes(x = published_pct, xend = reproduced_pct, yend = i), colour = LGREY, linewidth = 0.6) +
    geom_point(aes(x = published_pct, colour = "Published"), size = 1.8) + geom_point(aes(x = reproduced_pct, colour = "Reproduced"), size = 1.3) +
    scale_colour_manual(values = c(Published = NAVY, Reproduced = AMBER), name = NULL) + scale_x_continuous(trans = scales::pseudo_log_trans(sigma = 0.1), breaks = c(0, 1, 5, 20, 50, 100), labels = c("0", "1", "5", "20", "50", "100")) +
    scale_y_continuous(breaks = NULL) + labs(x = "Per cent, scaled", y = "One row per published value") + th() }
# the household design effect; reads E$x_design_effect
f_deff <- function() { d <- E$x_design_effect; d$lab <- d$indicator; d <- d[order(d$deff), ]; d$lab <- factor(d$lab, levels = d$lab)
  ggplot(d, aes(x = lab, y = deff)) + geom_col(width = 0.55, fill = TEAL) + geom_hline(yintercept = 1, colour = RED, linetype = "22") + coord_flip() +
    geom_text(aes(label = f(deff, 2)), hjust = -0.15, size = 3.3, colour = "#334155") + scale_y_continuous(limits = c(0, 1.2), expand = c(0, 0)) +
    labs(x = NULL, y = "Clustered variance divided by weight-only variance") + th() }

# ---- RQ1 ----------------------------------------------------------------------------------------------------------------------------------------------------------
# the served rate against a fixed and a moving membership base; reads E$x_served_rate_year
f_prev_year <- function() lines_yr(E$x_served_rate_year, c("rate_fixed_frame", "rate_moving_frame"), c("Fixed 2024 membership base", "Membership base of the year"), c(NAVY, AMBER), "People served per 100,000 members")
# first contacts; reads E$eng_incidence
f_incidence <- function() { d <- E$eng_incidence; d$m <- d$wt_new / 1e6; yr_bars(d, "m", BLUE, "Million first contacts, projected", 2, br = 2016:2024) }
# the stable cohort; reads E$eng_stable_prev
f_stable <- function() { d <- E$eng_stable_prev; d$m <- d$wt_pts / 1e6; ggplot(d, aes(x = yr, y = m)) + geom_line(colour = TEAL, linewidth = 1.1) + geom_point(colour = TEAL, size = 2.4) + yrx() +
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) + labs(x = NULL, y = "Million people, projected") + th() }
# the diagnostic composition; reads E$eng_strata_patient
f_strata <- function() { d <- E$eng_strata_patient; d$lab <- short_grp(d$grp); hbar(d, "lab", "pct_w", NAVY, "Per cent of the served population", 1) }
# the composition by year; reads E$eng_grp_year
f_grpyear <- function() { gy <- E$eng_grp_year; gy$g <- factor(short_grp(gy$grp), levels = unname(GSHORT[c("back", "oa_kh", "oa_other", "inflam", "gout", "osteop", "soft")]))
  gy <- aggregate(wt_pts ~ yr + g, gy, sum); gy$pct <- 100 * gy$wt_pts / ave(gy$wt_pts, gy$yr, FUN = sum)
  ggplot(gy, aes(x = yr, y = pct, fill = g)) + geom_col(width = 0.72) + scale_fill_manual(values = setNames(COLS7, levels(gy$g)), name = NULL) + yrx() +
    scale_y_continuous(expand = c(0, 0), limits = c(0, 100)) + guides(fill = guide_legend(nrow = 4)) + labs(x = NULL, y = "Per cent of the served population") + th(11) }

# ---- RQ2 ----------------------------------------------------------------------------------------------------------------------------------------------------------
# representation against the insured population; reads E$eng_repr_index
f_repr <- function() { d <- E$eng_repr_index; d$lab <- paste0(d$level); d <- d[order(d$repr), ]; d$lab <- factor(d$lab, levels = unique(d$lab)); d$col <- ifelse(d$repr < 0.8, RED, ifelse(d$repr > 1.2, GREEN, GREY))
  ggplot(d, aes(y = lab)) + geom_vline(xintercept = 1, colour = "#334155") + geom_segment(aes(x = 1, xend = repr, yend = lab), colour = LGREY, linewidth = 0.6) + geom_point(aes(x = repr, colour = I(col)), size = 2.8) +
    scale_x_continuous(limits = c(0, 2.1), expand = c(0, 0)) + labs(x = "Served share divided by membership share", y = NULL) + th(11) }
# the age and sex structure; reads E$x_age_sex
f_pyramid <- function() { d <- E$x_age_sex; d$v <- ifelse(d$sex_lab == "Male", -d$wt_pts, d$wt_pts) / 1e6; d$age_band <- factor(d$age_band, levels = unique(d$age_band))
  ggplot(d, aes(x = age_band, y = v, fill = sex_lab)) + geom_col(width = 0.7) + coord_flip() + geom_hline(yintercept = 0, colour = "#334155") +
    scale_fill_manual(values = c(Male = BLUE, Female = AMBER), name = NULL) + scale_y_continuous(labels = function(x) f(abs(x), 1)) + labs(x = NULL, y = "Million people served") + th() }
# the served rate by age; reads E$x_served_rate_by_age
f_agerate <- function() { d <- E$x_served_rate_by_age; d$band4 <- factor(d$band4, levels = c("<18", "18-39", "40-59", ">=60")); d <- d[order(d$band4), ]
  vbar(d, "band4", "rate_per100k", c(LGREY, BLUE, NAVY, AMBER), "Age band", "People served per 100,000 members", 0) }
# care intensity by age: admitted share (bars) and spending per patient (line, right axis); reads E$x_age_profile
f_ageprofile <- function() { d <- E$x_age_profile; k <- max(d$pct_inp) / max(d$cost_per_pt_juta)
  ggplot(d, aes(x = age_band)) + geom_col(aes(y = pct_inp, fill = "Admitted, per cent"), width = 0.6) +
    geom_line(aes(y = cost_per_pt_juta * k, colour = "Spending per patient, million rupiah", group = 1), linewidth = 1.1) + geom_point(aes(y = cost_per_pt_juta * k, colour = "Spending per patient, million rupiah"), size = 2.4) +
    scale_fill_manual(values = c("Admitted, per cent" = NAVY), name = NULL) + scale_colour_manual(values = c("Spending per patient, million rupiah" = AMBER), name = NULL) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.12)), sec.axis = sec_axis(~ . / k, name = "Spending per patient, million rupiah")) +
    labs(x = "Age band", y = "Per cent of served patients admitted") + th() + theme(axis.line.y.right = element_line(colour = "black", linewidth = 0.35), axis.ticks.y.right = element_line(colour = "black")) }
# the served rate by island group; reads E$eng_served_rate_island
f_island <- function() { d <- E$eng_served_rate_island; d <- d[d$island != "Unknown", ]; hbar(d, "island", "rate_per100k", NAVY, "People served per 100,000 members", 0) }
# the served rate by province, mapped; reads E$x_province_profile and geo/
f_prov_map <- function() { p <- E$x_province_profile; p <- p[p$prov != 99, ]; choropleth(setNames(p$rate_per100k, p$prov), "People served per 100,000 members") }
# joint replacement against the served rate across provinces; reads E$x_province_profile
f_prov_scatter <- function() { p <- E$x_province_profile; p <- p[!is.na(p$arth_per100k) & p$prov != 99, ]; p$lab <- ifelse(p$arth_per100k > 20 | p$rate_per100k > 15000 | p$arth_per100k < 1, p$prov_name, NA)
  ggplot(p, aes(x = rate_per100k, y = arth_per100k, colour = island)) + geom_point(size = 2.6, alpha = 0.9) + ggrepel::geom_text_repel(aes(label = lab), size = 2.9, colour = "#334155", na.rm = TRUE, max.overlaps = 30, min.segment.length = 0.2, seed = 3) +
    scale_colour_manual(values = setNames(COLS7[1:length(unique(p$island))], sort(unique(p$island))), name = NULL) + scale_x_continuous(labels = scales::comma, limits = c(0, NA)) + scale_y_continuous(limits = c(0, NA)) +
    guides(colour = guide_legend(nrow = 2)) + labs(x = "People served per 100,000 members", y = "Joint replacements per 100,000 members") + th(11) }
# joint replacement by province, mapped; reads E$eng_arth_rate_prov and geo/
f_arth_map <- function() { a <- E$eng_arth_rate_prov; a <- a[!is.na(a$rate_per100k), ]; choropleth(setNames(a$rate_per100k, a$prov), "Joint replacements per 100,000 members") }

# ---- RQ3 ----------------------------------------------------------------------------------------------------------------------------------------------------------
# the level of care reached; reads E$eng_coverage
f_carelevel <- function() { d <- E$eng_coverage; d$lab <- factor(d$grpc, levels = rev(d$grpc)); d$t <- paste0(vapply(as.character(d$grpc), function(s) paste(strwrap(s, 16), collapse = "\n"), ""), "\n", f(d$pct, 1), "%")
  d$x <- cumsum(d$pct) - d$pct / 2
  ggplot(d, aes(x = 1, y = pct, fill = lab)) + geom_col(width = 0.5, colour = "white") + geom_text(aes(y = x, label = t), colour = "white", size = 3.3, fontface = "bold", lineheight = 0.95) + coord_flip() +
    scale_fill_manual(values = c("Primary care only" = TEAL, "Both primary and referral care" = NAVY, "Referral care only" = AMBER), guide = "none") +
    scale_y_continuous(expand = c(0, 0)) + scale_x_continuous(breaks = NULL, expand = c(0.4, 0.4)) + labs(x = NULL, y = "Per cent of the served population") + th() }
# the primary-care mix; reads E$eng_fktp_dx
f_fktpdx <- function() { d <- E$eng_fktp_dx; d$lab <- short_grp(d$grp); d$share <- 100 * d$wt / sum(d$wt); hbar(d, "lab", "share", TEAL, "Per cent of projected primary-care contacts", 1) }
# primary-care contacts by year; reads E$eng_fktp_year
f_fktpyear <- function() { d <- E$eng_fktp_year; d$m <- d$wt / 1e6; yr_bars(d, "m", TEAL, "Million contacts, projected", 1) }
# contacts per patient in ten years; reads E$x_visits_per_patient
f_visits <- function() { d <- E$x_visits_per_patient; d$vb <- factor(d$vb, levels = d$vb); vbar(d, "vb", "pct", NAVY, "Musculoskeletal contacts in ten years", "Per cent of the served population", 1) }
# contacts by level of care and year; reads E$eng_util_year
f_util <- function() { w <- tidyr::pivot_wider(E$eng_util_year[, c("yr", "level", "wt_visits")], names_from = level, values_from = wt_visits); w <- as.data.frame(w[order(w$yr), ]); for (cn in names(w)[-1]) w[[cn]] <- w[[cn]] / 1e6
  lines_yr(w, c("Primary care", "Referral outpatient", "Referral inpatient"), c("Primary care", "Referral outpatient", "Referral inpatient"), c(TEAL, NAVY, AMBER), "Million contacts, projected") }
# the mean stay by hospital class; reads E$eng_los_class
f_los_class <- function() { d <- E$eng_los_class; d$kelas_rs <- factor(d$kelas_rs, levels = c("Class D", "Class C", "Class B", "Class A", "Specialist or other")); d <- d[order(d$kelas_rs), ]
  vbar(d, "kelas_rs", "mean_los", c(LGREY, BLUE, NAVY, AMBER, RED), "Hospital class", "Mean length of stay, days", 1) }
# the share of referral claims linked to a primary-care visit; reads E$eng_referral_rate_year
f_refrate <- function() { d <- E$eng_referral_rate_year; yr_bars(d, "pct_via_fktp", ifelse(d$yr <= 2017, LGREY, NAVY), "Per cent of referral claims linked", 1, label = TRUE) + scale_y_continuous(limits = c(0, 100), expand = c(0, 0)) }
# who refers; reads E$eng_referrer_type
f_referrer <- function() { d <- aggregate(pct ~ perujuk, E$eng_referrer_type, sum); d <- d[d$pct > 0, ]; hbar(d, "perujuk", "pct", ifelse(d$pct > 15, NAVY, LGREY), "Per cent of referral claims", 1) }
# emergency entry; reads E$eng_emergency_year
f_emerg <- function() { d <- E$eng_emergency_year; ggplot(d, aes(x = yr, y = pct_igd)) + geom_line(colour = RED, linewidth = 1.1) + geom_point(colour = RED, size = 2.4) + yrx() +
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.12))) + labs(x = NULL, y = "Emergency entry, per cent of referral claims") + th() }
# registration in the home district by province; reads E$eng_mf_geo_prov, E$eng_geo_prov
f_mfprov <- function() { m <- merge(E$eng_mf_geo_prov, unique(E$eng_geo_prov[!is.na(E$eng_geo_prov$prov), c("prov", "prov_name")]), by = "prov"); m <- m[order(m$pct_same_kab), ]
  m$prov_name <- factor(m$prov_name, levels = m$prov_name)
  ggplot(m, aes(x = prov_name, y = pct_same_kab)) + geom_col(width = 0.66, fill = BLUE) + coord_flip() + geom_hline(yintercept = E$eng_mf_geo$same_kab, colour = RED, linetype = "22") +
    scale_y_continuous(limits = c(0, 100), expand = c(0, 0)) + labs(x = NULL, y = "Per cent of members registered in their own district") + th(9.5) }

# ---- RQ4 ----------------------------------------------------------------------------------------------------------------------------------------------------------
# the two operations by year; reads E$eng_arth_vol_year, E$eng_spine_vol_year
f_surgvol <- function() { d <- merge(E$eng_arth_vol_year[, c("yr", "wt_episodes")], E$eng_spine_vol_year[, c("yr", "wt_episodes")], by = "yr", suffixes = c("_a", "_s")); d$a <- d$wt_episodes_a / 1e3; d$s <- d$wt_episodes_s / 1e3
  lines_yr(d, c("a", "s"), c("Joint replacement", "Spinal surgery"), c(NAVY, TEAL), "Thousand episodes, projected", br = 2017:2024) }
# advanced imaging claims by year; reads E$eng_img_year
f_imgyear <- function() { d <- E$eng_img_year; d <- d[!is.na(d$wt_img), ]; d$k <- d$wt_img / 1e3; yr_bars(d, "k", AMBER, "Thousand imaging claims, projected", 0, br = 2017:2024) }
# the odds of advanced imaging among back and spine patients; reads E$x_model_imaging
f_imgmodel <- function() forest(E$x_model_imaging, "direction")

# ---- RQ5 ----------------------------------------------------------------------------------------------------------------------------------------------------------
# continuity by diagnostic group; reads E$eng_retention
f_retention <- function() { d <- E$eng_retention; d$lab <- short_grp(d$grp); hbar(d, "lab", "pct_multiyr", TEAL, "Per cent seen in two or more calendar years", 1, lim = c(0, 100), expand = 0) }
# in-hospital deaths by year; reads E$eng_mort_inhosp
f_mort <- function() yr_bars(E$eng_mort_inhosp, "raw_deaths", RED, "In-hospital deaths, sample records", 0, label = TRUE)

# ---- RQ6 ----------------------------------------------------------------------------------------------------------------------------------------------------------
# comorbidity among patients with a hospital claim; reads E$eng_comorbid
f_comorbid <- function() { d <- E$eng_comorbid; d$lab <- sub(" \\(.*$", "", d$komorbid); hbar(d, "lab", "pct", NAVY, "Per cent of patients with a hospital claim", 1, expand = 0.2) }
# the count of conditions at once; reads E$eng_comorbid_count
f_comorbcount <- function() { d <- E$eng_comorbid_count; d$n_komorbid <- factor(d$n_komorbid, levels = d$n_komorbid); vbar(d, "n_komorbid", "pct", c(LGREY, BLUE, NAVY, AMBER), "Number of counted conditions", "Per cent of patients with a hospital claim", 1) }

# ---- RQ7 ----------------------------------------------------------------------------------------------------------------------------------------------------------
# spending by year; reads E$eng_cost_year
f_cost_year <- function() { d <- E$eng_cost_year; d$t <- d$total_bil_idr / 1e3; yr_bars(d, "t", NAVY, "Trillion rupiah, projected", 1, label = TRUE) }
# the decomposition of spending growth; reads E$x_cost_decomposition
f_decomp <- function() lines_yr(E$x_cost_decomposition, c("idx_total", "idx_patients", "idx_visits_pp", "idx_cost_pv"), c("Total spending", "People served", "Contacts per patient", "Cost per contact"), c(NAVY, TEAL, AMBER, RED), "Index, 2015 equals 100") + geom_hline(yintercept = 100, colour = GREY, linetype = "22")
# patients and spending by diagnostic group; reads E$eng_strata_patient, E$x_cost_by_subgroup
f_costgrp <- function() { d <- merge(E$x_cost_by_subgroup[, c("grp", "pct_of_spend")], E$eng_strata_patient[, c("grp", "pct_w")], by = "grp"); d$lab <- short_grp(d$grp)
  l <- rbind(data.frame(lab = d$lab, k = "Share of patients", v = d$pct_w), data.frame(lab = d$lab, k = "Share of spending", v = d$pct_of_spend))
  l$lab <- factor(l$lab, levels = d$lab[order(d$pct_of_spend)]); l$k <- factor(l$k, levels = c("Share of spending", "Share of patients"))
  ggplot(l, aes(x = lab, y = v, fill = k)) + geom_col(position = position_dodge(width = 0.75), width = 0.7) + coord_flip() + scale_fill_manual(values = c("Share of patients" = TEAL, "Share of spending" = NAVY), name = NULL, breaks = c("Share of patients", "Share of spending")) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.08))) + labs(x = NULL, y = "Per cent") + th() }
# the Lorenz curve of spending; reads E$x_lorenz_cost
f_pareto <- function() { d <- E$x_lorenz_cost; d$x <- d$pop_share * 100; d$y <- d$cost_share * 100
  ggplot(d, aes(x = x, y = y)) + geom_ribbon(aes(ymin = pmin(x, y), ymax = pmax(x, y)), fill = NAVY, alpha = 0.08) + geom_abline(slope = 1, intercept = 0, colour = GREY, linetype = "22") + geom_line(colour = NAVY, linewidth = 1.2) +
    scale_x_continuous(limits = c(0, 100), expand = c(0, 0)) + scale_y_continuous(limits = c(0, 100), expand = c(0, 0)) + labs(x = "Cumulative per cent of patients, lowest spending first", y = "Cumulative per cent of spending") + th() }
# spending and price of a claim by service category; reads E$eng_cost_setting (two panels side by side)
f_cost_setting <- function() { d <- E$eng_cost_setting; d$lab <- factor(d$kategori, levels = d$kategori); d$t <- d$total_bil_idr / 1e3; d$m <- d$mean_cost / 1e6
  base <- ggplot2::theme(axis.text.x = element_text(size = 8.5, lineheight = 0.9)); wl <- function(x) vapply(x, function(s) paste(strwrap(s, 11), collapse = "\n"), "")
  p1 <- ggplot(d, aes(x = lab, y = t)) + geom_col(width = 0.62, fill = NAVY) + scale_x_discrete(labels = wl) + scale_y_continuous(expand = expansion(mult = c(0, 0.12))) + labs(x = NULL, y = "Trillion rupiah, ten-year total", title = "Total spending") + th(11) + base
  p2 <- ggplot(d, aes(x = lab, y = m)) + geom_col(width = 0.62, fill = AMBER) + scale_x_discrete(labels = wl) + scale_y_continuous(expand = expansion(mult = c(0, 0.12))) + labs(x = NULL, y = "Million rupiah per claim", title = "Price of one claim") + th(11) + base
  p1 | p2 }
# claimed against verified spending (Appendix); reads E$cost_claimed_vs_verified
f_cost_claimed <- function() { d <- E$cost_claimed_vs_verified; d$gap <- 100 * (d$verified_bil_idr / d$claimed_bil_idr - 1); yr_bars(d, "gap", NAVY, "Verified minus claimed, per cent", 2, label = FALSE) + geom_hline(yintercept = 0, colour = "black") + scale_y_continuous(limits = c(-0.2, 0.02), expand = c(0, 0)) }

# ---- RQ8 ----------------------------------------------------------------------------------------------------------------------------------------------------------
# reaching care and reaching the operation by membership segment; reads E$eng_ses_gradient, E$eng_ses_gradient_arth (two panels side by side)
f_seg <- function() { a <- E$eng_ses_gradient; b <- E$eng_ses_gradient_arth; ord <- c("Regionally subsidised", "Nationally subsidised", "Non-worker", "Self-paying informal", "Formal-sector worker")
  a$seg <- factor(a$segmen, levels = ord); b$seg <- factor(b$segmen, levels = ord); cols <- c(RED, AMBER, GREY, TEAL, NAVY)
  base <- ggplot2::theme(axis.text.x = element_text(size = 8.5, lineheight = 0.9)); wl <- function(x) vapply(x, function(s) paste(strwrap(s, 11), collapse = "\n"), "")
  p1 <- ggplot(a, aes(x = seg, y = rate_per1000, fill = seg)) + geom_col(width = 0.62) + scale_fill_manual(values = setNames(cols, ord), guide = "none") + scale_x_discrete(labels = wl) + geom_text(aes(label = f(rate_per1000, 1)), vjust = -0.4, size = 3.1, colour = "#334155") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.12))) + labs(x = NULL, y = "Served per 1,000 members", title = "Reaching care") + th(11) + base
  p2 <- ggplot(b, aes(x = seg, y = rate_per100k, fill = seg)) + geom_col(width = 0.62) + scale_fill_manual(values = setNames(cols, ord), guide = "none") + scale_x_discrete(labels = wl) + geom_text(aes(label = f(rate_per100k, 1)), vjust = -0.4, size = 3.1, colour = "#334155") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.12))) + labs(x = NULL, y = "Joint replacements per 100,000", title = "Reaching the operation") + th(11) + base
  p1 | p2 }
# the odds of joint replacement among knee and hip osteoarthritis patients; reads E$x_model_arthroplasty
f_arthmodel <- function() forest(E$x_model_arthroplasty, "signif")
# concentration indices; reads E$x_concentration_index
f_ci <- function() { d <- E$x_concentration_index; d$col <- ifelse(d$concentration_index > 0.25, RED, AMBER); d <- d[order(d$concentration_index), ]; d$indicator <- factor(d$indicator, levels = d$indicator)
  ggplot(d, aes(x = indicator, y = concentration_index, fill = I(col))) + geom_col(width = 0.58) + coord_flip() + geom_text(aes(label = f(round(concentration_index + 1e-9, 3), 3)), hjust = -0.15, size = 3.3, colour = "#334155") +
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.18))) + labs(x = NULL, y = "Concentration index, positive means concentrated among the better off") + th() }
# the concentration curve for joint replacement; reads E$x_concentration_curve_arth
f_cccurve <- function() { d <- E$x_concentration_curve_arth; d$x <- d$cum_pop * 100; d$y <- d$cum_arth * 100; d0 <- rbind(data.frame(x = 0, y = 0, seg_lab = NA), d[, c("x", "y", "seg_lab")])
  ggplot(d0, aes(x = x, y = y)) + geom_ribbon(aes(ymin = pmin(x, y), ymax = pmax(x, y)), fill = RED, alpha = 0.08) + geom_abline(slope = 1, intercept = 0, colour = GREY, linetype = "22") + geom_line(colour = NAVY, linewidth = 1.2) + geom_point(colour = NAVY, size = 2.4) +
    ggrepel::geom_text_repel(aes(label = seg_lab), size = 3, colour = "#334155", nudge_x = 4, nudge_y = -5, na.rm = TRUE, seed = 2) +
    scale_x_continuous(limits = c(0, 100), expand = c(0, 0)) + scale_y_continuous(limits = c(0, 100), expand = c(0, 0)) + labs(x = "Cumulative per cent of served patients, poorest segment first", y = "Cumulative per cent of joint replacements") + th() }
