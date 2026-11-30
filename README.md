# Musculoskeletal Care Under Indonesia’s National Health Insurance

ARC Working Paper No. 29, version 1 (29 November 2026). ARC Research Center, Non-Communicable Diseases. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/29/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-029-musculoskeletal-jkn/releases/tag/v1) (ARC-WP-029-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Musculoskeletal conditions are the largest group of conditions that would benefit from rehabilitation worldwide, and low back pain affected an estimated 619 million people in 2020 (Cieza et al., 2020; Ferreira et al., 2023). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), covers most of the Indonesian population. Little is known from JKN claims about how many people the scheme serves for musculoskeletal disease, at which level of care, how much joint replacement, spinal surgery and imaging reaches patients, what care costs or whether access is equal between members. The analysis describes musculoskeletal care in JKN claims from 2015 to 2024. Eight questions covered the size and trend of the served population, profile and geography, pathway, operations and imaging, continuity and outcomes, comorbidity, cost and inequality.

<details><summary>Abstract</summary>

Background. Musculoskeletal conditions are the largest group of conditions that would benefit from rehabilitation worldwide, and low back pain affected an estimated 619 million people in 2020 (Cieza et al., 2020; Ferreira et al., 2023). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), covers most of the Indonesian population. Little is known from JKN claims about how many people the scheme serves for musculoskeletal disease, at which level of care, how much joint replacement, spinal surgery and imaging reaches patients, what care costs or whether access is equal between members. The analysis describes musculoskeletal care in JKN claims from 2015 to 2024. Eight questions covered the size and trend of the served population, profile and geography, pathway, operations and imaging, continuity and outcomes, comorbidity, cost and inequality.

Methods. The analysis used the regular sample of the BPJS Kesehatan Sample Data, about one per cent of members, weighted for national projections. A patient was a member with at least one primary-care or hospital claim carrying an ICD-10 code of M05 to M08, M10 to M19, M45, M47, M48, M50 to M54, M70 to M79 or M80 and M81. The cohort included 435,510 patients among 2,590,751 members. Measures covered people served per 100,000 members, the level of care reached, joint replacement, spinal surgery, advanced imaging for low back pain, continuity of care, comorbidity among 121,308 patients with a hospital claim, spending on the verified amount, and inequality between membership segments, assessed with rates, logistic models and the concentration index. An anchor gate compared the sample with 66 published values. The descriptive analysis reads the exhibits against seven hypotheses in the framework.

Findings. The projected number of people served rose from 3.20 million in 2015 to 11.03 million in 2024, and the served rate rose from 1,662 to 3,650 per 100,000 members. Of the patients, 74.4% were seen in primary care only, 16.8% at both levels and 8.9% at referral level only. Joint replacement and spinal surgery reached 2.3 patients per thousand. No joint replacement was recorded as a day case, and 4.7% of patients with back pain were imaged by MRI or CT within 42 days of the first diagnosis. Spending on the verified amount rose from IDR 1,201.8 billion in 2015 to IDR 7,699.0 billion in 2024. Back and spine disorders represented 65.1% of spending while accounting for 21.9% of patients. The top ten per cent of patients accounted for 59.9% of spending. The served rate differed 2.3-fold between the highest and the lowest membership segment, and the joint replacement rate differed 13.4-fold. Among patients with knee and hip osteoarthritis, the odds of an operation were 2.96 times higher in the self-paying informal segment than in the nationally subsidised segment. All five concentration indices were positive, from 0.036 for care in a second year to 0.284 for advanced imaging.

Interpretation. JKN claims show a rapidly growing number of people served for musculoskeletal disease, most people are seen in primary care only, and access to operations and imaging is concentrated among better-off members. The served rate is a floor under the disease, because people who do not seek care or whose diagnosis is not coded are absent. More patients and more contacts per patient explain almost all spending growth, with little from the price of a contact. Continuity is low for gout and inflammatory arthritis. The claims hold no record of medicines, so the claims cannot say whether patients who stop appearing in the records are treated elsewhere. The gradient between membership segments persists among patients with the same recorded diagnosis, and the claims do not identify the mechanism. The projected levels are estimates scaled from the sample. Monitoring the share of back pain patients imaged early, the joint replacement rate by province and segment, the primary-care link of referral claims, the continuity of gout and inflammatory arthritis patients and the concentration of spending would draw on existing claims data.

Keywords: musculoskeletal disease; low back pain; osteoarthritis; joint replacement; national health insurance; claims data; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_musculoskeletal_EN.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R`, `paper/py` point to the code it runs. |
| `code/` | The analysis code (24 scripts in R, Python, with the style files of the render; 30 files in all). |
| `outputs/` | 8 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 219 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `bit64`, `data.table`, `dplyr`, `ggplot2`, `ggrepel`, `gt`, `jsonlite`, `knitr`, `lubridate`, `readr`, `scales`, `sf`, `tibble`, `tidyr`, `writexl`); Python 3 with the modules the scripts import (`IPython`, `cycler`, `matplotlib`, `matplotlib_inline`, `numpy`, `pandas`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`, `code/R/sql_engine/01_engine_musculoskeletal.R`, `code/R/sql_engine/02_extras_musculoskeletal.R`, `code/R/sql_engine/03_anchor_gate_musculoskeletal.R`.
5. The render reads intermediate files written by the analysis steps (`musculoskeletal_jkn_aggregates.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render report_musculoskeletal_EN.qmd`. The header comment of `report_musculoskeletal_EN.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`, `paper/py`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/29/ and update the suppression first.

## Disclosure control in the code

No count of people, claims, episodes or deaths under 10 may reach the paper, and the code enforces the rule each time
the paper is rendered, not only in this version:

- `code/R/sdc.R` is sourced by the number register: a registered count of 1 to 9 prints as "fewer than 10" in the text
  (numbers that are not counts of people, such as medians of days or numbers of checks, are listed in `SDC_KEEP`), and
  `sdc_fold()` folds the categories of a bar chart that hold fewer than 10 into a larger category;
- `paper/disclosure/gate.py` runs after every render (post-render step in `paper/_quarto.yml`). In every table it
  writes a count under 10 as `<10`, a value computed from it as `n<10`, and a further cell as `withheld` where a total
  or another printed number would reveal the hidden count by subtraction; it then stops the render with an error when a
  count under 10 is still written in the text or in a figure label. The phrases it accepts (proportions, category labels,
  definitions) are listed in `paper/disclosure/allow.json`;
- `.github/workflows/disclosure.yml` runs the same gate on every push and pull request (`gate.py --tree .`).

The gate needs Python 3 with `beautifulsoup4` (`pip install -r paper/disclosure/requirements.txt`).

## Disclosure check of the tables

Every table of the analysis was checked before it entered `outputs/`, and anything the check could not verify was left out. A table is kept only when it holds aggregates, with no row-level or person-level column; when every row that carries a number also carries the raw number of people it describes and that number is 10 or more; when every count cell is 10 or more; when no share implies a group of fewer than 10 people; and when no cell can be recovered by subtracting it from a total or from another published number of the paper or of another table.

<details><summary>Tables in outputs/ (8)</summary>

- `outputs/eng_prev_year_total.csv`
- `outputs/tables/framework_fig1.csv`
- `outputs/tables/tbl_blind.csv`
- `outputs/tables/tbl_retention.csv`
- `outputs/tables/tbl_software.csv`
- `outputs/tables/tbl_vars.csv`
- `outputs/x_served_rate_year.csv`
- `outputs/x_visits_by_subgroup.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (219)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `geo/provinces.csv`
- `_numbers.csv`
- `cost_claimed_vs_verified.csv`
- `cost_field_coverage.csv`
- `eng_arth_cost_per_ep.csv`
- `eng_arth_incidence.csv`
- `eng_arth_los.csv`
- `eng_arth_rate_prov.csv`
- `eng_arth_site.csv`
- `eng_arth_vol_year.csv`
- `eng_cbg_top.csv`
- `eng_cfr_inp.csv`
- `eng_cohort_flow.csv`
- `eng_comorbid.csv`
- `eng_comorbid_count.csv`
- `eng_cost_setting.csv`
- `eng_cost_year.csv`
- `eng_coverage.csv`
- `eng_daycase_year.csv`
- `eng_district_prev.csv`
- `eng_dx_to_arth.csv`
- `eng_emergency_year.csv`
- `eng_excluded_codes.csv`
- `eng_fktp_dx.csv`
- `eng_fktp_year.csv`
- `eng_genpop_dist.csv`
- `eng_genpop_prov.csv`
- `eng_genpop_seg.csv`
- `eng_geo_island.csv`
- `eng_geo_prov.csv`
- `eng_gout_continuity.csv`
- `eng_grp_year.csv`
- `eng_img_year.csv`
- `eng_implant_complic.csv`
- `eng_incidence.csv`
- `eng_lbp_imaging.csv`
- `eng_los.csv`
- `eng_los_class.csv`
- `eng_mf_geo.csv`
- `eng_mf_geo_prov.csv`
- `eng_mort_inhosp.csv`
- `eng_mort_pstv18.csv`
- `eng_ownership.csv`
- `eng_pareto.csv`
- `eng_prev_year.csv`
- `eng_ra_continuity.csv`
- `eng_referral_geo.csv`
- `eng_referral_rate_year.csv`
- `eng_referrer_type.csv`
- `eng_repr_index.csv`
- `eng_retention.csv`
- `eng_served_rate_island.csv`
- `eng_served_rate_prov.csv`
- `eng_ses_gradient.csv`
- `eng_ses_gradient_arth.csv`
- `eng_setting_split.csv`
- `eng_spine_vol_year.csv`
- `eng_stable_prev.csv`
- `eng_strata_patient.csv`
- `eng_surg_cost_year.csv`
- `eng_table1.csv`
- `eng_table1_n.csv`
- `eng_util_year.csv`
- `eng_visit_gap.csv`
- `tables/ageprofile_fig1.csv`
- `tables/agerate_fig1.csv`
- `tables/agerate_fig2.csv`
- `tables/arth-map_fig1.csv`
- `tables/arthmodel_fig1.csv`
- `tables/band_fig1.csv`
- `tables/band_fig2.csv`
- `tables/carelevel_fig1.csv`
- `tables/cccurve_fig1.csv`
- `tables/ci_fig1.csv`
- `tables/cohort_fig1.csv`
- `tables/cohort_fig2.csv`
- `tables/comorbcount_fig1.csv`
- `tables/comorbcount_fig2.csv`
- `tables/comorbid_fig1.csv`
- `tables/cost-claimed_fig1.csv`
- `tables/cost-setting_fig1.csv`
- `tables/cost-setting_fig2.csv`
- `tables/cost-year_fig1.csv`
- `tables/costgrp_fig1.csv`
- `tables/coverage_fig1.csv`
- `tables/decomp_fig1.csv`
- `tables/deff_fig1.csv`
- `tables/emerg_fig1.csv`
- `tables/fktpdx_fig1.csv`
- `tables/fktpyear_fig1.csv`
- `tables/grpyear_fig1.csv`
- `tables/imgmodel_fig1.csv`
- `tables/imgyear_fig1.csv`
- `tables/incidence_fig1.csv`
- `tables/island_fig1.csv`
- `tables/los-class_fig1.csv`
- `tables/los-class_fig2.csv`
- `tables/mfprov_fig1.csv`
- `tables/mort_fig1.csv`
- `tables/pareto_fig1.csv`
- `tables/prev-year_fig1.csv`
- `tables/prov-map_fig1.csv`
- `tables/prov-scatter_fig1.csv`
- `tables/pyramid_fig1.csv`
- `tables/referrer_fig1.csv`
- `tables/referrer_fig2.csv`
- `tables/refrate_fig1.csv`
- `tables/refrate_fig2.csv`
- `tables/repr_fig1.csv`
- `tables/retention_fig1.csv`
- `tables/seg_fig1.csv`
- `tables/seg_fig2.csv`
- `tables/stable_fig1.csv`
- `tables/strata_fig1.csv`
- `tables/surgvol_fig1.csv`
- `tables/tbl_ageprofile.csv`
- `tables/tbl_agerate.csv`
- `tables/tbl_agesex.csv`
- `tables/tbl_artefacts.csv`
- `tables/tbl_arthcost.csv`
- `tables/tbl_arthisland.csv`
- `tables/tbl_arthlos.csv`
- `tables/tbl_arthmodel.csv`
- `tables/tbl_arthoa.csv`
- `tables/tbl_arthprov.csv`
- `tables/tbl_band.csv`
- `tables/tbl_carelevel.csv`
- `tables/tbl_cbg.csv`
- `tables/tbl_cccurve.csv`
- `tables/tbl_cfr.csv`
- `tables/tbl_ci.csv`
- `tables/tbl_comorb.csv`
- `tables/tbl_comorbcount.csv`
- `tables/tbl_costgrp.csv`
- `tables/tbl_costsetting.csv`
- `tables/tbl_costyear.csv`
- `tables/tbl_coverage.csv`
- `tables/tbl_daycase.csv`
- `tables/tbl_decomp.csv`
- `tables/tbl_deff.csv`
- `tables/tbl_district.csv`
- `tables/tbl_dxarth.csv`
- `tables/tbl_emerg.csv`
- `tables/tbl_excluded.csv`
- `tables/tbl_fktpdx.csv`
- `tables/tbl_fktpyear.csv`
- `tables/tbl_flow.csv`
- `tables/tbl_fmratio.csv`
- `tables/tbl_gap.csv`
- `tables/tbl_gout.csv`
- `tables/tbl_grpyear.csv`
- `tables/tbl_h0_claimed_verified.csv`
- `tables/tbl_heldout.csv`
- `tables/tbl_imgmodel.csv`
- `tables/tbl_imgseg.csv`
- `tables/tbl_imgyear.csv`
- `tables/tbl_implant.csv`
- `tables/tbl_inc.csv`
- `tables/tbl_inverse.csv`
- `tables/tbl_island.csv`
- `tables/tbl_islandprofile.csv`
- `tables/tbl_lbpimg.csv`
- `tables/tbl_losclass.csv`
- `tables/tbl_losgrp.csv`
- `tables/tbl_mfgeo.csv`
- `tables/tbl_mfprov.csv`
- `tables/tbl_mortmember.csv`
- `tables/tbl_mortyear.csv`
- `tables/tbl_ownership.csv`
- `tables/tbl_pareto.csv`
- `tables/tbl_path.csv`
- `tables/tbl_pathgrp.csv`
- `tables/tbl_prev.csv`
- `tables/tbl_provrate.csv`
- `tables/tbl_quality.csv`
- `tables/tbl_ra.csv`
- `tables/tbl_referrer.csv`
- `tables/tbl_refgeo.csv`
- `tables/tbl_refrate.csv`
- `tables/tbl_repr.csv`
- `tables/tbl_segarth.csv`
- `tables/tbl_segrate.csv`
- `tables/tbl_setting.csv`
- `tables/tbl_site.csv`
- `tables/tbl_stable.csv`
- `tables/tbl_strata.csv`
- `tables/tbl_surgcost.csv`
- `tables/tbl_surgvol.csv`
- `tables/tbl_table1.csv`
- `tables/tbl_table1n.csv`
- `tables/tbl_util.csv`
- `tables/tbl_visits.csv`
- `tables/tbl_visitsgrp.csv`
- `tables/util_fig1.csv`
- `tables/visits_fig1.csv`
- `x_age_by_subgroup.csv`
- `x_age_profile.csv`
- `x_age_sex.csv`
- `x_age_sex_ratio.csv`
- `x_arth_by_island_oa.csv`
- `x_arth_by_segment_oa.csv`
- `x_care_path.csv`
- `x_care_path_by_subgroup.csv`
- `x_concentration_curve_arth.csv`
- `x_concentration_index.csv`
- `x_cost_by_subgroup.csv`
- `x_cost_decomposition.csv`
- `x_design_effect.csv`
- `x_field_coverage_year.csv`
- `x_frame_by_edition.csv`
- `x_imaging_by_segment_lbp.csv`
- `x_island_profile.csv`
- `x_lorenz_cost.csv`
- `x_model_arthroplasty.csv`
- `x_model_imaging.csv`
- `x_province_profile.csv`
- `x_served_rate_by_age.csv`
- `x_specification_band.csv`
- `x_visits_per_patient.csv`

</details>

## How to cite

ARC Research Center, Non-Communicable Diseases (2026). *Musculoskeletal Care Under Indonesia’s National Health Insurance* (ARC Working Paper No. 29, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/29/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
