# Step 3. Loads the analysis objects. The 91 aggregate tables of the engine run of 5 September 2026 are frozen in data/frozen/engine_2026-09-05/ and
# the bundle of the same run stays in the analysis folder (musculoskeletal_jkn_aggregates.rds, another script of the folder reads it from there).
# R/10_effective_tables.R turns them into the tables the paper reads (outputs/*.csv): the frozen tables, four of them corrected, and, from the raw
# hospital claims in data/raw/, the comorbidity tables (checked against the engine's per-condition counts) and every cost table on the verified
# amount (FKL48), after the same code on the claimed amount (FKL47) has reproduced the frozen cost tables exactly. This step runs that script, reads
# every table into the list E and turns the Indonesian labels of the engine into English (labels only; grouping and weights are not touched).
# Reads musculoskeletal_jkn_aggregates.rds, data/frozen/, data/raw/, R/10_effective_tables.R and the scripts it sources; writes outputs/*.csv and
# outputs/basis.json.

## ---- the effective tables: written to outputs/ by R/10_effective_tables.R (stops if a parity check fails) ----------------------------------
E_SCALARS <- local({ source(file.path("R", "10_effective_tables.R"), local = TRUE); list(stable_n = as.numeric(A$stable_n)) })   # scalars of the bundle that no table carries
BASIS <- jsonlite::fromJSON(file.path(OUT_DIR, "basis.json"))
if (!identical(BASIS$route, "claims") || !identical(BASIS$cost_field, "FKL48")) stop("The effective tables were not built from the raw claims on the verified amount.")
N_HOSP <- BASIS$n_hosp                                   # patients with at least one hospital (FKRTL) claim: 121,308

## ---- list E: one element per table of outputs/ -----------------------------------------------------------------------------------------------
.rd <- function(f) utils::read.csv(file.path(OUT_DIR, paste0(f, ".csv")), check.names = FALSE, stringsAsFactors = FALSE)
.tabs <- sub("\\.csv$", "", list.files(OUT_DIR, pattern = "\\.csv$"))
.tabs <- setdiff(.tabs, "_numbers")
E <- lapply(setNames(.tabs, .tabs), .rd)

## ---- EN display relabelling (labels only; grouping and weights are unchanged) -------------------------------------------------------------
GRP_FULL <- c(
  "Nyeri Punggung & Tulang Belakang (M54/M51/M50/M47/M48)" = "Back and spine disorders (M47, M48, M50, M51, M54)",
  "Osteoartritis Lutut/Panggul (M16/M17)"                  = "Knee and hip osteoarthritis (M16, M17)",
  "Osteoartritis Lain (M15/M18/M19)"                       = "Other osteoarthritis (M15, M18, M19)",
  "Artritis Reumatoid & Inflamasi (M05/M06/M45/M07/M08)"   = "Inflammatory arthritis (M05-M08, M45)",
  "Gout (M10/M11)"                                         = "Gout (M10, M11)",
  "Osteoporosis (M80/M81)"                                 = "Osteoporosis (M80, M81)",
  "MSK Lainnya (M70-79 dll)"                               = "Soft-tissue and other musculoskeletal (M70-M79)")
EN_LAB <- c(GRP_FULL,
  "Hipertensi (I10-15)" = "Hypertension (I10-I15)", "Diabetes (E10-14)" = "Diabetes (E10-E14)",
  "Penyakit Jantung Iskemik (I20-25)" = "Ischaemic heart disease (I20-I25)", "Dislipidemia (E78)" = "Dyslipidaemia (E78)",
  "Stroke (I60-69)" = "Stroke (I60-I69)", "Penyakit Ginjal Kronik (N17-19)" = "Chronic kidney disease (N17-N19)",
  "Depresi/Mood (F30-33)" = "Depression and mood disorder (F30-F33)", "Obesitas (E66)" = "Obesity (E66)",
  "PBI APBN" = "Nationally subsidised", "PBI APBD" = "Regionally subsidised", "PBPU (Mandiri)" = "Self-paying informal",
  "PPU" = "Formal-sector worker", "Bukan Pekerja" = "Non-worker", "Missing" = "Not recorded",
  "PBI (disubsidi)" = "Subsidised", "Non-PBI" = "Contributory",
  "Laki-laki" = "Male", "Perempuan" = "Female",
  "Jawa" = "Java", "Sumatera" = "Sumatra", "Bali-Nusra" = "Bali and Nusa Tenggara", "Maluku-Papua" = "Maluku and Papua",
  "Tidak diketahui" = "Unknown",
  "Kelas I" = "Class I", "Kelas II" = "Class II", "Kelas III" = "Class III",
  "Jenis Kelamin" = "Sex", "Kelompok Usia" = "Age group", "Segmentasi (Membership)" = "Membership segment", "Kelas Rawat" = "Ward class",
  "Pulau" = "Island group", "Kelompok Diagnostik" = "Diagnostic group",
  "FKTP saja" = "Primary care only", "FKTP + FKRTL" = "Both primary and referral care", "FKRTL saja" = "Referral care only",
  "FKTP (Primer)" = "Primary care", "FKRTL Rawat Jalan" = "Referral outpatient", "FKRTL Rawat Inap" = "Referral inpatient",
  "Rawat Jalan (RJTL)" = "Outpatient referral care", "Rawat Inap (RITL)" = "Inpatient referral care",
  "Swasta" = "Private", "Publik" = "Public", "Lainnya" = "Other",
  "RS Kelas A" = "Class A", "RS Kelas B" = "Class B", "RS Kelas C" = "Class C", "RS Kelas D" = "Class D", "RS Khusus/Lain" = "Specialist or other",
  "Puskesmas" = "Primary health centre", "Klinik Pratama" = "Primary clinic", "Rumah Sakit" = "Hospital", "Dokter Umum" = "General practitioner",
  "Klinik Utama" = "Specialist clinic", "Dokter Gigi" = "Dentist", "Apotik" = "Pharmacy", "Laboratorium" = "Laboratory", "Pemerintah" = "Government",
  "Rawat MSK non-bedah" = "Non-surgical musculoskeletal care", "Fisioterapi (konservatif)" = "Physiotherapy, conservative",
  "Artroplasti (penggantian sendi)" = "Joint replacement", "Bedah tulang belakang" = "Spinal surgery", "Artroplasti + bedah tulang belakang" = "Both operations",
  "Rawat jalan MSK (non-bedah)" = "Outpatient, non-surgical", "Rawat inap MSK (non-bedah)" = "Inpatient, non-surgical",
  "Pencitraan lanjut (MRI/CT)" = "Advanced imaging",
  "Lutut (M17)" = "Knee, M17", "Panggul (M16)" = "Hip, M16", "Lutut & panggul (M16+M17)" = "Knee and hip, M16 and M17",
  "OA tak terkode (M16/M17 tidak ada)" = "No knee or hip code in the record",
  "any_arth" = "Received a joint replacement", "any_img" = "Received advanced imaging", "any_inp" = "Admitted to hospital",
  "any_fktp" = "Seen in primary care", "any_spine" = "Received spinal surgery")
relab <- function(x) { if (!is.character(x)) return(x); hit <- x %in% names(EN_LAB); x[hit] <- unname(EN_LAB[x[hit]]); x }
.skip <- c("cbg", "term", "specification", "characteristic", "level_label", "anchor_id", "block", "table_no", "var", "value_code", "gate", "lvl", "kolom", "member_year", "bound")
E <- lapply(E, function(d) { for (cn in setdiff(names(d), .skip)) if (is.character(d[[cn]])) d[[cn]] <- relab(d[[cn]]); d })
SEG_ORDER <- c("Nationally subsidised", "Regionally subsidised", "Non-worker", "Self-paying informal", "Formal-sector worker")   # poorest to best off, as the concentration index ranks them
ISLAND_ORDER <- c("Java", "Sumatra", "Sulawesi", "Bali and Nusa Tenggara", "Kalimantan", "Maluku and Papua")
short_grp <- function(x) sub(" \\(.*$", "", x)                                                  # diagnostic group without its code list
rm(.rd, .tabs, .skip)
