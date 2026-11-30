## ==========================================================================
## NCD-R-01  DATABASE ENGINE (kept for the record; the report does not run it).
## The report renders from the aggregate tables this script wrote on 5 September 2026 (data/frozen/engine_2026-09-05/).
## Run it only from analysis/ (RStudio with NCD-R-01.Rproj open), with PGPASSWORD set in the console. Every statement is a
## SELECT or writes a TEMP table; nothing permanent is written to the database.
## Changes of 7 November 2026 (not yet run; the aggregate tables on disk are still those of 5 September):
##   1. spending sums FKL48 (verified amount, PI decision of 7 Nov 2026) instead of FKL47 (claimed); FKL47 is kept as `cost47`
##      and A$cost_year_claimed holds both per year;
##   2. the comorbidity count (A$comorbid_count) coalesces every term: an empty diagnosis field is not a diagnosis (before, a
##      patient whose claims all had empty FKL15A and SDX summed to NULL and fell into the "3+" row);
##   3. comorbidity shares (A$comorbid) are over the patients with a hospital claim (case_pids), the only ones whose claims are
##      scanned, not over the whole cohort that includes primary-care-only patients;
##   4. paths are relative to analysis/ and the password is left to libpq (PGPASSWORD or ~/.pgpass).
## ==========================================================================
## Musculoskeletal Disorders in Indonesia's National Health Insurance (JKN)
## ENGINE: build on schema `reguler` (true 1% household sample -> unbiased trends
## + population rates). Case universe = MSK dx set (M05-08, M10-19, M45, M47-48,
## M50-54, M70-79, M80-81) on any dx field + SDX, 2015-2024. THEME procedures =
## joint replacement / arthroplasty (INA-CBG 'PROSEDUR PADA SENDI TUNGKAI ... MAYOR')
## + spinal surgery ('SPINAL FUSION' / 'PROSEDUR TULANG BELAKANG'), both coded via
## INA-CBG, NOT diagnosis -> begin those series at 2017 (FKL19A numeric pre-2017).
## Low-value imaging for uncomplicated low back pain = advanced-imaging CBG near an
## LBP dx (Choosing Wisely overuse proxy). Weighted by PSTV15. Codebook-correct.
## Cloned from the Cataract engine (surgery-via-CBG analogue). Screening/history
## codes (Z96.6 orthopaedic implant, T84 implant complication) reported separately.
## Read references/bpjs_codebook.md for field gotchas (FKL15A NULL 2015-2016 ->
## dx in FKL16; casts; comorbidity=FKL15A+SDX; integer64+bit64; na.rm; save A$pt last).
## ==========================================================================
suppressPackageStartupMessages({
  library(DBI); library(RPostgres); library(bit64); library(dplyr); library(tidyr); library(lubridate)
})
## work from analysis/ whatever the working directory is (the folder that holds R/, data/ and the report)
OUT <- local({ d <- normalizePath(getwd())
  while (!(dir.exists(file.path(d, "R")) && dir.exists(file.path(d, "data")))) { p <- dirname(d)
    if (p == d) stop("Run this from inside the analysis folder of NCD-R-01 (it holds R/ and data/).") ; d <- p }
  d })
dir.create(file.path(OUT, "outputs"), showWarnings = FALSE)
LOG <- file.path(OUT, "outputs", "engine.log")
lg <- function(...) cat(sprintf("[%s] ", format(Sys.time(),"%H:%M:%S")), ..., "\n", file=LOG, append=TRUE)
cat("", file=LOG)
con <- dbConnect(RPostgres::Postgres(),
  dbname=Sys.getenv("BPJS_DB_NAME"), host=Sys.getenv("BPJS_DB_HOST"),
  port=as.integer(Sys.getenv("BPJS_DB_PORT")), user=Sys.getenv("BPJS_DB_USER"))
## no password argument: libpq reads PGPASSWORD or ~/.pgpass
q  <- function(sql) dbGetQuery(con, sql); ex <- function(sql) dbExecute(con, sql)
lg("connected")

## ---- SQL fragments (SWAP POINTS) -------------------------------------------
## MSK active set (3-char): M05-08 inflammatory, M10-19 gout/OA/other arthropathy,
## M45 ankylosing spondylitis, M47-48 spondylosis/stenosis, M50-54 spine/back pain,
## M70-79 soft-tissue, M80-81 osteoporosis. EXCLUDE acute trauma (S-codes) & neoplasm.
MSK_RE <- 'M(0[5-8]|1[0-9]|45|4[78]|5[0-4]|7[0-9]|8[01])'
nc <- function(col) sprintf("CASE WHEN upper(left(trim(%s),3)) ~ '^%s' THEN upper(left(trim(%s),3)) END", col, MSK_RE, col)
MSK_DX_FKRTL <- sprintf("COALESCE(%s,%s,%s,%s, substring(upper(\"SDX\") from '%s'))",
                        nc('"FKL15A"'), nc('"FKL17A"'), nc('"FKL16"'), nc('"FKL18"'), MSK_RE)
MSK_DX_BOOL  <- sprintf("(upper(\"FKL15A\") ~ '^%1$s' OR upper(\"FKL16\") ~ '^%1$s' OR upper(\"FKL17A\") ~ '^%1$s' OR upper(\"FKL18\") ~ '^%1$s' OR upper(\"SDX\") ~ '(^|[^A-Z])%1$s')", MSK_RE)
## THEME procedures (INA-CBG centric; surgery coded via CBG, not dx). Verified strings:
## arthroplasty = 'PROSEDUR PADA SENDI TUNGKAI/ANGGOTA TUBUH BAGIAN BAWAH MAYOR' (hip/knee
## major joint replacement; mean tarif ~Rp 43 juta). 'SELAIN SENDI MAYOR' is NON-major.
ARTH_CBG   <- "(upper(\"FKL19A\") ~ 'SENDI TUNGKAI.*MAYOR')"
## spinal surgery = spinal fusion + vertebral-column procedures (laminectomy/decompression)
SPINE_CBG  <- "(upper(\"FKL19A\") ~ 'SPINAL FUSION|PROSEDUR TULANG BELAKANG')"
## advanced imaging (MRI/CT/major radiography) - low-value-imaging proxy for LBP
IMG_CBG    <- "(upper(\"FKL19A\") ~ 'MAGNETIC RESONANCE|(^| |\\()MRI|CT SCAN|BESAR RADIOGRAFI')"
## physiotherapy / conservative MSK procedure (context for continuity)
PHYSIO_CBG <- "(upper(\"FKL19A\") ~ 'THERAPI FISIK|TERAPI FISIK')"
ANYSURG    <- sprintf("(%s OR %s)", ARTH_CBG, SPINE_CBG)
## day-case vs inpatient (FKL10) for a surgical claim
DAYCASE_SQL <- "(\"FKL10\"=1)"
## LBP/spine dx marker (grank 1 set) for the imaging-overuse proxy
LBP_BOOL <- "(upper(\"FKL15A\") ~ '^M(5[014]|4[78])' OR upper(\"FKL16\") ~ '^M(5[014]|4[78])' OR upper(\"FKL17A\") ~ '^M(5[014]|4[78])' OR upper(\"FKL18\") ~ '^M(5[014]|4[78])' OR upper(\"SDX\") ~ '(^|[^A-Z])M(5[014]|4[78])')"

## diagnostic subgroup (clinical rank): 1 LBP/spine, 2 OA knee/hip, 3 OA other,
## 4 rheumatoid & inflammatory, 5 gout, 6 osteoporosis, 7 other MSK (soft tissue).
grank <- function(code) sprintf("CASE
   WHEN %1$s IN ('M54','M51','M50','M47','M48') THEN 1
   WHEN %1$s IN ('M16','M17') THEN 2
   WHEN %1$s IN ('M15','M18','M19') THEN 3
   WHEN %1$s IN ('M05','M06','M45','M07','M08') THEN 4
   WHEN %1$s IN ('M10','M11') THEN 5
   WHEN %1$s IN ('M80','M81') THEN 6
   WHEN %1$s ~ '^%2$s' THEN 7 ELSE 9 END", code, MSK_RE)
RANK_LAB <- c("Nyeri Punggung & Tulang Belakang (M54/M51/M50/M47/M48)",
              "Osteoartritis Lutut/Panggul (M16/M17)","Osteoartritis Lain (M15/M18/M19)",
              "Artritis Reumatoid & Inflamasi (M05/M06/M45/M07/M08)","Gout (M10/M11)",
              "Osteoporosis (M80/M81)","MSK Lainnya (M70-79 dll)")
glab <- function(r) ifelse(!is.na(r) & r>=1 & r<=7, RANK_LAB[r], "MSK Lainnya (M70-79 dll)")

## visit typology
VTYPE <- sprintf("CASE
   WHEN %s THEN 'Artroplasti / penggantian sendi (episode bedah)'
   WHEN %s THEN 'Bedah tulang belakang (episode bedah)'
   WHEN %s THEN 'Rawat MSK (diagnosis)'
   ELSE 'Lainnya (kontak peserta MSK)' END", ARTH_CBG, SPINE_CBG, MSK_DX_BOOL)
## "strict" MSK encounter (seen FOR a MSK disorder or MSK surgery) for LOS/quality
MSK_STRICT <- sprintf("(%s OR %s)", MSK_DX_BOOL, ANYSURG)

prov_lu <- tibble::tribble(~prov,~prov_name,~island,
 11,"Aceh","Sumatera",12,"Sumatera Utara","Sumatera",13,"Sumatera Barat","Sumatera",14,"Riau","Sumatera",
 15,"Jambi","Sumatera",16,"Sumatera Selatan","Sumatera",17,"Bengkulu","Sumatera",18,"Lampung","Sumatera",
 19,"Kep. Bangka Belitung","Sumatera",21,"Kepulauan Riau","Sumatera",31,"DKI Jakarta","Jawa",
 32,"Jawa Barat","Jawa",33,"Jawa Tengah","Jawa",34,"DI Yogyakarta","Jawa",35,"Jawa Timur","Jawa",36,"Banten","Jawa",
 51,"Bali","Bali-Nusra",52,"Nusa Tenggara Barat","Bali-Nusra",53,"Nusa Tenggara Timur","Bali-Nusra",
 61,"Kalimantan Barat","Kalimantan",62,"Kalimantan Tengah","Kalimantan",63,"Kalimantan Selatan","Kalimantan",
 64,"Kalimantan Timur","Kalimantan",65,"Kalimantan Utara","Kalimantan",71,"Sulawesi Utara","Sulawesi",
 72,"Sulawesi Tengah","Sulawesi",73,"Sulawesi Selatan","Sulawesi",74,"Sulawesi Tenggara","Sulawesi",
 75,"Gorontalo","Sulawesi",76,"Sulawesi Barat","Sulawesi",81,"Maluku","Maluku-Papua",82,"Maluku Utara","Maluku-Papua",
 91,"Papua Barat","Maluku-Papua",94,"Papua","Maluku-Papua",95,"Papua Barat Daya","Maluku-Papua",
 96,"Papua Selatan","Maluku-Papua",97,"Papua Tengah","Maluku-Papua",98,"Papua Pegunungan","Maluku-Papua")

## ===========================================================================
## Define case pids: scan reguler.fkrtl once, materialize the MSK / MSK-surgery
## visit universe into a TEMP table `mh` (restricted to the case pid set).
## ===========================================================================
lg("define case pids (reguler.fkrtl scan)")
ex("DROP TABLE IF EXISTS mskpid")
ex(sprintf("CREATE TEMP TABLE mskpid AS
  SELECT DISTINCT (\"PSTV01\"::bigint)::text pid
  FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND %s", MSK_DX_BOOL))
ex("CREATE INDEX ON mskpid(pid)"); ex("ANALYZE mskpid")
ncase <- as.numeric(q("SELECT count(*) n FROM mskpid")$n); lg("case pids:", ncase)

## materialize all FKRTL claims of case pids (fast per-patient pillars)
lg("materialize mskrtl (all fkrtl claims of cases)")
ex("DROP TABLE IF EXISTS mskrtl")
ex("CREATE TEMP TABLE mskrtl AS SELECT f.* FROM reguler.fkrtl f JOIN mskpid p ON (f.\"PSTV01\"::bigint)::text=p.pid
    WHERE f.year BETWEEN 2015 AND 2024")
ex("CREATE INDEX ON mskrtl((\"PSTV01\"::bigint))"); ex("ANALYZE mskrtl")

## discover FKTP partitions for reguler (7)
fktp_tabs <- q("SELECT table_name FROM information_schema.tables
  WHERE table_schema='reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name
lg("fktp tables:", paste(fktp_tabs, collapse=","))
## FKTP MSK case rows (FKP15 dx MSK set) for case pids
fktp_union <- paste(sprintf(
 "SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
    \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab, NULL::int dyear,
    EXTRACT(YEAR FROM date_kap)::int yr, 'FKTP' src, 'fktp' lvl, date_kap::date d, date_kap::date dis,
    NULL::numeric cost, NULL::numeric cost47, NULL::int fkl14, NULL::int own, NULL::int htype, NULL::int poli, NULL::text cbg,
    upper(left(trim(\"FKP15\"),3)) code, 'FKTP: layanan primer' vtype, true msk_strict,
    false arth, false spine, false img, false physio, false daycase, false lbp
  FROM reguler.%s WHERE EXTRACT(YEAR FROM date_kap) BETWEEN 2015 AND 2024
    AND upper(left(trim(\"FKP15\"),3)) ~ '^%s'", fktp_tabs, MSK_RE), collapse="\n  UNION ALL\n  ")

lg("build temp mh")
ex("DROP TABLE IF EXISTS mh")
ex(sprintf("CREATE TEMP TABLE mh AS
WITH u AS (
  SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
    \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab, \"PSTV18\"::int dyear,
    year::int yr, 'FKRTL' src,
    CASE WHEN \"FKL10\"=2 THEN 'fkrtl_inp' ELSE 'fkrtl_out' END lvl,
    \"FKL03\"::date d, \"FKL04\"::date dis,
    CASE WHEN \"FKL48\">0 THEN \"FKL48\"::numeric END cost, CASE WHEN \"FKL47\">0 THEN \"FKL47\"::numeric END cost47, \"FKL14\"::int fkl14,
    \"FKL07\"::int own, \"FKL09\"::int htype, \"FKL11\"::int poli, upper(trim(\"FKL19A\")) cbg,
    %s code, %s vtype, %s msk_strict, %s arth, %s spine, %s img, %s physio, (%s AND %s) daycase, %s lbp
  FROM mskrtl WHERE %s
  UNION ALL
  %s
)
SELECT u.*, %s grank FROM u",
  MSK_DX_FKRTL, VTYPE, MSK_STRICT, ARTH_CBG, SPINE_CBG, IMG_CBG, PHYSIO_CBG, ANYSURG, DAYCASE_SQL, LBP_BOOL,
  MSK_DX_BOOL, fktp_union, grank("code")))
ex("CREATE INDEX ON mh(pid)"); ex("CREATE INDEX ON mh(pid,d)"); ex("ANALYZE mh")
nmh <- q("SELECT count(*) n, count(DISTINCT pid) p FROM mh")
lg("mh rows:", as.numeric(nmh$n), " distinct pid:", as.numeric(nmh$p))
ex("DROP TABLE IF EXISTS mhpid"); ex("CREATE TEMP TABLE mhpid AS SELECT DISTINCT pid FROM mh")
ex("CREATE INDEX ON mhpid(pid)"); ex("ANALYZE mhpid")

A <- list()
A$meta <- list(built=as.character(Sys.time()),
  source="the BPJS Kesehatan sample database (BPJS_DB_NAME) schema reguler (sampel rumah tangga 1% - frame tak bias untuk tren & rate populasi)",
  case_def="Pasien MSK = >=1 klaim ICD-10 M05-08/M10-19/M45/M47-48/M50-54/M70-79/M80-81 (FKL15A/16/17A/18/SDX), 2015-2024. Subgrup: nyeri punggung/tulang belakang, OA lutut/panggul, OA lain, artritis reumatoid & inflamasi, gout, osteoporosis, MSK lain. FKTP: FKP15. FKL15A kosong 2015-2016 -> dx dari FKL16.",
  proc_def="Artroplasti/penggantian sendi terdeteksi via INA-CBG (FKL19A ~ 'PROSEDUR PADA SENDI TUNGKAI/ANGGOTA TUBUH BAGIAN BAWAH MAYOR'; hip/knee); bedah tulang belakang = 'SPINAL FUSION'/'PROSEDUR TULANG BELAKANG'. Prosedur via INA-CBG, BUKAN diagnosis; FKL19A numerik pra-2017 -> seri prosedur mulai 2017.",
  excl_def="Z96.6 (implan ortopedi/pasca-artroplasti) & T84 (komplikasi prostetik ortopedi internal) dilaporkan terpisah (bukan beban aktif).",
  years="2015-2024", proc_years="2017-2024", weight="PSTV15 (proyeksi nasional)", rank_lab=RANK_LAB,
  mh_rows=as.numeric(nmh$n), mh_pids=as.numeric(nmh$p), case_pids=ncase, fktp_tabs=fktp_tabs)

## ---- LAYER 0 cohort flow (STROBE) ------------------------------------------
lg("L0 cohort flow")
A$cohort_flow <- q(sprintf("SELECT
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member) member_cohort,
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.fkrtl) any_fkrtl_claim,
  (SELECT count(DISTINCT pid) FROM mh WHERE %s) msk_dx_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE arth) arth_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE spine) spine_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE src='FKTP') fktp_msk_pts,
  (SELECT count(*) FROM mhpid) analytic_cohort",
  "msk_strict AND src='FKRTL' AND code IS NOT NULL"))
## excluded codes (separate, NOT in active denominator)
A$excluded_codes <- q("SELECT
  count(DISTINCT (\"PSTV01\"::bigint)::text) FILTER (WHERE upper(\"FKL15A\") ~ '^Z966' OR upper(\"FKL16\") ~ '^Z966' OR upper(\"SDX\") ~ 'Z966') z966_implant_pts,
  count(DISTINCT (\"PSTV01\"::bigint)::text) FILTER (WHERE upper(\"FKL15A\") ~ '^T84' OR upper(\"FKL16\") ~ '^T84' OR upper(\"SDX\") ~ 'T84') t84_implant_complic_pts
  FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024")

## ---- PATIENT-LEVEL backbone ------------------------------------------------
lg("patient backbone")
pt <- q("SELECT pid, max(w) w, max(sex) sex, min(birth) birth, max(seg) seg, max(kelas) kelas,
  max(prov) prov, max(kab) kab, max(dyear) dyear, min(yr) first_yr, max(yr) last_yr,
  count(DISTINCT yr) n_years,
  count(*) FILTER (WHERE lvl='fktp') n_fktp,
  count(*) FILTER (WHERE lvl='fkrtl_out') n_rjtl,
  count(*) FILTER (WHERE lvl='fkrtl_inp') n_ritl,
  count(*) FILTER (WHERE arth) n_arth_claims, count(*) FILTER (WHERE spine) n_spine_claims,
  bool_or(arth) any_arth, bool_or(spine) any_spine, bool_or(img) any_img, bool_or(physio) any_physio,
  bool_or((arth OR spine) AND daycase) any_daycase, bool_or((arth OR spine) AND lvl='fkrtl_inp') any_inp_surg,
  sum(cost) total_cost, sum(cost) FILTER (WHERE arth) arth_cost, sum(cost) FILTER (WHERE spine) spine_cost,
  min(grank) primary_rank
  FROM mh GROUP BY pid")
lg("patients:", nrow(pt))
## bool_or() returns NULL when all rows are NULL -> coalesce procedure flags to FALSE.
pt <- pt |> mutate(across(c(any_arth,any_spine,any_img,any_physio,any_daycase,any_inp_surg), ~coalesce(.x, FALSE)),
  n_arth_claims=coalesce(n_arth_claims,0L), n_spine_claims=coalesce(n_spine_claims,0L))
pt <- pt |> mutate(grp=factor(glab(primary_rank),levels=RANK_LAB),
  age=first_yr-year(birth), age=ifelse(age<0|age>110,NA,age),
  age_kat=cut(age,c(-Inf,17,39,59,Inf),labels=c("<18","18-39","40-59",">=60")),
  sex_lab=recode(sex,`1`="Laki-laki",`2`="Perempuan",.default="Tidak diketahui"),
  seg_lab=recode(seg,`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU",.default="Missing"),
  pbi=case_when(seg %in% c(2,3)~"PBI (Disubsidi)", seg %in% c(1,4,5)~"Non-PBI", TRUE~"Missing"),
  kelas_lab=recode(kelas,`1`="Kelas I",`2`="Kelas II",`3`="Kelas III",.default="Missing"),
  ## MSK care pathway (analogue to dialysis modality / cataract surgery path)
  care_path=case_when(any_arth & any_spine~"Artroplasti + bedah tulang belakang",
                      any_arth~"Artroplasti (penggantian sendi)",
                      any_spine~"Bedah tulang belakang",
                      any_physio~"Fisioterapi (konservatif)",
                      TRUE~"Rawat MSK non-bedah"),
  visits_total=coalesce(n_fktp,0L)+coalesce(n_rjtl,0L)+coalesce(n_ritl,0L),
  any_inp=n_ritl>0, any_fktp=n_fktp>0, any_fkrtl=(n_rjtl+n_ritl)>0)
A$strata_patient <- pt |> count(grp,wt=w,name="weighted") |>
  left_join(count(pt,grp,name="raw"),by="grp") |>
  mutate(pct_w=round(100*weighted/sum(weighted),1)) |> arrange(desc(weighted))

## ---- PILLAR A: prevalence / incidence / geo --------------------------------
lg("A prev/inc/geo")
A$prev_year <- q("WITH vr AS (SELECT pid, max(w) w, yr, min(grank) grank FROM mh GROUP BY pid, yr)
  SELECT yr, grank, count(*) raw_pts, round(sum(w)) wt_pts FROM vr GROUP BY yr,grank ORDER BY yr,grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$prev_year_total <- A$prev_year |> group_by(yr) |>
  summarise(raw_pts=sum(raw_pts), wt_pts=sum(wt_pts), .groups="drop")
A$incidence <- pt |> filter(first_yr>=2016) |> count(first_yr,wt=w,name="wt_new") |>
  left_join(count(filter(pt,first_yr>=2016),first_yr,name="raw_new"),by="first_yr") |> rename(yr=first_yr)
## subgroup prevalence per year (for stacked trend)
A$grp_year <- A$prev_year |> group_by(yr,grp) |> summarise(wt_pts=sum(wt_pts), raw_pts=sum(raw_pts), .groups="drop")
A$geo_prov <- pt |> count(prov,wt=w,name="wt_pts") |> left_join(count(pt,prov,name="raw_pts"),by="prov") |>
  left_join(prov_lu,by="prov") |> mutate(prov_name=coalesce(prov_name,"Tidak diketahui"),
  island=coalesce(island,"Tidak diketahui"), pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$geo_island <- A$geo_prov |> filter(island!="Tidak diketahui") |> group_by(island) |>
  summarise(wt_pts=sum(wt_pts),raw_pts=sum(raw_pts),.groups="drop") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$district_prev <- pt |> filter(!is.na(kab)) |> count(kab, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,!is.na(kab)),kab,name="raw_pts"),by="kab") |> arrange(desc(wt_pts))
## stable cohort (debias accrual)
A$stable_prev <- q("WITH fl AS (SELECT pid,min(yr) fy,max(yr) ly FROM mh GROUP BY pid),
  st AS (SELECT pid FROM fl WHERE fy<=2016 AND ly>=2023),
  py AS (SELECT m.pid,m.yr,max(m.w) w FROM mh m JOIN st USING(pid) GROUP BY m.pid,m.yr)
  SELECT yr, count(*) raw_pts, round(sum(w)) wt_pts FROM py GROUP BY yr ORDER BY yr")
A$stable_n <- as.numeric(q("WITH fl AS (SELECT pid,min(yr) fy,max(yr) ly FROM mh GROUP BY pid)
  SELECT count(*) n FROM fl WHERE fy<=2016 AND ly>=2023")$n)

## ===========================================================================
## THEME-SPECIFIC: joint replacement / arthroplasty + spinal surgery (volume/rate)
## ===========================================================================
lg("Theme: arthroplasty + spinal surgery indicators")
## an arthroplasty EPISODE = one distinct surgery date per patient
A$arth_vol_year <- q(sprintf("WITH e AS (SELECT pid, d, max(w) w FROM mh WHERE %s AND d IS NOT NULL GROUP BY pid, d)
  SELECT EXTRACT(YEAR FROM d)::int yr, count(*) raw_episodes, round(sum(w)) wt_episodes,
   count(DISTINCT pid) raw_pts FROM e GROUP BY 1 ORDER BY 1","arth"))
A$spine_vol_year <- q(sprintf("WITH e AS (SELECT pid, d, max(w) w FROM mh WHERE %s AND d IS NOT NULL GROUP BY pid, d)
  SELECT EXTRACT(YEAR FROM d)::int yr, count(*) raw_episodes, round(sum(w)) wt_episodes,
   count(DISTINCT pid) raw_pts FROM e GROUP BY 1 ORDER BY 1","spine"))
A$arth_incidence <- q("WITH fs AS (SELECT pid, max(w) w, min(yr) fy FROM mh WHERE arth GROUP BY pid)
  SELECT fy yr, count(*) raw_new, round(sum(w)) wt_new FROM fs WHERE fy>=2017 GROUP BY fy ORDER BY fy")
## arthroplasty site proxy (hip M16 vs knee M17) from the patient's OA dx
A$arth_site <- q("WITH ap AS (SELECT DISTINCT pid FROM mh WHERE arth),
  dx AS (SELECT (f.\"PSTV01\"::bigint)::text pid,
    bool_or(upper(f.\"FKL15A\") ~ '^M16' OR upper(f.\"FKL16\") ~ '^M16' OR upper(f.\"SDX\") ~ '(^|[^A-Z])M16') hip,
    bool_or(upper(f.\"FKL15A\") ~ '^M17' OR upper(f.\"FKL16\") ~ '^M17' OR upper(f.\"SDX\") ~ '(^|[^A-Z])M17') knee
   FROM mskrtl f JOIN ap ON (f.\"PSTV01\"::bigint)::text=ap.pid GROUP BY 1)
  SELECT CASE WHEN knee AND hip THEN 'Lutut & panggul (M16+M17)' WHEN knee THEN 'Lutut (M17)'
    WHEN hip THEN 'Panggul (M16)' ELSE 'OA tak terkode (M16/M17 tidak ada)' END site,
    count(*) n_pts FROM dx GROUP BY 1 ORDER BY 2 DESC")
A$arth_site <- A$arth_site |> mutate(pct=round(100*n_pts/sum(n_pts),1))
## day-case vs inpatient share for surgery, by year
A$daycase_year <- q(sprintf("SELECT yr, count(*) FILTER (WHERE (arth OR spine) AND daycase) raw_daycase,
   count(*) FILTER (WHERE (arth OR spine) AND NOT daycase) raw_inpat, count(*) FILTER (WHERE (arth OR spine)) raw_surg_claims,
   round(100.0*count(*) FILTER (WHERE (arth OR spine) AND daycase)/NULLIF(count(*) FILTER (WHERE (arth OR spine)),0),1) pct_daycase
   FROM mh WHERE src='FKRTL' GROUP BY yr ORDER BY yr"))
## LOS for INPATIENT arthroplasty
A$arth_los <- q(sprintf("SELECT count(*) n_inp, round(avg(los)::numeric,1) mean_los,
   percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los,
   percentile_cont(0.9) WITHIN GROUP (ORDER BY los) p90_los
   FROM (SELECT (dis-d) los FROM mh WHERE %s AND lvl='fkrtl_inp' AND dis IS NOT NULL AND d IS NOT NULL
         AND (dis-d) BETWEEN 0 AND 120) z","arth"))
## OA (knee/hip) dx -> first arthroplasty: coverage + waiting proxy
A$dx_to_arth <- q("WITH oa AS (SELECT pid, min(d) FILTER (WHERE grank=2) oa_first FROM mh GROUP BY pid),
   sx AS (SELECT pid, min(d) FILTER (WHERE arth) arth_first FROM mh GROUP BY pid)
   SELECT count(*) n_oa, count(*) FILTER (WHERE arth_first IS NOT NULL) n_operated,
     round(100.0*count(*) FILTER (WHERE arth_first IS NOT NULL)/count(*),2) pct_operated,
     round(percentile_cont(0.5) WITHIN GROUP (ORDER BY (arth_first-oa_first))
        FILTER (WHERE arth_first IS NOT NULL AND arth_first>=oa_first)) median_days_dx_to_surg
   FROM oa LEFT JOIN sx USING(pid) WHERE oa_first IS NOT NULL")
## implant complication (T84) among arthroplasty patients (procedural-safety proxy)
A$implant_complic <- q("WITH ap AS (SELECT DISTINCT pid FROM mh WHERE arth)
  SELECT (SELECT count(*) FROM ap) n_arth_pts,
   (SELECT count(DISTINCT (f.\"PSTV01\"::bigint)::text) FROM mskrtl f JOIN ap ON (f.\"PSTV01\"::bigint)::text=ap.pid
      WHERE upper(f.\"FKL15A\") ~ '^T84' OR upper(f.\"FKL16\") ~ '^T84' OR upper(f.\"SDX\") ~ 'T84') n_t84_pts")

## ---- THEME: low-value imaging for uncomplicated LBP (Choosing Wisely proxy) --
lg("Theme: low-value LBP imaging")
## LBP patients = grank 1; advanced imaging (MRI/CT) claim overall + within 42 days
## of first LBP dx (early imaging without red flags = Choosing Wisely overuse).
A$lbp_imaging <- q("WITH lbp AS (SELECT pid, min(d) FILTER (WHERE lbp) lbp_first FROM mh GROUP BY pid HAVING bool_or(lbp)),
  img AS (SELECT pid, min(d) FILTER (WHERE img) img_first, bool_or(img) any_img FROM mh GROUP BY pid)
  SELECT count(*) n_lbp,
   count(*) FILTER (WHERE i.any_img) n_any_img,
   round(100.0*count(*) FILTER (WHERE i.any_img)/count(*),1) pct_any_img,
   count(*) FILTER (WHERE i.img_first IS NOT NULL AND i.img_first - l.lbp_first BETWEEN 0 AND 42) n_early_img,
   round(100.0*count(*) FILTER (WHERE i.img_first IS NOT NULL AND i.img_first - l.lbp_first BETWEEN 0 AND 42)/count(*),1) pct_early_img
  FROM lbp l LEFT JOIN img i USING(pid)")
A$img_year <- q("SELECT yr, count(*) FILTER (WHERE img) raw_img, round(sum(w) FILTER (WHERE img)) wt_img,
   count(DISTINCT pid) FILTER (WHERE img) raw_img_pts FROM mh WHERE src='FKRTL' GROUP BY yr ORDER BY yr")

## ---- THEME: chronicity / continuity (LBP & OA retention; gout & RA continuity) --
lg("Theme: chronicity / continuity")
## retention = share of patients (by subgroup) with claims in >=2 distinct calendar years
A$retention <- pt |> filter(!is.na(grp)) |> group_by(grp) |>
  summarise(n_pts=n(), wt_pts=round(sum(w)),
    n_multi=sum(n_years>=2), pct_multiyr=round(100*mean(n_years>=2),1),
    mean_visits=round(mean(visits_total),1), .groups="drop") |> arrange(desc(wt_pts))
## gout ULT-continuity proxy: gout patients (>=1 grank5 row), count their gout visits + retention
A$gout_continuity <- q("WITH gp AS (SELECT DISTINCT pid FROM mh WHERE grank=5),
  g AS (SELECT m.pid, count(*) FILTER (WHERE m.grank=5) n_vis, count(DISTINCT m.yr) FILTER (WHERE m.grank=5) n_yr
        FROM mh m JOIN gp USING(pid) GROUP BY m.pid)
  SELECT count(*) n_gout, round(avg(n_vis)::numeric,1) mean_visits,
   percentile_cont(0.5) WITHIN GROUP (ORDER BY n_vis) median_visits,
   round(100.0*count(*) FILTER (WHERE n_yr>=2)/count(*),1) pct_multiyr FROM g")
## RA / inflammatory DMARD-access proxy: sustained specialist (FKRTL) engagement of
## RA patients (pid with >=1 grank4 row) across ALL their MSK FKRTL visits + retention
A$ra_continuity <- q("WITH rp AS (SELECT DISTINCT pid FROM mh WHERE grank=4),
  r AS (SELECT m.pid, count(*) FILTER (WHERE m.src='FKRTL') n_vis, count(DISTINCT m.yr) n_yr
        FROM mh m JOIN rp USING(pid) GROUP BY m.pid)
  SELECT count(*) n_ra, round(avg(n_vis)::numeric,1) mean_fkrtl_visits,
   percentile_cont(0.5) WITHIN GROUP (ORDER BY n_vis) median_fkrtl_visits,
   round(100.0*count(*) FILTER (WHERE n_yr>=2)/count(*),1) pct_multiyr FROM r")
## visit-gap continuity (follow-up proxy) for all MSK FKRTL
A$visit_gap <- q("WITH g AS (SELECT pid, d - lag(d) OVER (PARTITION BY pid ORDER BY d) gap
     FROM mh WHERE src='FKRTL' AND d IS NOT NULL)
  SELECT count(*) n_gaps, round(percentile_cont(0.5) WITHIN GROUP (ORDER BY gap)) median_gap,
   round(100.0*count(*) FILTER(WHERE gap>365)/count(*),1) pct_gap_gt365 FROM g WHERE gap IS NOT NULL AND gap>0")

## ---- PILLAR B: FKTP ---------------------------------------------------------
lg("B FKTP")
A$fktp_dx <- q("SELECT grank, count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKTP' GROUP BY grank ORDER BY wt DESC") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$fktp_year <- q("SELECT yr, count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKTP' GROUP BY yr ORDER BY yr")
ptc <- pt |> mutate(grpc=case_when(any_fktp & any_fkrtl~"FKTP + FKRTL", any_fktp & !any_fkrtl~"FKTP saja",
                                   !any_fktp & any_fkrtl~"FKRTL saja", TRUE~"Lainnya"))
A$coverage <- ptc |> count(grpc, wt=w, name="wt") |> left_join(count(ptc, grpc, name="raw"), by="grpc") |>
  mutate(pct=round(100*wt/sum(wt),1)) |> arrange(desc(wt))

## ---- PILLAR C: FKRTL severity/LOS/setting ----------------------------------
lg("C FKRTL")
A$util_year <- q("SELECT yr, lvl, count(*) raw_visits, round(sum(w)) wt_visits FROM mh GROUP BY yr,lvl ORDER BY yr,lvl") |>
  mutate(level=recode(lvl, fktp="FKTP (Primer)", fkrtl_out="FKRTL Rawat Jalan", fkrtl_inp="FKRTL Rawat Inap"))
A$los <- q("SELECT grank, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los,
  percentile_cont(0.25) WITHIN GROUP (ORDER BY los) q1, percentile_cont(0.75) WITHIN GROUP (ORDER BY los) q3
  FROM (SELECT grank,(dis-d) los FROM mh WHERE lvl='fkrtl_inp' AND msk_strict AND dis IS NOT NULL AND d IS NOT NULL
        AND (dis-d) BETWEEN 0 AND 365) z GROUP BY grank ORDER BY grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$los_class <- q("SELECT kelas_rs, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los
  FROM (SELECT CASE WHEN htype IN (1,5,9) THEN 'RS Kelas A' WHEN htype IN (2,6,10) THEN 'RS Kelas B'
      WHEN htype IN (3,7,11) THEN 'RS Kelas C' WHEN htype IN (4,8,12) THEN 'RS Kelas D'
      WHEN htype=25 THEN 'Klinik' ELSE 'RS Khusus/Lain' END kelas_rs,
      (dis-d) los FROM mh WHERE lvl='fkrtl_inp' AND msk_strict AND dis IS NOT NULL AND d IS NOT NULL AND (dis-d) BETWEEN 0 AND 365) z
  GROUP BY kelas_rs ORDER BY n_inp DESC")
A$setting_split <- q("SELECT CASE WHEN lvl='fkrtl_inp' THEN 'Rawat Inap (RITL)' ELSE 'Rawat Jalan (RJTL)' END setting,
  count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' GROUP BY 1 ORDER BY wt DESC")
A$ownership <- q("SELECT CASE WHEN own=9 THEN 'Swasta' WHEN own BETWEEN 1 AND 8 THEN 'Publik' ELSE 'Lainnya' END owner,
  count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' GROUP BY 1 ORDER BY wt DESC")
A$emergency_year <- q("SELECT yr, count(*) FILTER(WHERE poli IN (7,14)) raw_igd, count(*) tot_fkrtl,
   round(sum(w) FILTER(WHERE poli IN (7,14))) wt_igd FROM mh WHERE src='FKRTL' GROUP BY yr ORDER BY yr") |>
  mutate(pct_igd=round(100*raw_igd/tot_fkrtl,1))

## ---- PILLAR D: Inter - referral & connectivity -----------------------------
lg("D referral")
A$referral_rate_year <- q("SELECT year::int yr,
   round(100.0*count(*) FILTER(WHERE \"FKP02\" IS NOT NULL AND trim(\"FKP02\")<>'')/count(*),1) pct_via_fktp
   FROM mskrtl WHERE year BETWEEN 2015 AND 2024 GROUP BY yr ORDER BY yr")
A$referrer_type <- q("SELECT \"FKL28\"::int code, count(*) raw FROM mskrtl
   WHERE year BETWEEN 2015 AND 2024 AND \"FKL28\" IS NOT NULL AND \"FKL28\"<>98 GROUP BY 1 ORDER BY raw DESC") |>
  mutate(perujuk=recode(code,`1`="Puskesmas",`2`="Rumah Sakit",`3`="Klinik Pratama",`4`="Dokter Umum",
    `5`="Klinik Utama",`6`="Apotik",`7`="Dokter Gigi",`8`="Laboratorium",`9`="Pemerintah", .default="Lainnya"),
    pct=round(100*raw/sum(raw),1))
A$referral_geo <- q("SELECT
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"=\"FKL26\") same_kab,
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"<>\"FKL26\") cross_kab,
   count(*) FILTER(WHERE \"FKL05\"<>\"FKL25\") cross_prov, count(*) tot
   FROM mskrtl WHERE year BETWEEN 2015 AND 2024 AND \"FKL10\"=2 AND \"FKL25\" IS NOT NULL AND \"FKL25\"<>98")

## ---- PILLAR E: member <-> facility geography -------------------------------
lg("E member-faskes geo")
A$mf_geo <- q("SELECT count(*) tot,
   round(100.0*count(*) FILTER(WHERE \"PSTV09\"=\"PSTV13\")/count(*),1) same_prov,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) same_kab
   FROM reguler.member m JOIN mhpid p ON (m.\"PSTV01\"::bigint)::text=p.pid
   WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL")
A$mf_geo_prov <- q("SELECT \"PSTV09\"::int prov, count(*) members,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) pct_same_kab
   FROM reguler.member m JOIN mhpid p ON (m.\"PSTV01\"::bigint)::text=p.pid
   WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL GROUP BY 1 HAVING count(*)>=50")

## ---- PILLAR F: process / outcome / mortality -------------------------------
lg("F outcome/mortality")
A$mort_inhosp <- q("SELECT yr, count(*) raw_deaths, round(sum(w)) wt_deaths FROM mh
  WHERE src='FKRTL' AND fkl14=3 GROUP BY yr ORDER BY yr")
A$mort_pstv18 <- pt |> filter(!is.na(dyear)) |> count(dyear,wt=w,name="wt_deaths") |>
  left_join(count(filter(pt,!is.na(dyear)),dyear,name="raw_deaths"),by="dyear")
A$mort_overall <- list(n_pts=nrow(pt), deaths_pstv18=sum(!is.na(pt$dyear)),
  deaths_pstv18_wt=round(sum(pt$w[!is.na(pt$dyear)])),
  crude_pct=round(100*sum(!is.na(pt$dyear))/nrow(pt),2))
A$cfr_inp <- q("SELECT count(*) n_inp, count(*) FILTER(WHERE fkl14=3) n_death,
  round(100.0*count(*) FILTER(WHERE fkl14=3)/count(*),3) cfr_pct FROM mh WHERE lvl='fkrtl_inp' AND msk_strict")

## ---- PILLAR G: comorbidity (FKL15A + SDX) ----------------------------------
lg("G comorbidity")
N_MSK <- nrow(pt); A$n_msk_pts <- N_MSK
## comorbidity is scanned in hospital (FKRTL) claims only, so its shares are over the patients that have one (ncase)
N_HOSP <- ncase
cmd <- function(rx) sprintf("count(DISTINCT CASE WHEN dx ~ '^%1$s' OR sdx ~ '(^|[^A-Z])%1$s' THEN pid END)", rx)
A$comorbid <- q(sprintf("SELECT %s obes, %s dm, %s ht, %s dyslip, %s ihd, %s stroke, %s ckd, %s dep
  FROM (SELECT (f.\"PSTV01\"::bigint)::text pid, upper(f.\"FKL15A\") dx, upper(f.\"SDX\") sdx FROM mskrtl f
        WHERE f.year BETWEEN 2015 AND 2024) f JOIN mhpid p USING (pid)",
   cmd('E66'),cmd('E1[0-4]'),cmd('I1[0-5]'),cmd('E78'),cmd('I2[0-5]'),cmd('I6'),cmd('N1[789]'),cmd('F3[0-3]'))) |>
  tidyr::pivot_longer(everything(), names_to="key", values_to="n_pts") |>
  mutate(komorbid=recode(key, obes="Obesitas (E66)", dm="Diabetes (E10-14)", ht="Hipertensi (I10-15)",
    dyslip="Dislipidemia (E78)", ihd="Penyakit Jantung Iskemik (I20-25)", stroke="Stroke (I60-69)",
    ckd="Penyakit Ginjal Kronik (N17-19)", dep="Depresi/Mood (F30-33)"),
    n_pts=as.numeric(n_pts), pct=round(100*n_pts/N_HOSP,1)) |> arrange(desc(n_pts)) |> select(komorbid,n_pts,pct)
A$comorbid_count <- q("WITH c AS (
  SELECT (f.\"PSTV01\"::bigint)::text pid,
   COALESCE(max((f.\"FKL15A\" ~ '^E66' OR f.\"SDX\" ~ '(^|[^A-Z])E66')::int),0)+
   COALESCE(max((f.\"FKL15A\" ~ '^E1[0-4]' OR f.\"SDX\" ~ '(^|[^A-Z])E1[0-4]')::int),0)+
   COALESCE(max((f.\"FKL15A\" ~ '^I1[0-5]' OR f.\"SDX\" ~ '(^|[^A-Z])I1[0-5]')::int),0)+
   COALESCE(max((f.\"FKL15A\" ~ '^I2[0-5]' OR f.\"SDX\" ~ '(^|[^A-Z])I2[0-5]')::int),0)+
   COALESCE(max((f.\"FKL15A\" ~ '^E78' OR f.\"SDX\" ~ '(^|[^A-Z])E78')::int),0) ncc
  FROM mskrtl f JOIN mhpid p ON (f.\"PSTV01\"::bigint)::text=p.pid
  WHERE f.year BETWEEN 2015 AND 2024 GROUP BY 1)
  SELECT CASE WHEN ncc=0 THEN '0' WHEN ncc=1 THEN '1' WHEN ncc=2 THEN '2' ELSE '3+' END n_komorbid,
   count(*) n_pts FROM c GROUP BY 1 ORDER BY 1") |>
  mutate(n_pts=as.numeric(n_pts), pct=round(100*n_pts/sum(n_pts),1))

## ---- PILLAR H: economics ----------------------------------------------------
lg("H economics")
## spending by year on the verified amount (FKL48, the column the report uses) and on the claimed amount (FKL47) side by side
A$cost_year_claimed <- q("SELECT yr, count(*) FILTER (WHERE cost47 IS NOT NULL) n_claims_claimed, round(sum(cost47*w)/1e9,1) claimed_bil_idr,
  count(*) FILTER (WHERE cost IS NOT NULL) n_claims_verified, round(sum(cost*w)/1e9,1) verified_bil_idr
  FROM mh WHERE src='FKRTL' GROUP BY yr ORDER BY yr")
A$cost_year <- q("SELECT yr, count(*) n_claims, round(sum(cost*w)/1e9,1) total_bil_idr,
  round(avg(cost)) mean_cost, percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost
  FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY yr ORDER BY yr")
## arthroplasty + spine surgery cost trend vs all-MSK cost
A$surg_cost_year <- q("SELECT yr, round(sum(cost*w) FILTER(WHERE arth)/1e9,1) arth_bil,
  round(sum(cost*w) FILTER(WHERE spine)/1e9,1) spine_bil, round(sum(cost*w)/1e9,1) all_msk_bil,
  count(*) FILTER(WHERE arth) n_arth_claims FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY yr ORDER BY yr")
A$cost_setting <- q("SELECT CASE WHEN arth THEN 'Artroplasti (penggantian sendi)'
   WHEN spine THEN 'Bedah tulang belakang'
   WHEN img THEN 'Pencitraan lanjut (MRI/CT)'
   WHEN lvl='fkrtl_inp' THEN 'Rawat inap MSK (non-bedah)' ELSE 'Rawat jalan MSK (non-bedah)' END kategori,
   count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
   FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY 1 ORDER BY total_bil_idr DESC")
A$cbg_top <- q("SELECT cbg, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
  FROM mh WHERE src='FKRTL' AND cbg IS NOT NULL AND cbg<>'' GROUP BY cbg ORDER BY total_bil_idr DESC LIMIT 15")
## cost per arthroplasty episode per year
A$arth_cost_per_ep <- q(sprintf("WITH e AS (SELECT pid, d, sum(cost) c FROM mh WHERE %s AND cost IS NOT NULL AND d IS NOT NULL GROUP BY pid,d)
   SELECT EXTRACT(YEAR FROM d)::int yr, count(*) n_episodes, round(avg(c)) mean_cost_per_ep,
    percentile_cont(0.5) WITHIN GROUP (ORDER BY c) median_cost_per_ep
   FROM e GROUP BY 1 ORDER BY 1","arth"))
## Pareto (weighted cost concentration)
pc <- pt |> filter(!is.na(total_cost) & total_cost>0) |> arrange(desc(total_cost)) |>
  mutate(wc=total_cost*w, cum=cumsum(wc)/sum(wc), cump=cumsum(w)/sum(w))
A$pareto <- data.frame(top_pct=c(1,5,10,20),
  spend_share=sapply(c(.01,.05,.10,.20), function(p) round(100*pc$cum[which(pc$cump>=p)[1]],1)))
A$cost_total_bil <- round(sum(pt$total_cost*pt$w,na.rm=TRUE)/1e9,1)
A$arth_cost_total_bil <- round(sum(pt$arth_cost*pt$w,na.rm=TRUE)/1e9,1)
A$spine_cost_total_bil <- round(sum(pt$spine_cost*pt$w,na.rm=TRUE)/1e9,1)

## ===========================================================================
## Table 1 - sample characteristics (FKTP / FKRTL / Overall / General Pop) ====
## ===========================================================================
lg("Table 1 + General Pop genm")
ex("DROP TABLE IF EXISTS genm")
ex("CREATE TEMP TABLE genm AS SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
   \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov,
   (2024 - EXTRACT(YEAR FROM \"PSTV03\"::date))::int age
   FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
ex("ANALYZE genm")
gen <- q("SELECT chr, level, round(100.0*sum(w)/sum(sum(w)) OVER (PARTITION BY chr),1) pct, count(*) n FROM (
    SELECT w,'Jenis Kelamin' chr, CASE sex WHEN 1 THEN 'Laki-laki' WHEN 2 THEN 'Perempuan' END level FROM genm WHERE sex IN (1,2)
    UNION ALL SELECT w,'Kelompok Usia', CASE WHEN age<18 THEN '<18' WHEN age<40 THEN '18-39' WHEN age<60 THEN '40-59' ELSE '>=60' END FROM genm WHERE age BETWEEN 0 AND 110
    UNION ALL SELECT w,'Segmentasi (Membership)', CASE seg WHEN 1 THEN 'Bukan Pekerja' WHEN 2 THEN 'PBI APBN' WHEN 3 THEN 'PBI APBD' WHEN 4 THEN 'PBPU (Mandiri)' WHEN 5 THEN 'PPU' END FROM genm WHERE seg IN (1,2,3,4,5)
    UNION ALL SELECT w,'Kelas Rawat', CASE kelas WHEN 1 THEN 'Kelas I' WHEN 2 THEN 'Kelas II' WHEN 3 THEN 'Kelas III' END FROM genm WHERE kelas IN (1,2,3)
    UNION ALL SELECT w,'Pulau', CASE WHEN prov BETWEEN 11 AND 21 THEN 'Sumatera' WHEN prov BETWEEN 31 AND 36 THEN 'Jawa'
       WHEN prov BETWEEN 51 AND 53 THEN 'Bali-Nusra' WHEN prov BETWEEN 61 AND 65 THEN 'Kalimantan'
       WHEN prov BETWEEN 71 AND 76 THEN 'Sulawesi' WHEN prov>=81 THEN 'Maluku-Papua' END FROM genm WHERE prov IS NOT NULL
  ) z WHERE level IS NOT NULL GROUP BY chr, level")
A$genpop_dist <- gen |> rename(char=chr)
gp_n <- q("SELECT count(*) raw, round(sum(w)) wt FROM genm")
pt$island <- coalesce(prov_lu$island[match(pt$prov,prov_lu$prov)],"Tidak diketahui")
wdist <- function(df,var,lab){
  df |> filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing","Tidak diketahui")) |>
    count(level=as.character(.data[[var]]), wt=w, name="n") |>
    mutate(pct=round(100*n/sum(n),1), char=lab) |> select(char,level,pct) }
col_long <- function(df, with_grp){
  out <- bind_rows(wdist(df,"sex_lab","Jenis Kelamin"), wdist(df,"age_kat","Kelompok Usia"),
    wdist(df,"seg_lab","Segmentasi (Membership)"), wdist(df,"kelas_lab","Kelas Rawat"),
    wdist(df,"island","Pulau"))
  if(with_grp) out <- bind_rows(out, wdist(df,"grp","Kelompok Diagnostik"))
  out }
char_order <- c("Jenis Kelamin","Kelompok Usia","Segmentasi (Membership)","Kelas Rawat","Pulau","Kelompok Diagnostik")
o  <- col_long(pt,TRUE)    |> rename(Overall=pct)
ff <- col_long(filter(pt,any_fktp),TRUE)  |> rename(FKTP=pct)
fr <- col_long(filter(pt,any_fkrtl),TRUE) |> rename(FKRTL=pct)
gp <- gen |> transmute(char=chr, level, GeneralPop=pct)
A$table1 <- ff |> full_join(fr,by=c("char","level")) |> full_join(o,by=c("char","level")) |>
  full_join(gp,by=c("char","level")) |>
  mutate(char=factor(char,levels=char_order)) |> arrange(char, desc(Overall)) |>
  select(char,level,FKTP,FKRTL,Overall,GeneralPop)
A$table1_n <- data.frame(kolom=c("FKTP","FKRTL","Overall","GeneralPop"),
  wt=c(round(sum(pt$w[pt$any_fktp])), round(sum(pt$w[pt$any_fkrtl])), round(sum(pt$w)), as.numeric(gp_n$wt)),
  raw=c(sum(pt$any_fktp), sum(pt$any_fkrtl), nrow(pt), as.numeric(gp_n$raw)))

## ===========================================================================
## Pillar I - equity & representation vs general pop ==========================
## ===========================================================================
lg("I equity")
A$genpop_prov <- q("SELECT prov, count(*) raw, round(sum(w)) wt FROM genm WHERE prov IS NOT NULL GROUP BY prov")
A$genpop_seg  <- q("SELECT seg, count(*) raw, round(sum(w)) wt FROM genm WHERE seg IN (1,2,3,4,5) GROUP BY seg")
A$served_rate_prov <- A$geo_prov |> select(prov, prov_name, island, msk_wt=wt_pts) |>
  left_join(A$genpop_prov |> select(prov, genpop_wt=wt), by="prov") |>
  filter(!is.na(genpop_wt) & genpop_wt>0 & !is.na(prov_name)) |>
  mutate(rate_per100k=round(msk_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))
seg_lab_map <- c(`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU")
msk_seg <- pt |> filter(seg %in% 1:5) |> count(seg, wt=w, name="msk_wt")
A$ses_gradient <- msk_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt=wt), by="seg") |>
  mutate(segmen=seg_lab_map[as.character(seg)],
         pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"),
         rate_per1000=round(msk_wt/genpop_wt*1000,2)) |> arrange(desc(rate_per1000))
## ARTHROPLASTY served-rate by segment (the high-cost, equity-sensitive service)
arth_seg <- pt |> filter(seg %in% 1:5, any_arth) |> count(seg, wt=w, name="arth_wt")
A$ses_gradient_arth <- arth_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt=wt), by="seg") |>
  mutate(segmen=seg_lab_map[as.character(seg)],
         pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"),
         rate_per100k=round(arth_wt/genpop_wt*1e5,1)) |> arrange(desc(rate_per100k))
## ARTHROPLASTY served-rate per province (access map / deserts)
arth_prov <- pt |> filter(any_arth) |> count(prov, wt=w, name="arth_wt")
A$arth_rate_prov <- arth_prov |> left_join(prov_lu, by="prov") |>
  left_join(A$genpop_prov |> select(prov, genpop_wt=wt), by="prov") |>
  filter(!is.na(genpop_wt) & genpop_wt>0 & !is.na(prov_name)) |>
  mutate(rate_per100k=round(arth_wt/genpop_wt*1e5,1)) |> arrange(desc(rate_per100k))
A$repr_index <- A$table1 |> filter(!is.na(GeneralPop) & GeneralPop>0) |>
  mutate(repr=round(Overall/GeneralPop,2)) |> select(char,level,Overall,GeneralPop,repr)
A$served_rate_island <- A$served_rate_prov |> group_by(island) |>
  summarise(msk_wt=sum(msk_wt), genpop_wt=sum(genpop_wt), .groups="drop") |>
  mutate(rate_per100k=round(msk_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))

## ---- save A$pt LAST (after island col + all derived cols) ------------------
A$pt <- pt
## the bundle stays at analysis/musculoskeletal_jkn_aggregates.rds: paper-build/build_numbers_tables.R reads it there
saveRDS(A, file.path(OUT,"musculoskeletal_jkn_aggregates.rds"))
lg("SAVED bundle. DONE.")
dbDisconnect(con)
cat("\n== HEADLINES ==\n")
print(A$cohort_flow); print(A$strata_patient)
cat("arthroplasty volume/yr:\n"); print(A$arth_vol_year)
cat("spine volume/yr:\n"); print(A$spine_vol_year)
cat("arth site:\n"); print(A$arth_site)
cat("dx->arthroplasty:\n"); print(A$dx_to_arth)
cat("LBP imaging:\n"); print(A$lbp_imaging)
cat("gout continuity:\n"); print(A$gout_continuity)
cat("ra continuity:\n"); print(A$ra_continuity)
cat("retention:\n"); print(A$retention)
cat("excluded codes:\n"); print(A$excluded_codes)
cat("arth cost total (miliar):", A$arth_cost_total_bil, " all MSK (miliar):", A$cost_total_bil, "\n")
cat("DONE\n")
