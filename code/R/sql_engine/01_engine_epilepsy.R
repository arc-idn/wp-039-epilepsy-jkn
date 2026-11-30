## ==========================================================================
## Epilepsy in Indonesia's National Health Insurance (JKN)
## ENGINE: build on schema `reguler` (true 1% household sample -> unbiased trends
## + population rates). Case universe = any epilepsy dx G40 (all subtypes) or
## G41 (status epilepticus), scanned across FKL15A/FKL16/FKL17A/FKL18/SDX (FKRTL)
## and FKP15 (FKTP), 2015-2024. Weighted by PSTV15. Codebook-correct PSTV/FKL.
## Cloned from the Cataract/CKD engine; theme layer = treatment gap, status
## epilepticus, AED-continuity proxy, retention, pediatric/elderly.
## GOTCHAS APPLIED: (2) FKL15A is ENTIRELY NULL 2015-2016 -> the dx lives in
##   FKL16 those years, so the case scan COALESCEs FKL15A+FKL16+FKL17A+FKL18+SDX.
##   (4-char) G40 subtype (focal/generalized) lives in the DETAILED fields
##   (FKL16/FKL18/SDX/FKP15), not FKL15A (3-char) -> capture code4 from those.
##   Screening/adjacent seizure codes R56.0 (febrile) & R56.8 (convulsions NOS)
##   are EXCLUDED from the active denominator and reported separately.
## COST (edition 5, 8 Nov 2026): the cost column of table mh is the VERIFIED amount FKL48 (PI decision 7 Nov 2026); the engine
##   run of 5 Sep 2026 that wrote the frozen bundle summed FKL47, the amount claimed by the hospital. This change has NOT been run:
##   the report rebuilds the cost tables from the raw claims (R/01_cost.R) and checks that code against the frozen FKL47 tables.
## Read references/bpjs_codebook.md for field gotchas (casts, integer64+bit64,
##   na.rm, comorbidity=FKL15A+SDX, save A$pt LAST).
## ==========================================================================
suppressPackageStartupMessages({
  library(DBI); library(RPostgres); library(bit64); library(dplyr); library(tidyr); library(lubridate)
})
# Run from the analysis/ folder: Rscript R/sql_engine/01_engine_epilepsy.R  (writes epilepsy_jkn_aggregates.rds in analysis/, the path the paper-build script reads)
OUT <- "."; dir.create("outputs", showWarnings=FALSE)
LOG <- file.path(OUT,"outputs","engine.log")
if (!nzchar(Sys.getenv("BPJS_DB_PASSWORD"))) stop("Set PGPASSWORD in the environment first (never write it in a file).")
lg <- function(...) cat(sprintf("[%s] ", format(Sys.time(),"%H:%M:%S")), ..., "\n", file=LOG, append=TRUE)
cat("", file=LOG)
con <- dbConnect(RPostgres::Postgres(),
  dbname=Sys.getenv("BPJS_DB_NAME"), host=Sys.getenv("BPJS_DB_HOST"),
  port=as.integer(Sys.getenv("BPJS_DB_PORT")), user=Sys.getenv("BPJS_DB_USER"),
  password=Sys.getenv("BPJS_DB_PASSWORD"))   # password from the environment only (or ~/.pgpass), never in a file
q  <- function(sql) dbGetQuery(con, sql); ex <- function(sql) dbExecute(con, sql)
lg("connected")

## ---- SQL fragments (SWAP POINTS) -------------------------------------------
## Epilepsy active set = ICD-10 G40 (epilepsy, all subtypes) OR G41 (status
## epilepticus). regex ^G4[01]. Adjacent seizure codes R56.0 / R56.8 are NOT
## part of the case def (reported separately as an excluded/adjacent row).
nc <- function(col) sprintf("CASE WHEN upper(left(trim(%s),3)) ~ '^G4[01]' THEN upper(left(trim(%s),3)) END", col, col)
EPI_DX_FKRTL <- sprintf("COALESCE(%s,%s,%s,%s, substring(upper(\"SDX\") from 'G4[01]'))",
                        nc('"FKL15A"'), nc('"FKL17A"'), nc('"FKL16"'), nc('"FKL18"'))
EPI_DX_BOOL  <- "(upper(\"FKL15A\") ~ '^G4[01]' OR upper(\"FKL16\") ~ '^G4[01]' OR upper(\"FKL17A\") ~ '^G4[01]' OR upper(\"FKL18\") ~ '^G4[01]' OR upper(\"SDX\") ~ '(^|[^A-Z])G4[01]')"
## Status epilepticus (G41) at the CLAIM/row level (any dx field on that row).
STATUS_BOOL  <- "(upper(\"FKL15A\") ~ '^G41' OR upper(\"FKL16\") ~ '^G41' OR upper(\"FKL17A\") ~ '^G41' OR upper(\"FKL18\") ~ '^G41' OR upper(\"SDX\") ~ '(^|[^A-Z])G41')"
## 4-char subtype code (focal/generalized needs the 4th digit -> only in the
## DETAILED fields FKL16/FKL18/SDX; FKL15A is 3-char). Fallback to a 3-char stub.
CODE4_FKRTL  <- "COALESCE(substring(upper(\"FKL16\") from 'G4[01][0-9]'),
   substring(upper(\"FKL18\") from 'G4[01][0-9]'), substring(upper(\"SDX\") from 'G4[01][0-9]'),
   CASE WHEN upper(\"FKL15A\") ~ '^G41' OR upper(\"FKL17A\") ~ '^G41' THEN 'G41X'
        WHEN upper(\"FKL15A\") ~ '^G40' OR upper(\"FKL17A\") ~ '^G40' THEN 'G40X' END)"
## diagnostic subgroup (grank): 1 focal (G40.0/1/2), 2 generalized (G40.3/4),
## 3 status epilepticus (G41), 4 other/unspecified (G40.5-9 incl. dominant G40.9).
## min(grank) per patient -> a patient's specific syndrome type wins over both
## 'status' (an acute event, tracked separately as `status` bool) and unspecified.
grank <- function(c4) sprintf("CASE
   WHEN %1$s ~ '^G40[012]' THEN 1 WHEN %1$s ~ '^G40[34]' THEN 2
   WHEN %1$s ~ '^G41' THEN 3 WHEN %1$s ~ '^G40' THEN 4 ELSE 4 END", c4)
RANK_LAB <- c("Epilepsi Fokal (G40.0-2)","Epilepsi Umum (G40.3-4)",
              "Status Epileptikus (G41)","Epilepsi Lain/Tak Spesifik (G40.5-9)")
glab <- function(r) ifelse(!is.na(r) & r>=1 & r<=4, RANK_LAB[r], "Epilepsi Lain/Tak Spesifik (G40.5-9)")

## visit typology
VTYPE <- sprintf("CASE
   WHEN %s THEN 'Status epileptikus (episode darurat)'
   WHEN %s THEN 'Rawat epilepsi (diagnosis)'
   ELSE 'Lainnya (kontak peserta)' END", STATUS_BOOL, EPI_DX_BOOL)
## "strict" epilepsy encounter (seen FOR epilepsy) for LOS/quality
EPI_STRICT <- EPI_DX_BOOL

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
## Define case pids: scan reguler.fkrtl once, materialize the epilepsy visit
## universe into a TEMP table `mh` (restricted to the case pid set).
## ===========================================================================
lg("define case pids (reguler.fkrtl scan)")
ex("DROP TABLE IF EXISTS epipid")
ex(sprintf("CREATE TEMP TABLE epipid AS
  SELECT DISTINCT (\"PSTV01\"::bigint)::text pid
  FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND %s", EPI_DX_BOOL))
ex("CREATE INDEX ON epipid(pid)"); ex("ANALYZE epipid")
ncase <- as.numeric(q("SELECT count(*) n FROM epipid")$n); lg("case pids:", ncase)

## materialize all FKRTL claims of case pids (fast per-patient pillars)
lg("materialize epirtl (all fkrtl claims of cases)")
ex("DROP TABLE IF EXISTS epirtl")
ex("CREATE TEMP TABLE epirtl AS SELECT f.* FROM reguler.fkrtl f JOIN epipid p ON (f.\"PSTV01\"::bigint)::text=p.pid
    WHERE f.year BETWEEN 2015 AND 2024")
ex("CREATE INDEX ON epirtl((\"PSTV01\"::bigint))"); ex("ANALYZE epirtl")

## discover FKTP partitions for reguler (7)
fktp_tabs <- q("SELECT table_name FROM information_schema.tables
  WHERE table_schema='reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name
lg("fktp tables:", paste(fktp_tabs, collapse=","))
## FKTP epilepsy case rows (FKP15 dx G40/G41) for case pids
fktp_union <- paste(sprintf(
 "SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
    \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab, NULL::int dyear,
    EXTRACT(YEAR FROM date_kap)::int yr, 'FKTP' src, 'fktp' lvl, date_kap::date d, date_kap::date dis,
    NULL::numeric cost, NULL::int fkl14, NULL::int own, NULL::int htype, NULL::int poli, NULL::int sev, NULL::text cbg,
    upper(left(trim(\"FKP15\"),3)) code,
    COALESCE(substring(upper(\"FKP15\") from 'G4[01][0-9]'), CASE WHEN upper(\"FKP15\") ~ '^G41' THEN 'G41X' ELSE 'G40X' END) code4,
    'FKTP: layanan primer' vtype, true epi_strict, (upper(\"FKP15\") ~ '^G41') status
  FROM reguler.%s WHERE EXTRACT(YEAR FROM date_kap) BETWEEN 2015 AND 2024
    AND upper(left(trim(\"FKP15\"),3)) ~ '^G4[01]'", fktp_tabs), collapse="\n  UNION ALL\n  ")

lg("build temp mh")
ex("DROP TABLE IF EXISTS mh")
ex(sprintf("CREATE TEMP TABLE mh AS
WITH u AS (
  SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
    \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab, \"PSTV18\"::int dyear,
    year::int yr, 'FKRTL' src,
    CASE WHEN \"FKL10\"=2 THEN 'fkrtl_inp' ELSE 'fkrtl_out' END lvl,
    \"FKL03\"::date d, \"FKL04\"::date dis,
    CASE WHEN \"FKL48\">0 THEN \"FKL48\"::numeric END cost, \"FKL14\"::int fkl14,
    \"FKL07\"::int own, \"FKL09\"::int htype, \"FKL11\"::int poli, \"FKL23\"::int sev, upper(trim(\"FKL19A\")) cbg,
    %s code, %s code4, %s vtype, %s epi_strict, %s status
  FROM epirtl WHERE %s
  UNION ALL
  %s
)
SELECT u.*, %s grank FROM u",
  EPI_DX_FKRTL, CODE4_FKRTL, VTYPE, EPI_STRICT, STATUS_BOOL,
  EPI_DX_BOOL, fktp_union, grank("code4")))
ex("CREATE INDEX ON mh(pid)"); ex("CREATE INDEX ON mh(pid,d)"); ex("ANALYZE mh")
nmh <- q("SELECT count(*) n, count(DISTINCT pid) p FROM mh")
lg("mh rows:", nmh$n, " distinct pid:", nmh$p)
ex("DROP TABLE IF EXISTS mhpid"); ex("CREATE TEMP TABLE mhpid AS SELECT DISTINCT pid FROM mh")
ex("CREATE INDEX ON mhpid(pid)"); ex("ANALYZE mhpid")

A <- list()
A$meta <- list(built=as.character(Sys.time()),
  source="the BPJS Kesehatan sample database (BPJS_DB_NAME) schema reguler (sampel rumah tangga 1% - frame tak bias untuk tren & rate populasi)",
  case_def="Pasien epilepsi = >=1 klaim ICD-10 G40 (semua subtipe) ATAU G41 (status epileptikus) pada FKL15A/16/17A/18/SDX (FKRTL) atau FKP15 (FKTP), 2015-2024. Subtipe: fokal (G40.0-2), umum (G40.3-4), status (G41), lain/tak spesifik (G40.5-9).",
  excl_def="Kode kejang adjacent DIKELUARKAN dari denominator aktif dan dilaporkan terpisah: R56.0 (kejang demam) dan R56.8 (kejang NOS/tidak tergolongkan).",
  unspec_note="G40.9 (tak spesifik) mendominasi coding -> jalankan catatan sensitivitas definisi kasus / kode tak-spesifik (celah kapasitas diagnostik).",
  years="2015-2024", weight="PSTV15 (proyeksi nasional)", rank_lab=RANK_LAB,
  mh_rows=as.numeric(nmh$n), mh_pids=as.numeric(nmh$p), case_pids=ncase, fktp_tabs=fktp_tabs)

## ---- LAYER 0 cohort flow (STROBE) ------------------------------------------
lg("L0 cohort flow")
A$cohort_flow <- q(sprintf("SELECT
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member) member_cohort,
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.fkrtl) any_fkrtl_claim,
  (SELECT count(DISTINCT pid) FROM mh WHERE %s) epi_dx_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE status) status_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE src='FKTP') fktp_epi_pts,
  (SELECT count(*) FROM mhpid) analytic_cohort",
  "epi_strict AND src='FKRTL' AND code IS NOT NULL"))
## excluded adjacent seizure codes (separate, NOT in active denominator)
A$excluded_codes <- q("SELECT
  count(DISTINCT (\"PSTV01\"::bigint)::text) FILTER (WHERE upper(\"FKL15A\") ~ '^R560' OR upper(\"FKL16\") ~ '^R560' OR upper(\"SDX\") ~ 'R560') r560_febrile_pts,
  count(DISTINCT (\"PSTV01\"::bigint)::text) FILTER (WHERE upper(\"FKL15A\") ~ '^R568' OR upper(\"FKL16\") ~ '^R568' OR upper(\"SDX\") ~ 'R568') r568_convuls_nos_pts
  FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024")

## ---- PATIENT-LEVEL backbone ------------------------------------------------
lg("patient backbone")
pt <- q("SELECT pid, max(w) w, max(sex) sex, min(birth) birth, max(seg) seg, max(kelas) kelas,
  max(prov) prov, max(kab) kab, max(dyear) dyear, min(yr) first_yr, max(yr) last_yr,
  count(DISTINCT yr) n_years_active,
  count(*) FILTER (WHERE lvl='fktp') n_fktp,
  count(*) FILTER (WHERE lvl='fkrtl_out') n_rjtl,
  count(*) FILTER (WHERE lvl='fkrtl_inp') n_ritl,
  count(*) FILTER (WHERE status) n_status_claims,
  bool_or(status) any_status, bool_or(status AND lvl='fkrtl_inp') any_inp_status,
  count(DISTINCT d) FILTER (WHERE status) n_status_ep,
  sum(cost) total_cost, sum(cost) FILTER (WHERE status) status_cost, min(grank) primary_rank
  FROM mh GROUP BY pid")
lg("patients:", nrow(pt))
## bool_or() returns NULL when all rows are NULL -> coalesce status flags to FALSE.
pt <- pt |> mutate(across(c(any_status,any_inp_status), ~coalesce(.x, FALSE)),
  n_status_claims=coalesce(n_status_claims,0L), n_status_ep=coalesce(n_status_ep,0L))
pt <- pt |> mutate(grp=factor(glab(primary_rank),levels=RANK_LAB),
  age=first_yr-year(birth), age=ifelse(age<0|age>110,NA,age),
  age_kat=cut(age,c(-Inf,17,39,59,Inf),labels=c("<18","18-39","40-59",">=60")),
  sex_lab=recode(sex,`1`="Laki-laki",`2`="Perempuan",.default="Tidak diketahui"),
  seg_lab=recode(seg,`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU",.default="Missing"),
  pbi=case_when(seg %in% c(2,3)~"PBI (Disubsidi)", seg %in% c(1,4,5)~"Non-PBI", TRUE~"Missing"),
  kelas_lab=recode(kelas,`1`="Kelas I",`2`="Kelas II",`3`="Kelas III",.default="Missing"),
  ## care pathway: managed at FKTP only (ongoing AED refill proxy) vs reaching specialist
  care_path=case_when(n_fktp>0 & (n_rjtl+n_ritl)>0~"FKTP + spesialis (FKRTL)",
                      n_fktp>0~"FKTP saja (primer)",
                      (n_rjtl+n_ritl)>0~"Spesialis (FKRTL) saja", TRUE~"Lainnya"),
  visits_total=coalesce(n_fktp,0L)+coalesce(n_rjtl,0L)+coalesce(n_ritl,0L),
  any_inp=n_ritl>0, any_fktp=n_fktp>0, any_fkrtl=(n_rjtl+n_ritl)>0,
  ge2_fktp=n_fktp>=2)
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
## subtype trend (focal/generalized/status/unspecified per year)
A$subtype_year <- A$prev_year |> group_by(yr, grp) |>
  summarise(raw_pts=sum(raw_pts), wt_pts=sum(wt_pts), .groups="drop")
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
## THEME-SPECIFIC: status epilepticus / AED-continuity / retention / peds-elderly
## ===========================================================================
lg("Theme: status epilepticus indicators")
## a status EPISODE = one distinct status date per patient (FKRTL). Emergency /
## poor-control proxy. ED-entry share = poli IGD/UGD (7,14).
A$status_year <- q("WITH e AS (SELECT pid, d, max(w) w, bool_or(poli IN (7,14)) via_igd, bool_or(lvl='fkrtl_inp') inp
    FROM mh WHERE status AND d IS NOT NULL AND src='FKRTL' GROUP BY pid, d)
  SELECT EXTRACT(YEAR FROM d)::int yr, count(*) raw_episodes, round(sum(w)) wt_episodes,
   count(DISTINCT pid) raw_pts, round(100.0*count(*) FILTER(WHERE via_igd)/count(*),1) pct_via_igd,
   round(100.0*count(*) FILTER(WHERE inp)/count(*),1) pct_inpatient
  FROM e GROUP BY 1 ORDER BY 1")
## status CFR (in-hospital death, FKL14=3, among status inpatient episodes)
A$status_cfr <- q("SELECT count(*) n_inp, count(*) FILTER(WHERE fkl14=3) n_death,
  round(100.0*count(*) FILTER(WHERE fkl14=3)/NULLIF(count(*),0),2) cfr_pct
  FROM mh WHERE status AND lvl='fkrtl_inp'")
## status ED-entry overall share
A$status_ed <- q("WITH e AS (SELECT pid, d, bool_or(poli IN (7,14)) via_igd FROM mh WHERE status AND d IS NOT NULL AND src='FKRTL' GROUP BY pid,d)
  SELECT count(*) n_ep, count(*) FILTER(WHERE via_igd) n_igd, round(100.0*count(*) FILTER(WHERE via_igd)/NULLIF(count(*),0),1) pct_igd FROM e")

## AED-continuity PROXY (claims carry no drug names in reguler; primary-care
## contact intensity = ongoing pharmacotherapy proxy). FKTP epilepsy visits/yr.
lg("Theme: AED-continuity proxy")
A$aed_intensity_year <- q("WITH v AS (SELECT pid, yr, count(*) n FROM mh WHERE src='FKTP' GROUP BY pid, yr)
  SELECT yr, count(*) n_pt_years, round(avg(n)::numeric,2) mean_visits,
   percentile_cont(0.5) WITHIN GROUP (ORDER BY n) median_visits FROM v GROUP BY yr ORDER BY yr")

## retention / disengagement (epilepsy needs continuous care)
A$retention <- pt |> summarise(n=n(),
  median_years_active=median(n_years_active, na.rm=TRUE),
  pct_single_year=round(100*mean(n_years_active==1),1),
  pct_ge3_years=round(100*mean(n_years_active>=3),1),
  wt_pct_single=round(100*sum(w[n_years_active==1])/sum(w),1))
## pediatric / elderly share (weighted)
A$peds_elderly <- pt |> filter(!is.na(age)) |> summarise(
  n_raw=n(), wt=round(sum(w)),
  pct_peds=round(100*sum(w[age<18])/sum(w),1),
  pct_18_59=round(100*sum(w[age>=18 & age<60])/sum(w),1),
  pct_elderly=round(100*sum(w[age>=60])/sum(w),1),
  raw_peds=sum(age<18), raw_elderly=sum(age>=60))
## pediatric share by year (childhood-onset burden trend)
A$peds_year <- q("WITH v AS (SELECT pid, yr, max(w) w, min(EXTRACT(YEAR FROM d)::int - EXTRACT(YEAR FROM birth)::int) age
    FROM mh WHERE birth IS NOT NULL GROUP BY pid, yr)
  SELECT yr, round(sum(w) FILTER(WHERE age<18)) wt_peds, round(sum(w)) wt_all,
   round(100.0*sum(w) FILTER(WHERE age<18)/sum(w),1) pct_peds FROM v WHERE age BETWEEN 0 AND 110 GROUP BY yr ORDER BY yr")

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
  FROM (SELECT grank,(dis-d) los FROM mh WHERE lvl='fkrtl_inp' AND epi_strict AND dis IS NOT NULL AND d IS NOT NULL
        AND (dis-d) BETWEEN 0 AND 365) z GROUP BY grank ORDER BY grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$los_class <- q("SELECT kelas_rs, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los
  FROM (SELECT CASE WHEN htype IN (1,5,9) THEN 'RS Kelas A' WHEN htype IN (2,6,10) THEN 'RS Kelas B'
      WHEN htype IN (3,7,11) THEN 'RS Kelas C' WHEN htype IN (4,8,12) THEN 'RS Kelas D'
      WHEN htype=25 THEN 'Klinik' ELSE 'RS Khusus/Lain' END kelas_rs,
      (dis-d) los FROM mh WHERE lvl='fkrtl_inp' AND epi_strict AND dis IS NOT NULL AND d IS NOT NULL AND (dis-d) BETWEEN 0 AND 365) z
  GROUP BY kelas_rs ORDER BY n_inp DESC")
A$setting_split <- q("SELECT CASE WHEN lvl='fkrtl_inp' THEN 'Rawat Inap (RITL)' ELSE 'Rawat Jalan (RJTL)' END setting,
  count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' GROUP BY 1 ORDER BY wt DESC")
A$ownership <- q("SELECT CASE WHEN own=9 THEN 'Swasta' WHEN own BETWEEN 1 AND 8 THEN 'Publik' ELSE 'Lainnya' END owner,
  count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' GROUP BY 1 ORDER BY wt DESC")
A$emergency_year <- q("SELECT yr, count(*) FILTER(WHERE poli IN (7,14)) raw_igd, count(*) tot_fkrtl,
   round(sum(w) FILTER(WHERE poli IN (7,14))) wt_igd FROM mh WHERE src='FKRTL' GROUP BY yr ORDER BY yr") |>
  mutate(pct_igd=round(100*raw_igd/tot_fkrtl,1))
## severity distribution (FKL23 INA-CBG casemix severity level) for inpatient epilepsy.
## GOTCHA (ARC memory): BPJS FKL23 coding is 2=Ringan/Mild, 3=Sedang/Moderate,
## 4=Berat/Severe (NOT 1/2/3); FKL23=1 is the outpatient label. Map accordingly.
A$severity_dist <- q("SELECT CASE sev WHEN 2 THEN '2 (Ringan)' WHEN 3 THEN '3 (Sedang)' WHEN 4 THEN '4 (Berat)'
    ELSE 'Tidak tercatat' END severity, count(*) raw, round(sum(w)) wt
  FROM mh WHERE lvl='fkrtl_inp' AND epi_strict GROUP BY 1 ORDER BY 1") |>
  mutate(pct=round(100*raw/sum(raw),1))

## ---- PILLAR D: Inter - referral & connectivity -----------------------------
lg("D referral")
A$referral_rate_year <- q("SELECT year::int yr,
   round(100.0*count(*) FILTER(WHERE \"FKP02\" IS NOT NULL AND trim(\"FKP02\")<>'')/count(*),1) pct_via_fktp
   FROM epirtl WHERE year BETWEEN 2015 AND 2024 GROUP BY yr ORDER BY yr")
A$referrer_type <- q("SELECT \"FKL28\"::int code, count(*) raw FROM epirtl
   WHERE year BETWEEN 2015 AND 2024 AND \"FKL28\" IS NOT NULL AND \"FKL28\"<>98 GROUP BY 1 ORDER BY raw DESC") |>
  mutate(perujuk=recode(code,`1`="Puskesmas",`2`="Rumah Sakit",`3`="Klinik Pratama",`4`="Dokter Umum",
    `5`="Klinik Utama",`6`="Apotik",`7`="Dokter Gigi",`8`="Laboratorium",`9`="Pemerintah", .default="Lainnya"),
    pct=round(100*raw/sum(raw),1))
A$referral_geo <- q("SELECT
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"=\"FKL26\") same_kab,
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"<>\"FKL26\") cross_kab,
   count(*) FILTER(WHERE \"FKL05\"<>\"FKL25\") cross_prov, count(*) tot
   FROM epirtl WHERE year BETWEEN 2015 AND 2024 AND \"FKL25\" IS NOT NULL AND \"FKL25\"<>98")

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
  round(100.0*count(*) FILTER(WHERE fkl14=3)/count(*),3) cfr_pct FROM mh WHERE lvl='fkrtl_inp' AND epi_strict")
## continuity: median interval between successive epilepsy FKRTL visits (follow-up proxy)
A$visit_gap <- q("WITH g AS (SELECT pid, d - lag(d) OVER (PARTITION BY pid ORDER BY d) gap
     FROM mh WHERE src='FKRTL' AND d IS NOT NULL)
  SELECT count(*) n_gaps, round(percentile_cont(0.5) WITHIN GROUP (ORDER BY gap)) median_gap,
   round(100.0*count(*) FILTER(WHERE gap>365)/count(*),1) pct_gap_gt365 FROM g WHERE gap IS NOT NULL AND gap>0")
## 30-day readmission after an inpatient epilepsy stay (avoidable-admission / control proxy)
A$readmit <- q("WITH inp AS (SELECT pid, d, dis FROM mh WHERE lvl='fkrtl_inp' AND epi_strict AND d IS NOT NULL AND dis IS NOT NULL),
  nx AS (SELECT i.pid, i.dis, min(j.d) next_adm FROM inp i JOIN inp j ON i.pid=j.pid AND j.d>i.dis GROUP BY i.pid,i.dis)
  SELECT count(*) n_index, count(*) FILTER(WHERE next_adm-dis<=30) n_readmit30,
   round(100.0*count(*) FILTER(WHERE next_adm-dis<=30)/NULLIF(count(*),0),1) pct_readmit30 FROM nx")

## ---- PILLAR G: comorbidity (FKL15A + SDX) ----------------------------------
lg("G comorbidity")
N_EPI <- nrow(pt); A$n_epi_pts <- N_EPI
## CORRECTED 7 Nov 2026 (not run): condition shares are over the patients whose hospital claims were scanned (the case pids), not
## over every patient of the cohort; FKTP-only patients have no hospital claim history here (the old denominator was N_EPI = 10,360).
N_HOSP <- ncase; A$n_hosp_pts <- N_HOSP
cmd <- function(rx) sprintf("count(DISTINCT CASE WHEN dx ~ '^%1$s' OR sdx ~ '(^|[^A-Z])%1$s' THEN pid END)", rx)
A$comorbid <- q(sprintf("SELECT %s stroke, %s ht, %s dm, %s braintumor, %s headinj, %s mental, %s ihd, %s tb
  FROM (SELECT (f.\"PSTV01\"::bigint)::text pid, upper(f.\"FKL15A\") dx, upper(f.\"SDX\") sdx FROM epirtl f
        WHERE f.year BETWEEN 2015 AND 2024) f JOIN mhpid p USING (pid)",
   cmd('I6'),cmd('I1[0-5]'),cmd('E1[0-4]'),cmd('C7[01]|D33|D43'),cmd('S0[0-9]|T90'),cmd('F0[0-9]|F2|F3'),cmd('I2[0-5]'),cmd('A1[5-9]'))) |>
  tidyr::pivot_longer(everything(), names_to="key", values_to="n_pts") |>
  mutate(komorbid=recode(key, stroke="Stroke (I60-69)", ht="Hipertensi (I10-15)",
    dm="Diabetes (E10-14)", braintumor="Tumor/Neoplasma Otak (C70-71/D33/D43)", headinj="Cedera Kepala (S00-09/T90)",
    mental="Gangguan Jiwa (F0/F2/F3)", ihd="Penyakit Jantung Iskemik (I20-25)", tb="Tuberkulosis (A15-19)"),
    n_pts=as.numeric(n_pts), pct=round(100*n_pts/N_HOSP,1)) |> arrange(desc(n_pts)) |> select(komorbid,n_pts,pct)
## CORRECTED 7 Nov 2026 (not run): each term is wrapped in coalesce(...,0). A missing field is not a diagnosis; before the
## correction a NULL term made ncc NULL and the CASE below filed the patient under 3+ (the 15.3 per cent of edition 2 was in part that artefact).
A$comorbid_count <- q("WITH c AS (
  SELECT (f.\"PSTV01\"::bigint)::text pid,
   coalesce(max((coalesce(f.\"FKL15A\" ~ '^I6',false) OR coalesce(f.\"SDX\" ~ '(^|[^A-Z])I6',false))::int),0)+
   coalesce(max((coalesce(f.\"FKL15A\" ~ '^I1[0-5]',false) OR coalesce(f.\"SDX\" ~ '(^|[^A-Z])I1[0-5]',false))::int),0)+
   coalesce(max((coalesce(f.\"FKL15A\" ~ '^E1[0-4]',false) OR coalesce(f.\"SDX\" ~ '(^|[^A-Z])E1[0-4]',false))::int),0)+
   coalesce(max((coalesce(f.\"FKL15A\" ~ '^F0|^F2|^F3',false) OR coalesce(f.\"SDX\" ~ '(^|[^A-Z])F0|(^|[^A-Z])F2|(^|[^A-Z])F3',false))::int),0)+
   coalesce(max((coalesce(f.\"FKL15A\" ~ '^I2[0-5]',false) OR coalesce(f.\"SDX\" ~ '(^|[^A-Z])I2[0-5]',false))::int),0) ncc
  FROM epirtl f JOIN mhpid p ON (f.\"PSTV01\"::bigint)::text=p.pid
  WHERE f.year BETWEEN 2015 AND 2024 GROUP BY 1)
  SELECT CASE WHEN ncc=0 THEN '0' WHEN ncc=1 THEN '1' WHEN ncc=2 THEN '2' ELSE '3+' END n_komorbid,
   count(*) n_pts FROM c GROUP BY 1 ORDER BY 1") |>
  mutate(n_pts=as.numeric(n_pts), pct=round(100*n_pts/sum(n_pts),1))

## ---- PILLAR H: economics ----------------------------------------------------
lg("H economics")
A$cost_year <- q("SELECT yr, count(*) n_claims, round(sum(cost*w)/1e9,1) total_bil_idr,
  round(avg(cost)) mean_cost, percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost
  FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY yr ORDER BY yr")
## status-epilepticus cost trend vs all-epilepsy cost
A$cost_status_year <- q("SELECT yr, round(sum(cost*w) FILTER(WHERE status)/1e9,2) status_bil,
  round(sum(cost*w)/1e9,2) all_epi_bil, count(*) FILTER(WHERE status) n_status_claims
  FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY yr ORDER BY yr")
A$cost_setting <- q("SELECT CASE WHEN status AND lvl='fkrtl_inp' THEN 'Status epileptikus (rawat inap)'
   WHEN status THEN 'Status epileptikus (rawat jalan/IGD)'
   WHEN lvl='fkrtl_inp' THEN 'Rawat inap epilepsi (non-status)' ELSE 'Rawat jalan epilepsi' END kategori,
   count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
   FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY 1 ORDER BY total_bil_idr DESC")
A$cbg_top <- q("SELECT cbg, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
  FROM mh WHERE src='FKRTL' AND cbg IS NOT NULL AND cbg<>'' GROUP BY cbg ORDER BY total_bil_idr DESC LIMIT 15")
## cost per status-epilepticus episode per year
A$status_cost_per_ep <- q("WITH e AS (SELECT pid, d, sum(cost) c FROM mh WHERE status AND cost IS NOT NULL AND d IS NOT NULL GROUP BY pid,d)
   SELECT EXTRACT(YEAR FROM d)::int yr, count(*) n_episodes, round(avg(c)) mean_cost_per_ep,
    percentile_cont(0.5) WITHIN GROUP (ORDER BY c) median_cost_per_ep
   FROM e GROUP BY 1 ORDER BY 1")
## Pareto (weighted cost concentration)
pc <- pt |> filter(!is.na(total_cost) & total_cost>0) |> arrange(desc(total_cost)) |>
  mutate(wc=total_cost*w, cum=cumsum(wc)/sum(wc), cump=cumsum(w)/sum(w))
A$pareto <- data.frame(top_pct=c(1,5,10,20),
  spend_share=sapply(c(.01,.05,.10,.20), function(p) round(100*pc$cum[which(pc$cump>=p)[1]],1)))
A$cost_total_bil <- round(sum(pt$total_cost*pt$w,na.rm=TRUE)/1e9,1)
A$status_cost_total_bil <- round(sum(pt$status_cost*pt$w,na.rm=TRUE)/1e9,1)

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
A$served_rate_prov <- A$geo_prov |> select(prov, prov_name, island, served_wt=wt_pts) |>
  left_join(A$genpop_prov |> select(prov, genpop_wt=wt), by="prov") |>
  filter(!is.na(genpop_wt) & genpop_wt>0 & !is.na(prov_name)) |>
  mutate(rate_per100k=round(served_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))
seg_lab_map <- c(`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU")
epi_seg <- pt |> filter(seg %in% 1:5) |> count(seg, wt=w, name="served_wt")
A$ses_gradient <- epi_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt=wt), by="seg") |>
  mutate(segmen=seg_lab_map[as.character(seg)],
         pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"),
         rate_per1000=round(served_wt/genpop_wt*1000,2)) |> arrange(desc(rate_per1000))
## SPECIALIST (FKRTL) epilepsy access by segment - the harder-access, equity-sensitive service
spec_seg <- pt |> filter(seg %in% 1:5, any_fkrtl) |> count(seg, wt=w, name="spec_wt")
A$ses_gradient_spec <- spec_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt=wt), by="seg") |>
  mutate(segmen=seg_lab_map[as.character(seg)],
         pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"),
         rate_per100k=round(spec_wt/genpop_wt*1e5,1)) |> arrange(desc(rate_per100k))
## SPECIALIST (FKRTL) epilepsy served-rate per province (specialist-access map / deserts)
spec_prov <- pt |> filter(any_fkrtl) |> count(prov, wt=w, name="spec_wt")
A$spec_rate_prov <- spec_prov |> left_join(prov_lu, by="prov") |>
  left_join(A$genpop_prov |> select(prov, genpop_wt=wt), by="prov") |>
  filter(!is.na(genpop_wt) & genpop_wt>0 & !is.na(prov_name)) |>
  mutate(rate_per100k=round(spec_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))
A$repr_index <- A$table1 |> filter(!is.na(GeneralPop) & GeneralPop>0) |>
  mutate(repr=round(Overall/GeneralPop,2)) |> select(char,level,Overall,GeneralPop,repr)
A$served_rate_island <- A$served_rate_prov |> group_by(island) |>
  summarise(served_wt=sum(served_wt), genpop_wt=sum(genpop_wt), .groups="drop") |>
  mutate(rate_per100k=round(served_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))
## age-standardised served-rate by segment (direct standardisation to general-pop age structure)
lg("I7 age-standardised")
genm_age_seg <- q("SELECT seg, CASE WHEN age<18 THEN '<18' WHEN age<40 THEN '18-39' WHEN age<60 THEN '40-59' ELSE '>=60' END ak,
   round(sum(w)) wt FROM genm WHERE seg IN (1,2,3,4,5) AND age BETWEEN 0 AND 110 GROUP BY 1,2")
genm_age_std <- q("SELECT CASE WHEN age<18 THEN '<18' WHEN age<40 THEN '18-39' WHEN age<60 THEN '40-59' ELSE '>=60' END ak,
   round(sum(w)) wt FROM genm WHERE age BETWEEN 0 AND 110 GROUP BY 1")
epi_age_seg <- pt |> filter(seg %in% 1:5, !is.na(age_kat)) |> count(seg, ak=as.character(age_kat), wt=w, name="served_wt")
std_w <- genm_age_std |> mutate(sw=wt/sum(wt)) |> select(ak, sw)
A$age_std_seg <- epi_age_seg |> left_join(genm_age_seg |> select(seg, ak, genpop_wt=wt), by=c("seg","ak")) |>
  filter(!is.na(genpop_wt) & genpop_wt>0) |>
  mutate(rate=served_wt/genpop_wt) |> left_join(std_w, by="ak") |>
  group_by(seg) |> summarise(std_rate_per1000=round(sum(rate*sw, na.rm=TRUE)*1000,2), .groups="drop") |>
  mutate(segmen=seg_lab_map[as.character(seg)], pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI")) |>
  arrange(desc(std_rate_per1000))

## ---- save A$pt LAST (after island col + all derived cols) ------------------
A$pt <- pt
saveRDS(A, file.path(OUT,"epilepsy_jkn_aggregates.rds"))
lg("SAVED bundle. DONE.")
dbDisconnect(con)
cat("\n== HEADLINES ==\n")
print(A$cohort_flow); print(A$strata_patient)
cat("excluded (R56):\n"); print(A$excluded_codes)
cat("status/yr:\n"); print(A$status_year)
cat("status CFR:\n"); print(A$status_cfr); print(A$status_ed)
cat("AED intensity/yr:\n"); print(A$aed_intensity_year)
cat("retention:\n"); print(A$retention)
cat("peds/elderly:\n"); print(A$peds_elderly)
cat("severity:\n"); print(A$severity_dist)
cat("readmit30:\n"); print(A$readmit)
cat("ses_gradient:\n"); print(A$ses_gradient)
cat("age-std seg:\n"); print(A$age_std_seg)
cat("epi cost total (miliar):", A$cost_total_bil, " status (miliar):", A$status_cost_total_bil, "\n")
cat("prev_year_total:\n"); print(A$prev_year_total)
cat("DONE\n")
