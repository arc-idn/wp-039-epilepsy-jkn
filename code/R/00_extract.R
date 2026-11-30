## ==========================================================================
## NCD-Y-03  Epilepsy in JKN claims: DATABASE STEP (raw rows only, no analytic decisions)
##
## Who runs it: an authorised person, once, with read access to the BPJS Kesehatan sample database (BPJS_DB_NAME).
## The report does NOT need it; the report renders from the frozen aggregate tables. What this step adds is the raw rows
## that the engine (R/sql_engine/01_engine_epilepsy.R) used to clean and aggregate inside the database:
##   * pillar G of the report (comorbidity: Tables 44 and 45) is recomputed from data/raw/epilepsy_fkrtl_claims.csv.gz as
##     soon as that file exists (the "three or more conditions" row and the share denominators are corrected by it);
##   * the other files are the rest of what a full R port (01_clean.R, 02_tables.R) needs; they are written now so the
##     database is read once.
##
## Run from the analysis/ folder (or from RStudio with the project open):
##     Sys.setenv(PGPASSWORD = "<ask the data steward>")    # in the console only; never in a file
##     source("R/00_extract.R")
## Connection: the BPJS Kesehatan sample database (BPJS_DB_NAME), host/port/user from BPJS_DB_HOST / BPJS_DB_PORT / BPJS_DB_USER (defaults
## the database host, $BPJS_DB_PORT, $BPJS_DB_USER). The password is read by the PostgreSQL client library from PGPASSWORD or ~/.pgpass;
## this script never reads, prints or stores it. Every statement is a SELECT: nothing is written to the database.
##
## Which rows: the engine's own case pids. A patient is a case when any hospital (FKRTL) claim 2015-2024 carries G40 or
## G41 in FKL15A, FKL16, FKL17A or FKL18, or in SDX at a word start (the same SQL fragment as the engine, copied below).
## All hospital claims of those patients are written, so cleaning decisions (which claim counts, which diagnosis field)
## stay in R. Primary-care (FKTP) rows are those whose FKP15 is G40 or G41, for all patients, as the engine.
##
## Writes (data/raw/, patient-level: stays in this folder, never goes to a Research Hub card):
##   epilepsy_fkrtl_claims.csv.gz   all FKRTL claims 2015-2024 of the case pids, the columns the engine reads, with BOTH
##                                  amounts: fkl47 (claimed by the hospital) and fkl48 (verified by BPJS Kesehatan; edition 5)
##   epilepsy_fktp_rows.csv.gz      FKTP rows 2015-2024 whose FKP15 is G40 or G41 (all pids, as the engine)
##   member_latest.csv.gz           one row per member: the latest member_year (the general-membership reference)
##   member_case_geo.csv.gz         member rows of the analytic pids with member and facility province/district
##   counts.csv                     member_cohort, any_fkrtl_claim, and the patients with excluded seizure codes R56.0, R56.8
##   extract_log.csv                what was written, row counts, md5, the date
## Edition 5 (8 Nov 2026): every cost figure of the report is on the verified amount FKL48 (R/01_cost.R). The 7 Nov extract
## held FKL47 only. To add the FKL48 column without re-reading the other four files, run step 1 only (step 1 always runs):
##     Sys.setenv(ARC_EXTRACT_STEPS = "1"); source("R/00_extract.R")      # then extract_log.csv keeps its other rows
## Expected from the engine run of 5 September 2026: 9,467 case pids and 353,161 FKRTL claims; 2,590,751 members;
## 976,214 members with any FKRTL claim. The step stops if the first two differ (set ARC_ALLOW_DRIFT=1 to continue
## after a data refresh and report the new counts to the PI).
## ==========================================================================
suppressPackageStartupMessages({ library(DBI); library(RPostgres) })

## ---- work from analysis/ whatever the working directory is -----------------------------------------------
ROOT <- local({
  d <- normalizePath(getwd())
  while (!dir.exists(file.path(d, "data", "frozen")) || !dir.exists(file.path(d, "R"))) {
    p <- dirname(d)
    if (p == d) stop("Run this from inside the analysis folder of NCD-Y-03 (it holds data/, R/).")
    d <- p
  }
  d
})
setwd(ROOT)
RAW <- file.path("data", "raw"); dir.create(RAW, recursive = TRUE, showWarnings = FALSE)

## ---- connection: no password in the call; libpq takes PGPASSWORD or ~/.pgpass -------------------------------
con <- dbConnect(RPostgres::Postgres(),
  dbname = Sys.getenv("BPJS_DB_NAME"), host = Sys.getenv("BPJS_DB_HOST"),
  port = as.integer(Sys.getenv("BPJS_DB_PORT")), user = Sys.getenv("BPJS_DB_USER"))
q <- function(sql) dbGetQuery(con, sql)

## ---- the case definition fragment, copied from the engine (R/sql_engine/01_engine_epilepsy.R) -----------------
EPI_DX_BOOL <- "(upper(\"FKL15A\") ~ '^G4[01]' OR upper(\"FKL16\") ~ '^G4[01]' OR upper(\"FKL17A\") ~ '^G4[01]' OR upper(\"FKL18\") ~ '^G4[01]' OR upper(\"SDX\") ~ '(^|[^A-Z])G4[01]')"
CASE_PIDS <- paste0("SELECT DISTINCT (\"PSTV01\"::bigint)::text pid FROM reguler.fkrtl ",
                    "WHERE year BETWEEN 2015 AND 2024 AND ", EPI_DX_BOOL)

LOG <- data.frame(file = character(), rows = numeric(), md5 = character(), written = character())
save_gz <- function(df, name) {
  path <- file.path(RAW, name)
  con_gz <- gzfile(path, "w"); write.csv(df, con_gz, row.names = FALSE, na = ""); close(con_gz)
  LOG[nrow(LOG) + 1, ] <<- list(name, nrow(df), unname(tools::md5sum(path)), format(Sys.time(), "%Y-%m-%d %H:%M"))
  message(sprintf("wrote %s: %s rows", name, format(nrow(df), big.mark = ",")))
}

## ---- 1. all hospital claims of the case pids (raw columns; the engine's epirtl) -------------------------------
message("1/5 hospital claims of the case pids")
claims <- q(paste0("WITH cs AS (", CASE_PIDS, ")
  SELECT (f.\"PSTV01\"::bigint)::text pid, f.year::int AS year,
    f.\"PSTV05\"::int sex, f.\"PSTV03\"::date birth, f.\"PSTV07\"::int kelas, f.\"PSTV08\"::int seg,
    f.\"PSTV09\"::int prov, f.\"PSTV10\"::int kab, f.\"PSTV15\"::numeric w, f.\"PSTV18\"::int dyear,
    f.\"FKL03\"::date adm_date, f.\"FKL04\"::date dis_date, f.\"FKL05\" fkl05, f.\"FKL06\" fkl06,
    f.\"FKL07\"::int fkl07, f.\"FKL09\"::int fkl09, f.\"FKL10\"::int fkl10, f.\"FKL11\"::int fkl11, f.\"FKL14\"::int fkl14,
    f.\"FKL15A\" fkl15a, f.\"FKL16\" fkl16, f.\"FKL17A\" fkl17a, f.\"FKL18\" fkl18, f.\"FKL19A\" fkl19a,
    f.\"FKL23\"::int fkl23, f.\"FKL25\" fkl25, f.\"FKL26\" fkl26, f.\"FKL28\"::int fkl28, f.\"FKL47\"::numeric fkl47, f.\"FKL48\"::numeric fkl48,
    f.\"SDX\" sdx, f.\"FKP02\" fkp02
  FROM reguler.fkrtl f JOIN cs ON (f.\"PSTV01\"::bigint)::text = cs.pid
  WHERE f.year BETWEEN 2015 AND 2024
  ORDER BY pid, year, adm_date"))
n_case <- length(unique(claims$pid)); n_rows <- nrow(claims)
message(sprintf("   %s case pids, %s claims (engine run of 5 Sep 2026: 9,467 and 353,161)",
                format(n_case, big.mark = ","), format(n_rows, big.mark = ",")))
if ((n_case != 9467 || n_rows != 353161) && Sys.getenv("ARC_ALLOW_DRIFT") != "1")
  stop("Counts differ from the engine run of 5 Sep 2026 (", n_case, " pids, ", n_rows, " claims). ",
       "Report this to the PI; set ARC_ALLOW_DRIFT=1 only after a data refresh has been confirmed.")
message(sprintf("   amount above zero: FKL47 on %s claims, FKL48 on %s claims (the report counts a claim in cost only when its amount is above zero)",
                format(sum(claims$fkl47 > 0, na.rm = TRUE), big.mark = ","), format(sum(claims$fkl48 > 0, na.rm = TRUE), big.mark = ",")))
if (!any(claims$fkl48 > 0, na.rm = TRUE)) stop("FKL48 is empty in every claim; do not continue.")
save_gz(claims, "epilepsy_fkrtl_claims.csv.gz"); rm(claims)

## ---- 2. primary-care rows with an epilepsy diagnosis (the engine's fktp_union) ---------------------------------
STEPS <- strsplit(Sys.getenv("ARC_EXTRACT_STEPS", "1,2,3,4,5"), ",")[[1]]
if ("2" %in% STEPS) {
message("2/5 primary-care rows (FKTP)")
fktp_tabs <- q("SELECT table_name FROM information_schema.tables
  WHERE table_schema='reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name
fktp_sel <- function(tab) sprintf(
  "SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
     \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab,
     date_kap::date date_kap, upper(trim(\"FKP15\")) fkp15
   FROM reguler.%s WHERE EXTRACT(YEAR FROM date_kap) BETWEEN 2015 AND 2024
     AND upper(left(trim(\"FKP15\"),3)) ~ '^G4[01]'", tab)
FKTP_UNION <- paste(vapply(fktp_tabs, fktp_sel, ""), collapse = "\n  UNION ALL\n  ")
fktp <- q(FKTP_UNION)
save_gz(fktp[order(fktp$pid, fktp$date_kap), ], "epilepsy_fktp_rows.csv.gz"); rm(fktp)
}

## ---- 3. the general-membership reference (latest member_year of every member) -------------------------------------
if ("3" %in% STEPS) {
message("3/5 members, latest member_year")
mem <- q("SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid, member_year,
    \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov,
    \"PSTV03\"::date birth
  FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
save_gz(mem, "member_latest.csv.gz"); rm(mem)
}

## ---- 4. member rows of the analytic pids: member province/district and facility province/district --------------
if ("4" %in% STEPS) {
message("4/5 member and facility geography of the analytic pids")
geo <- q(paste0("WITH ids AS (SELECT pid FROM (", CASE_PIDS, ") a UNION SELECT pid FROM (", FKTP_UNION, ") b)
  SELECT (m.\"PSTV01\"::bigint)::text pid, m.member_year, m.\"PSTV09\"::int prov, m.\"PSTV10\"::int kab,
    m.\"PSTV13\"::int fkp_prov, m.\"PSTV14\"::int fkp_kab
  FROM reguler.member m JOIN ids ON (m.\"PSTV01\"::bigint)::text = ids.pid
  ORDER BY pid, member_year"))
save_gz(geo, "member_case_geo.csv.gz"); rm(geo)
}

## ---- 5. cohort-flow counts and the excluded adjacent seizure codes -------------------------------------------------
if ("5" %in% STEPS) {
message("5/5 counts")
cnt <- q("SELECT
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member) member_cohort,
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.fkrtl) any_fkrtl_claim,
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND
     (upper(\"FKL15A\") ~ '^R560' OR upper(\"FKL16\") ~ '^R560' OR upper(\"SDX\") ~ 'R560')) r560_febrile_pts,
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND
     (upper(\"FKL15A\") ~ '^R568' OR upper(\"FKL16\") ~ '^R568' OR upper(\"SDX\") ~ 'R568')) r568_convuls_nos_pts")
cnt[] <- lapply(cnt, as.numeric)
write.csv(cnt, file.path(RAW, "counts.csv"), row.names = FALSE)
message(sprintf("   members %s, with any FKRTL claim %s (engine run: 2,590,751 and 976,214)",
                format(cnt$member_cohort, big.mark = ","), format(cnt$any_fkrtl_claim, big.mark = ",")))
}

## a partial run keeps the log rows of the files it did not rewrite
LOGF <- file.path(RAW, "extract_log.csv")
if (file.exists(LOGF)) { old <- read.csv(LOGF, stringsAsFactors = FALSE); LOG <- rbind(old[!old$file %in% LOG$file, ], LOG) }
write.csv(LOG, LOGF, row.names = FALSE)
dbDisconnect(con)
message("Done. Re-render analysis/report_epilepsy_EN.qmd: pillar G is now recomputed from data/raw/.")
