## ==========================================================================
## NCD-Y-03 epilepsy, JKN claims. EXTERNAL ANCHOR GATE.
##
## Runs BEFORE any substantive estimate is trusted. Every published value it
## tests was transcribed into data/published_values.csv from the DJSN workbooks
## held read-only in the Dataverse tree, with the sheet and the column recorded.
## Tolerances are fixed in that file and are never widened here.
##
## What it tests, and why those three families:
##   A  national JKN membership, 2015 to 2023 ...... the denominator of every
##      served-prevalence rate in the report
##   B  provincial membership, 2015 ................ the geography the province
##      map and the province ranking rest on
##   C  entitlement ward class, 2015 ............... a member attribute that must
##      survive the weight if the weight is a member weight
##   D  national FKRTL visits, 2015 to 2023 ........ the claim-level weight that
##      every volume, cost and rate estimate scales by
##
## Three anchors are HELD OUT of the gate by declaration in the CSV and are
## computed afterwards, so the gate is not scored on every number it could see:
##   Sulawesi Selatan 2015 membership, ward class CII 2015, national RITL 2015.
##
## Run:  Rscript R/sql_engine/02_anchor_gate.R            (writes data/frozen/anchor/anchor.json + csv)
##       Rscript R/sql_engine/02_anchor_gate.R --probe    (corruption probe: the gate MUST fail)
## ==========================================================================
suppressPackageStartupMessages({
  library(DBI); library(RPostgres); library(dplyr); library(jsonlite)
})
# Run from the analysis/ folder: Rscript R/sql_engine/02_anchor_gate.R  (writes data/frozen/anchor/)
OUT <- "."; dir.create("data/frozen/anchor", recursive=TRUE, showWarnings=FALSE)
PROBE <- "--probe" %in% commandArgs(TRUE)

pv <- read.csv(file.path(OUT,"data/published_values.csv"), stringsAsFactors=FALSE)
con <- dbConnect(RPostgres::Postgres(), dbname = Sys.getenv("BPJS_DB_NAME"), host = Sys.getenv("BPJS_DB_HOST"), port = as.integer(Sys.getenv("BPJS_DB_PORT")),
                 user = Sys.getenv("BPJS_DB_USER"), password=Sys.getenv("BPJS_DB_PASSWORD"))
q <- function(sql) dbGetQuery(con, sql)

prov_lu <- tibble::tribble(~prov,~prov_name,
 11,"ACEH",12,"SUMATERA UTARA",13,"SUMATERA BARAT",14,"RIAU",15,"JAMBI",16,"SUMATERA SELATAN",
 17,"BENGKULU",18,"LAMPUNG",19,"KEPULAUAN BANGKA BELITUNG",21,"KEPULAUAN RIAU",31,"DKI JAKARTA",
 32,"JAWA BARAT",33,"JAWA TENGAH",34,"DAERAH ISTIMEWA YOGYAKARTA",35,"JAWA TIMUR",36,"BANTEN",
 51,"BALI",52,"NUSA TENGGARA BARAT",53,"NUSA TENGGARA TIMUR",61,"KALIMANTAN BARAT",
 62,"KALIMANTAN TENGAH",63,"KALIMANTAN SELATAN",64,"KALIMANTAN TIMUR",65,"KALIMANTAN UTARA",
 71,"SULAWESI UTARA",72,"SULAWESI TENGAH",73,"SULAWESI SELATAN",74,"SULAWESI TENGGARA",
 75,"GORONTALO",76,"SULAWESI BARAT",81,"MALUKU",82,"MALUKU UTARA",91,"PAPUA BARAT",94,"PAPUA")

## ---- sample side: rosters, ward class, province, FKRTL visits ------------
memyr <- q('SELECT "member_year" AS my, SUM("PSTV15") AS wt, COUNT(*) AS n
            FROM reguler.member GROUP BY 1 ORDER BY 1')
memcls <- q('SELECT "PSTV07" AS kls, SUM("PSTV15") AS wt, COUNT(*) AS n FROM reguler.member
             WHERE "member_year"=\'2015-2016\' GROUP BY 1')
memprov <- q('SELECT "PSTV09" AS prov, SUM("PSTV15") AS wt, COUNT(*) AS n FROM reguler.member
              WHERE "member_year"=\'2015-2016\' GROUP BY 1')
util <- q('SELECT year, "FKL10" AS setting, SUM("PSTV15") AS wt, COUNT(*) AS n
           FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2023 GROUP BY 1,2 ORDER BY 1,2')
dbDisconnect(con)

## member_year is a PERIOD label, not a year: 2015-2016, 2017-2018, 2019-2020,
## then single years 2021..2024. Map a published year onto the roster covering it.
roster_of <- function(y) {
  key <- if (y %in% c(2015,2016)) "2015-2016" else if (y %in% c(2017,2018)) "2017-2018" else
         if (y %in% c(2019,2020)) "2019-2020" else as.character(y)
  v <- memyr$wt[memyr$my==key]; if (length(v)) v[1] else NA_real_
}
prov_share <- { s <- sum(memprov$wt, na.rm=TRUE); setNames(memprov$wt/s*100, memprov$prov) }
cls_share  <- { k <- memcls[memcls$kls %in% 1:3,]; setNames(k$wt/sum(k$wt)*100, k$kls) }
## SECOND READING. A published BPJS table can be a PSTV15-weighted share or a share of
## record counts, and the two are not close. Recorded 2026-09-05 after two workers hit it
## independently. Both readings are computed for every share anchor and written to
## data/frozen/anchor/anchor_variants.csv, so which reading the published series follows is evidence
## rather than an assumption.
prov_share_raw <- { s <- sum(memprov$n, na.rm=TRUE); setNames(memprov$n/s*100, memprov$prov) }
cls_share_raw  <- { k <- memcls[memcls$kls %in% 1:3,]; setNames(k$n/sum(k$n)*100, k$kls) }
roster_raw <- function(y) {
  key <- if (y %in% c(2015,2016)) "2015-2016" else if (y %in% c(2017,2018)) "2017-2018" else
         if (y %in% c(2019,2020)) "2019-2020" else as.character(y)
  v <- memyr$n[memyr$my==key]; if (length(v)) v[1] else NA_real_
}
visits_raw <- function(y, lvl) {
  st <- if (lvl=="RJTL") 1 else if (lvl=="RITL") 2 else return(NA_real_)
  v <- util$n[util$year==y & util$setting==st]; if (length(v)) v[1] else NA_real_
}
visits <- function(y, lvl) {
  st <- if (lvl=="RJTL") 1 else if (lvl=="RITL") 2 else return(NA_real_)
  v <- util$wt[util$year==y & util$setting==st]; if (length(v)) v[1] else NA_real_
}

repro <- function(r) {
  if (r$reproducible != "yes") return(NA_real_)
  switch(r$family,
    membership_national_level = roster_of(r$year),
    membership_province_share = { cd <- prov_lu$prov[match(r$stratum, prov_lu$prov_name)]
                                  if (is.na(cd)) NA_real_ else unname(prov_share[as.character(cd)]) },
    membership_ward_class_share = unname(cls_share[as.character(c(CI=1,CII=2,CIII=3)[r$stratum])]),
    utilisation_national_level = visits(r$year, r$stratum),
    utilisation_rate_per_1000_members = visits(r$year, r$stratum)/roster_of(r$year)*1000,
    NA_real_)
}
pv$reproduced_value <- vapply(seq_len(nrow(pv)), function(i) repro(pv[i,]), numeric(1))

## ---- CORRUPTION PROBE ------------------------------------------------------
## A gate is only a gate if it can be shown to reject. The probe takes a gated
## anchor that currently sits INSIDE its declared band, moves its reproduced
## value to 1.5x the band, and reports whether the anchor's own verdict flips.
## A probe that leaves the verdict unchanged means the check is decorative.
PROBE_ID <- "B_MEMBER_PROVSHARE_2015_KALIMANTAN_BARAT"
if (PROBE) {
  i <- which(pv$anchor_id==PROBE_ID)
  tol <- as.numeric(pv$tolerance_pct[i])
  before_gap <- (pv$reproduced_value[i]-pv$published_value[i])/pv$published_value[i]*100
  before_in  <- abs(before_gap) <= tol
  pv$reproduced_value[i] <- pv$published_value[i] * (1 + (tol/100)*1.5)
  after_gap <- (pv$reproduced_value[i]-pv$published_value[i])/pv$published_value[i]*100
  cat("\n---- CORRUPTION PROBE ----\n")
  cat("target        :", PROBE_ID, "\n")
  cat("declared band : +/-", tol, "percent\n")
  cat("before        : gap", sprintf("%+.2f", before_gap), "percent -> within band:", before_in, "\n")
  cat("after         : gap", sprintf("%+.2f", after_gap), "percent -> within band:", abs(after_gap)<=tol, "\n")
  if (before_in && abs(after_gap) > tol) cat("PROBE RESULT  : the gate REJECTS the corrupted value. Check is live.\n\n")
  else cat("PROBE RESULT  : FAILED TO REJECT. The check is not a gate.\n\n")
}

pv$rel_diff_pct <- ifelse(is.na(pv$reproduced_value), NA_real_,
                          (pv$reproduced_value - pv$published_value)/pv$published_value*100)
pv$within_band <- ifelse(is.na(pv$rel_diff_pct) | pv$tolerance_pct=="" | is.na(pv$tolerance_pct),
                         NA, abs(pv$rel_diff_pct) <= as.numeric(pv$tolerance_pct))

gated <- pv[pv$gated=="yes",]
n_gated <- nrow(gated)
n_pass  <- sum(gated$within_band %in% TRUE)
verdict <- if (n_pass==n_gated) "PASS" else "FAIL"

held <- pv[pv$held_out=="yes",]

cat("\n================ EXTERNAL ANCHOR GATE ================\n")
cat("gated anchors:", n_gated, "  reproduced within band:", n_pass, "  VERDICT:", verdict, "\n\n")
for (f in unique(gated$family)) {
  g <- gated[gated$family==f,]
  cat(sprintf("  %-24s %2d/%2d within band, worst |gap| %.2f%%\n", f,
              sum(g$within_band %in% TRUE), nrow(g), max(abs(g$rel_diff_pct), na.rm=TRUE)))
}
cat("\n  held out of the gate (computed after the verdict):\n")
for (i in seq_len(nrow(held)))
  cat(sprintf("    %-34s published %14.0f  reproduced %14.0f  gap %+8.2f%%\n",
              held$anchor_id[i], held$published_value[i], held$reproduced_value[i], held$rel_diff_pct[i]))
cat("======================================================\n\n")

## ---- KNOWN DEFECT IN THE REFERENCE: the Papua transposition --------------
## Recorded 2026-09-05 from NCD-W-01 and confirmed independently by the coordinator
## in Dataverse "2. Region Based/DJSN/Dataset BPJS.xlsx": in 2022 and 2023 the DJSN
## membership column has PAPUA and PAPUA BARAT swapped. 2023 rows read Papua Barat
## population 1,246,162 with membership 4,744,095, and Papua population 4,744,805
## with membership 1,297,574; Papua Barat's membership equals Papua's population.
## The 2015 provincial share anchors carry the same swap, which is why those two
## provinces fail the share gate by +185 and -75 per cent. This block states it in
## the output so no downstream JKN work rediscovers it, and so a reader who
## cross-checks a province rate against the published file is not misled.
papua <- data.frame(
  province = c("PAPUA","PAPUA BARAT"),
  published_share_pct  = c(pv$published_value[pv$anchor_id=="B_MEMBER_PROVSHARE_2015_PAPUA"],
                           pv$published_value[pv$anchor_id=="B_MEMBER_PROVSHARE_2015_PAPUA_BARAT"]),
  sample_share_pct     = c(pv$reproduced_value[pv$anchor_id=="B_MEMBER_PROVSHARE_2015_PAPUA"],
                           pv$reproduced_value[pv$anchor_id=="B_MEMBER_PROVSHARE_2015_PAPUA_BARAT"]),
  population_2015      = c(3568544, 947245),
  verdict = c("published share too low; the sample share is the plausible one",
              "published share implies 352 per cent coverage of the province's own population"))
papua$published_implied_coverage_pct <- round(papua$published_share_pct/100*156790287/papua$population_2015*100,1)
papua$sample_implied_coverage_pct    <- round(papua$sample_share_pct/100*156790287/papua$population_2015*100,1)
cat("\n---- KNOWN DEFECT IN THE PUBLISHED REFERENCE ----\n")
print(papua[,c("province","published_implied_coverage_pct","sample_implied_coverage_pct","verdict")], row.names=FALSE)
cat("The published DJSN provincial series has Papua and Papua Barat transposed. Adjudicated\n",
    "against provincial population as an independent third source. This work does NOT anchor\n",
    "its provincial rates on the DJSN provincial column, so no estimate here inherits the swap.\n\n")
write.csv(papua, file.path(OUT,"data/frozen/anchor/anchor_papua_adjudication.csv"), row.names=FALSE)

## ---- BOTH READINGS, side by side ------------------------------------------
repro_raw <- function(r) {
  if (r$reproducible != "yes") return(NA_real_)
  switch(r$family,
    membership_national_level = roster_raw(r$year),
    membership_province_share = { cd <- prov_lu$prov[match(r$stratum, prov_lu$prov_name)]
                                  if (is.na(cd)) NA_real_ else unname(prov_share_raw[as.character(cd)]) },
    membership_ward_class_share = unname(cls_share_raw[as.character(c(CI=1,CII=2,CIII=3)[r$stratum])]),
    utilisation_national_level = visits_raw(r$year, r$stratum),
    utilisation_rate_per_1000_members = visits_raw(r$year, r$stratum)/roster_raw(r$year)*1000,
    NA_real_)
}
va <- pv
va$reproduced_weighted <- va$reproduced_value
va$reproduced_rawcount <- vapply(seq_len(nrow(va)), function(i) repro_raw(va[i,]), numeric(1))
va$gap_weighted_pct <- (va$reproduced_weighted - va$published_value)/va$published_value*100
va$gap_rawcount_pct <- (va$reproduced_rawcount - va$published_value)/va$published_value*100
va$closer_reading <- ifelse(is.na(va$gap_rawcount_pct) | is.na(va$gap_weighted_pct), NA_character_,
  ifelse(abs(va$gap_rawcount_pct) < abs(va$gap_weighted_pct), "record count", "PSTV15 weighted"))
write.csv(va[,c("anchor_id","family","year","stratum","published_value","reproduced_weighted",
                "reproduced_rawcount","gap_weighted_pct","gap_rawcount_pct","closer_reading",
                "tolerance_pct","gated","held_out")],
          file.path(OUT,"data/frozen/anchor/anchor_variants.csv"), row.names=FALSE)
shr <- va[va$family %in% c("membership_province_share","membership_ward_class_share") & !is.na(va$closer_reading),]
cat("\n---- WHICH READING DO THE PUBLISHED SHARES FOLLOW? ----\n")
cat("Share anchors where the PSTV15-weighted reading is closer :",
    sum(shr$closer_reading=="PSTV15 weighted"), "\n")
cat("Share anchors where the record-count reading is closer    :",
    sum(shr$closer_reading=="record count"), "\n")
for (f in unique(shr$family)) {
  g <- shr[shr$family==f,]
  cat(sprintf("  %-28s median |gap| weighted %6.2f%%  record count %6.2f%%\n", f,
      median(abs(g$gap_weighted_pct), na.rm=TRUE), median(abs(g$gap_rawcount_pct), na.rm=TRUE)))
}
cat("Written to data/frozen/anchor/anchor_variants.csv. The gate itself is scored on the weighted\n",
    "reading only; this table is evidence about which reading the published series follows.\n\n")

write.csv(pv, file.path(OUT,"data/frozen/anchor/anchor_table.csv"), row.names=FALSE)
write_json(list(
  verdict=verdict, probe=PROBE, checked_at=format(Sys.time(),"%Y-%m-%dT%H:%M:%S"),
  n_anchors=nrow(pv), n_gated=n_gated, n_gated_within_band=n_pass,
  n_held_out=nrow(held), n_not_reproducible=sum(pv$reproducible=="no"),
  by_family=lapply(split(gated, gated$family), function(g)
    list(n=nrow(g), within=sum(g$within_band %in% TRUE), worst_abs_gap_pct=max(abs(g$rel_diff_pct),na.rm=TRUE))),
  held_out=lapply(seq_len(nrow(held)), function(i) as.list(held[i,c("anchor_id","published_value","reproduced_value","rel_diff_pct","tolerance_pct")]))
), file.path(OUT,"data/frozen/anchor/anchor.json"), auto_unbox=TRUE, pretty=TRUE, digits=6)

if (verdict!="PASS") {
  cat("GATE FAILED. Substantive estimates that depend on the failing family are not trustworthy\n",
      "as levels. This is reported, not worked around.\n")
  quit(status=1)
}
cat("GATE PASSED.\n")
