# Step 3. Loads the analysis objects. The 65 aggregate tables of the engine (list A) come from epilepsy_jkn_aggregates.rds, which stays in the
# analysis folder because another script of the folder reads it from there. The comorbidity tables are recomputed from the raw hospital claims in
# data/raw/ and checked against the engine's per-condition counts. Every cost table is rebuilt from the same raw claims on the verified amount
# (FKL48) by R/01_cost.R, after the same code on the claimed amount (FKL47) has reproduced the frozen cost tables exactly. The anchor gate result
# (89 published DJSN values) is read from data/frozen/anchor/. The Indonesian labels of the engine are turned into English (labels only;
# grouping and weights are not touched).
# Reads epilepsy_jkn_aggregates.rds, data/frozen/anchor/, data/raw/epilepsy_fkrtl_claims.csv.gz, R/comorbidity.R, R/01_cost.R; writes nothing.

A  <- readRDS("epilepsy_jkn_aggregates.rds")
fix64 <- function(x){
  if(is.data.frame(x)){ x[] <- lapply(x, function(c) if(inherits(c,"integer64")) as.numeric(c) else c); x }
  else if(is.list(x)) lapply(x, fix64)
  else if(inherits(x,"integer64")) as.numeric(x) else x }
A  <- fix64(A)

## ---- Pillar G: comorbidity on its correct denominator --------------------------------------------------------------
## The engine counted conditions over the patients whose hospital claims it scanned (N_HOSP = 9,467, the case patients) but
## divided the comorbidity table by all 10,360 patients of the cohort, and a missing diagnosis field made a patient "three or more"
## in the count table. The raw hospital claims recompute both tables here, and the per-condition counts are checked against the engine.
source("R/comorbidity.R")
N_HOSP <- A$meta$case_pids                       # patients with at least one hospital (FKRTL) claim
RAWCL  <- "data/raw/epilepsy_fkrtl_claims.csv.gz"
if (!file.exists(RAWCL)) stop("Missing ", RAWCL, ": the comorbidity and cost tables need the raw hospital claims (R/00_extract.R, README.md section 2).")
cl <- read.csv(RAWCL, colClasses = c(pid = "character", fkl15a = "character", sdx = "character"),
               na.strings = "")[, c("pid", "fkl15a", "sdx")]
g  <- comorbidity_from_claims(cl)
chk <- merge(A$comorbid[, c("komorbid", "n_pts")], g$comorbid[, c("komorbid", "n_pts")], by = "komorbid", suffixes = c("_engine", "_raw"))
if (nrow(chk) != nrow(A$comorbid) || any(chk$n_pts_engine != chk$n_pts_raw))
  stop("The raw claims do not reproduce the engine's per-condition patient counts; do not render until this is explained.")
if (g$n_hosp != N_HOSP) stop("The raw claims hold ", g$n_hosp, " patients, the engine ", N_HOSP, ".")
A$comorbid_count_engine <- A$comorbid_count     # the engine's printed count table (kept for the revision history)
A$comorbid_engine <- A$comorbid
A$comorbid <- g$comorbid; A$comorbid_count <- g$comorbid_count
rm(cl, g, chk)

## ---- Pillar H: every cost figure on the VERIFIED amount (FKL48) ------------------------------------------------------
## The engine summed FKL47, the amount claimed by the hospital. The raw claims now carry both amounts. R/01_cost.R rebuilds the
## cost objects from them; first on FKL47, where the result must equal the frozen engine tables (parity), then on FKL48.
source("R/01_cost.R")
COST_FIELDS <- c("cost_year", "cost_status_year", "cost_setting", "cbg_top", "status_cost_per_ep", "pareto", "cost_total_bil", "status_cost_total_bil")
cl_all <- read.csv(RAWCL, na.strings = "", colClasses = c(pid = "character", fkl15a = "character", fkl16 = "character",
                   fkl17a = "character", fkl18 = "character", fkl19a = "character", sdx = "character"))
if (!"fkl48" %in% names(cl_all))
  stop("data/raw/epilepsy_fkrtl_claims.csv.gz has no fkl48 column (the 7 November extract held FKL47 only). Run R/00_extract.R ",
       "with PGPASSWORD set (README.md section 2, step 1 is enough); the report then prices every claim at the verified amount.")
PAR <- check_parity(cost_tables(cl_all, "fkl47", A), A)
if (!all(PAR$ok)) stop("The cost code on FKL47 does not return the engine's frozen tables: ", paste(PAR$object[!PAR$ok], collapse = ", "))
OLD <- A[COST_FIELDS]                                # the claimed-amount tables of the engine run, kept for the revision row
C48 <- cost_tables(cl_all, "fkl48", A)
A[COST_FIELDS] <- C48[COST_FIELDS]
NEW <- C48[COST_FIELDS]                              # the verified-amount tables with the engine's category labels (A is relabelled in English below)
A$pt$total_cost  <- C48$pt_cost$total_cost[match(A$pt$pid, C48$pt_cost$pid)]
A$pt$status_cost <- C48$pt_cost$status_cost[match(A$pt$pid, C48$pt_cost$pid)]
CV <- cost_claimed_verified(cl_all)
rm(cl_all)

## ---- the numbers quoted in the cost sentences (all from the tables above, so the text follows the amount) ---------------
f0 <- function(x) formatC(round(x), format = "d", big.mark = ",")
f1 <- function(x) formatC(x, format = "f", digits = 1)
words <- c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten", "eleven", "twelve")
nw <- function(n) if (n >= 1 && n <= 12) words[n] else f0(n)
## a per cent as the nearest simple fraction when it is within 2.5 points of one, else the per cent itself
fw <- function(p) {
  tb <- c("a tenth" = 10, "a sixth" = 100 / 6, "a fifth" = 20, "a quarter" = 25, "a third" = 100 / 3, "two fifths" = 40, "half" = 50,
          "three fifths" = 60, "two thirds" = 200 / 3, "three quarters" = 75, "four fifths" = 80)
  i <- which.min(abs(tb - p)); if (abs(tb[i] - p) <= 2.5) names(tb)[i] else paste0(f0(p), " per cent")
}
K_NS <- "Rawat inap epilepsi (non-status)"; K_OP <- "Rawat jalan epilepsi"
K_SI <- "Status epileptikus (rawat inap)"; K_SO <- "Status epileptikus (rawat jalan/IGD)"
KNAME <- c(K_NS = "non-status inpatient care", K_OP = "outpatient care", K_SI = "status epilepticus inpatient", K_SO = "status outpatient")
names(KNAME) <- c(K_NS, K_OP, K_SI, K_SO)
PRICE <- 1.25                                          # the general price level rise 2015 to 2024 quoted in the text ("roughly a quarter")
cost_figs <- function(T, A) {                          # the headline cost figures of the text, from one set of cost tables
  cs <- T$cost_setting; cy <- T$cost_year; sy <- T$cost_status_year; se <- T$status_cost_per_ep; pa <- T$pareto
  g <- function(k, col) { v <- cs[[col]][cs$kategori == k]; if (length(v)) v else NA_real_ }
  y <- function(t, yr, col) t[[col]][t$yr == yr]
  ptn <- A$prev_year_total$wt_pts; names(ptn) <- A$prev_year_total$yr
  inp <- cs$kategori %in% c(K_NS, K_SI)
  c(`Spend in 2015, IDR bn` = y(cy, 2015, "total_bil_idr"), `Spend in 2024, IDR bn` = y(cy, 2024, "total_bil_idr"),
    `Spend 2015 to 2024, all categories, IDR bn` = sum(cs$total_bil_idr),
    `Mean cost per claim in 2015, IDR` = y(cy, 2015, "mean_cost"), `Mean cost per claim in 2024, IDR` = y(cy, 2024, "mean_cost"),
    `Median cost per claim in 2015, IDR` = y(cy, 2015, "median_cost"), `Median cost per claim in 2024, IDR` = y(cy, 2024, "median_cost"),
    `Spend per served patient in 2015, IDR` = round(y(cy, 2015, "total_bil_idr") * 1e9 / ptn[["2015"]]),
    `Spend per served patient in 2024, IDR` = round(y(cy, 2024, "total_bil_idr") * 1e9 / ptn[["2024"]]),
    `Non-status inpatient spend, IDR bn` = g(K_NS, "total_bil_idr"), `Outpatient spend, IDR bn` = g(K_OP, "total_bil_idr"),
    `Status epilepticus inpatient spend, IDR bn` = g(K_SI, "total_bil_idr"), `Status outpatient spend, IDR bn` = g(K_SO, "total_bil_idr"),
    `Inpatient share of spend, per cent` = round(100 * sum(cs$total_bil_idr[inp]) / sum(cs$total_bil_idr), 1),
    `Share of spend of the top 1 per cent of patients, per cent` = pa$spend_share[pa$top_pct == 1],
    `Share of spend of the top 5 per cent of patients, per cent` = pa$spend_share[pa$top_pct == 5],
    `Share of spend of the top 10 per cent of patients, per cent` = pa$spend_share[pa$top_pct == 10],
    `Status epilepticus spend in 2015, IDR bn` = y(sy, 2015, "status_bil"), `Status epilepticus spend in 2024, IDR bn` = y(sy, 2024, "status_bil"),
    `Status share of spend in 2015, per cent` = round(100 * y(sy, 2015, "status_bil") / y(sy, 2015, "all_epi_bil"), 1),
    `Status share of spend in 2024, per cent` = round(100 * y(sy, 2024, "status_bil") / y(sy, 2024, "all_epi_bil"), 1),
    `Mean cost per status episode in 2015, IDR` = y(se, 2015, "mean_cost_per_ep"), `Mean cost per status episode in 2024, IDR` = y(se, 2024, "mean_cost_per_ep"),
    `Median cost per status episode in 2015, IDR` = y(se, 2015, "median_cost_per_ep"), `Median cost per status episode in 2018, IDR` = y(se, 2018, "median_cost_per_ep"),
    `Median cost per status episode in 2024, IDR` = y(se, 2024, "median_cost_per_ep"),
    `Claims with an amount in 2015` = y(cy, 2015, "n_claims"), `Claims with an amount in 2024` = y(cy, 2024, "n_claims"))
}
cy0 <- A$cost_year; cs0 <- A$cost_setting; sy0 <- A$cost_status_year; se0 <- A$status_cost_per_ep; pa0 <- A$pareto
gv  <- function(k, col) { v <- cs0[[col]][cs0$kategori == k]; if (length(v)) v else NA_real_ }
yv  <- function(t, yr, col) t[[col]][t$yr == yr]
ptw <- A$prev_year_total$wt_pts[match(cy0$yr, A$prev_year_total$yr)]
tot_bn   <- sum(cs0$total_bil_idr)
inp_k    <- cs0$kategori %in% c(K_NS, K_SI)
sp_ratio <- yv(cy0, 2024, "total_bil_idr") / yv(cy0, 2015, "total_bil_idr")             # spend 2024 over 2015
mean_nom <- yv(cy0, 2024, "mean_cost") / yv(cy0, 2015, "mean_cost")                     # mean claim 2024 over 2015, nominal
med_nom  <- yv(cy0, 2024, "median_cost") / yv(cy0, 2015, "median_cost")                 # median claim 2024 over 2015, nominal
pp       <- function(k) pa0$spend_share[pa0$top_pct == k]
## the blocks of spend, largest first (the sentence follows the order of the table)
ordc <- cs0[order(-cs0$total_bil_idr), ]
nmc  <- unname(KNAME[ordc$kategori]); nmc[1] <- paste0(toupper(substr(nmc[1], 1, 1)), substring(nmc[1], 2))
blocks <- paste0(nmc[1], " is the largest block at ", f0(ordc$total_bil_idr[1]), " billion from ", f0(ordc$n_claims[1]), " claims",
  paste0(vapply(seq_len(nrow(ordc))[-c(1, nrow(ordc))], function(i) paste0(", ", nmc[i], " ", f0(ordc$total_bil_idr[i]), " billion from ", f0(ordc$n_claims[i]), " claims"), ""), collapse = ""),
  " and ", tolower(nmc[nrow(ordc)]), " ", f0(ordc$total_bil_idr[nrow(ordc)]), " billion")
## status episodes: the median collapse, located from the table (first year after 2015 below half the 2015 median)
med <- setNames(se0$median_cost_per_ep, se0$yr); mea <- setNames(se0$mean_cost_per_ep, se0$yr)
y_low <- se0$yr[se0$yr > 2015 & se0$median_cost_per_ep < 0.5 * med[["2015"]]][1]
sh15 <- round(100 * yv(sy0, 2015, "status_bil") / yv(sy0, 2015, "all_epi_bil"), 1); sh24 <- round(100 * yv(sy0, 2024, "status_bil") / yv(sy0, 2024, "all_epi_bil"), 1)
CT <- list(
  p1 = f1(pp(1)), p5 = f1(pp(5)), p10 = f1(pp(10)),
  ten_sentence = if (pp(10) > 50) "A tenth of patients carrying more than half the spend also means that a cost-control policy aimed at the outpatient bulk would reach the wrong half of the money."
                 else paste0("A tenth of patients carrying ", f1(pp(10)), " per cent of the spend also means that a cost-control policy aimed at the outpatient bulk would miss much of the money."),
  med_para = paste0("The median claim ", if (med_nom > 1) "rises" else "falls", " from ", f0(yv(cy0, 2015, "median_cost")), " rupiah in 2015 to ", f0(yv(cy0, 2024, "median_cost")),
    " in 2024, ", if (med_nom > 1) "an increase" else "a decrease", " of ", f1(100 * abs(med_nom - 1)), " per cent in nominal terms against a general price level roughly a quarter higher, ",
    if (med_nom <= 1) "so the typical epilepsy claim is worth less in real terms at the end of the decade than at the start. "
    else if (med_nom < PRICE) "so the typical epilepsy claim is worth slightly less in real terms at the end of the decade than at the start. "
    else "so the typical epilepsy claim has kept pace with prices. ",
    if (mean_nom < 1 && med_nom > 1) "The mean falls while the median rises, which locates the change in the expensive tail: fewer or cheaper high-cost episodes relative to the growing outpatient base. "
    else paste0("The mean claim moves from ", f0(yv(cy0, 2015, "mean_cost")), " to ", f0(yv(cy0, 2024, "mean_cost")), " rupiah over the same years. ")),
  blocks = blocks, total_bn = f0(tot_bn),
  inp_claims = f1(100 * sum(cs0$n_claims[inp_k]) / sum(cs0$n_claims)), inp_spend = f1(100 * sum(cs0$total_bil_idr[inp_k]) / tot_bn),
  m15 = f0(yv(cy0, 2015, "mean_cost")), m24 = f0(yv(cy0, 2024, "mean_cost")),
  mean_para = if (abs(mean_nom - 1) < 0.10) paste0("flat in nominal terms and therefore down by roughly ", f0(100 * (1 - mean_nom / PRICE)), " per cent in real terms")
              else paste0(if (mean_nom > 1) "up " else "down ", f0(100 * abs(mean_nom - 1)), " per cent in nominal terms and ", if (mean_nom / PRICE > 1) "up " else "down ", f0(100 * abs(mean_nom / PRICE - 1)), " per cent in real terms"),
  sp_verb = if (sp_ratio >= 4) "more than quadruples" else if (sp_ratio >= 3) "more than triples" else if (sp_ratio >= 2) "more than doubles" else paste0("rises ", f1(sp_ratio), "-fold"),
  title_year = paste0("Epilepsy spend ", if (sp_ratio >= 4) "more than quadruples" else if (sp_ratio >= 3) "more than triples" else if (sp_ratio >= 2) "more than doubles" else paste0("rises ", f1(sp_ratio), "-fold"),
                      " while ", if (abs(mean_nom - 1) < 0.10) "the mean claim is flat" else paste0("the mean claim ", if (mean_nom > 1) "rises" else "falls", " by ", f0(100 * abs(mean_nom - 1)), " per cent")),
  title_setting = paste0("Inpatient care is ", fw(100 * sum(cs0$total_bil_idr[inp_k]) / tot_bn), " of epilepsy spend on ",
                         if (100 * sum(cs0$n_claims[inp_k]) / sum(cs0$n_claims) < 12.5) nw(round(100 * sum(cs0$n_claims[inp_k]) / sum(cs0$n_claims))) else f0(100 * sum(cs0$n_claims[inp_k]) / sum(cs0$n_claims)),
                         " per cent of the claims"),
  title_pareto = paste0("One patient in a hundred carries ", fw(pp(1)), " of the spend"),
  em15 = f0(mea[["2015"]]), em24 = f0(mea[["2024"]]), edrop = fw(100 * (1 - mea[["2024"]] / mea[["2015"]])),
  md15 = f0(med[["2015"]]), mdlow = f0(med[[as.character(y_low)]]), md24 = f0(med[["2024"]]), ylow = y_low,
  mdfactor = nw(round(med[["2015"]] / med[[as.character(y_low)]])),
  title_status = paste0("The median status episode collapses from ", f1(med[["2015"]] / 1e6), " million rupiah in 2015 to ", f0(med[[as.character(y_low)]] / 1e3), " thousand in ", y_low),
  sh15 = f1(sh15), sh24 = f1(sh24),
  sgrow = f1(yv(sy0, 2024, "status_bil") / yv(sy0, 2015, "status_bil")), agrow = f1(yv(sy0, 2024, "all_epi_bil") / yv(sy0, 2015, "all_epi_bil")))
## qualitative statements of the cost section: they are checked here, so a change of amount cannot leave a sentence that is no longer true
COST_CHECKS <- c(
  "the top 1 per cent of patients carries more of the spend than the 9.9 per cent of the prostate cohort (edition 4 of that report)" = pp(1) > 9.9,
  "the mean cost per status episode falls from 2015 to 2024"   = mea[["2024"]] < mea[["2015"]],
  "the median status episode falls below half its 2015 level after 2015" = !is.na(y_low),
  "the median status episode stays below half its 2015 level once it has fallen" = !is.na(y_low) && all(med[as.character(se0$yr[se0$yr >= y_low])] < 0.5 * med[["2015"]]),
  "the median status episode falls in one step (the year before is at least twice the first low year)" = !is.na(y_low) && med[[as.character(y_low - 1)]] / med[[as.character(y_low)]] >= 2,
  "the status share of spend falls from 2015 to 2024"          = sh24 < sh15)
if (!all(COST_CHECKS)) stop("A statement of the Cost section no longer holds on the verified amount: ",
                            paste(names(COST_CHECKS)[!COST_CHECKS], collapse = "; "), ". Edit the sentence; do not force the render.")

## ---- EN display relabelling (labels only; grouping/weights unchanged) --------
EN_LAB <- c(
  "Epilepsi Fokal (G40.0-2)"="Focal Epilepsy (G40.0-2)",
  "Epilepsi Umum (G40.3-4)"="Generalized Epilepsy (G40.3-4)",
  "Status Epileptikus (G41)"="Status Epilepticus (G41)",
  "Epilepsi Lain/Tak Spesifik (G40.5-9)"="Other/Unspecified Epilepsy (G40.5-9)",
  "Stroke (I60-69)"="Stroke (I60-69)","Hipertensi (I10-15)"="Hypertension (I10-15)",
  "Diabetes (E10-14)"="Diabetes (E10-14)",
  "Tumor/Neoplasma Otak (C70-71/D33/D43)"="Brain Tumour/Neoplasm (C70-71/D33/D43)",
  "Cedera Kepala (S00-09/T90)"="Head Injury (S00-09/T90)",
  "Gangguan Jiwa (F0/F2/F3)"="Mental Disorder (F0/F2/F3)",
  "Penyakit Jantung Iskemik (I20-25)"="Ischaemic Heart Disease (I20-25)",
  "Tuberkulosis (A15-19)"="Tuberculosis (A15-19)",
  "Status epileptikus (rawat inap)"="Status epilepticus (inpatient)",
  "Status epileptikus (rawat jalan/IGD)"="Status epilepticus (outpatient/ED)",
  "Rawat inap epilepsi (non-status)"="Epilepsy inpatient (non-status)",
  "Rawat jalan epilepsi"="Epilepsy outpatient",
  "2 (Ringan)"="2 (Mild)","3 (Sedang)"="3 (Moderate)","4 (Berat)"="4 (Severe)","Tidak tercatat"="Not recorded",
  "FKTP + spesialis (FKRTL)"="FKTP + specialist (FKRTL)","FKTP saja (primer)"="FKTP only (primary)",
  "Spesialis (FKRTL) saja"="Specialist (FKRTL) only",
  "FKTP saja"="FKTP only","FKRTL saja"="FKRTL only","Lainnya"="Other",
  "FKTP (Primer)"="FKTP (Primary)","FKRTL Rawat Jalan"="FKRTL Outpatient","FKRTL Rawat Inap"="FKRTL Inpatient",
  "Rawat Jalan (RJTL)"="Outpatient (RJTL)","Rawat Inap (RITL)"="Inpatient (RITL)",
  "Publik"="Public","Swasta"="Private",
  "Puskesmas"="Community Health Centre (Puskesmas)","Rumah Sakit"="Hospital","Klinik Pratama"="Primary Clinic",
  "Dokter Umum"="General Practitioner","Klinik Utama"="Main Clinic","Apotik"="Pharmacy","Pemerintah"="Government",
  "Laboratorium"="Laboratory","Dokter Gigi"="Dentist",
  "PBI (disubsidi)"="PBI (subsidised)","PBPU (Mandiri)"="PBPU (Self-paying)","Bukan Pekerja"="Non-worker",
  "Laki-laki"="Male","Perempuan"="Female",
  "Kelas I"="Class I","Kelas II"="Class II","Kelas III"="Class III",
  "RS Kelas A"="Hospital Class A","RS Kelas B"="Hospital Class B","RS Kelas C"="Hospital Class C",
  "RS Kelas D"="Hospital Class D","Klinik"="Clinic","RS Khusus/Lain"="Special/Other Hospital",
  "Jawa"="Java","Sumatera"="Sumatra","Bali-Nusra"="Bali-Nusra","Kalimantan"="Kalimantan","Sulawesi"="Sulawesi",
  "Maluku-Papua"="Maluku-Papua","Tidak diketahui"="Unknown",
  "Jenis Kelamin"="Sex","Kelompok Usia"="Age Group","Segmentasi (Membership)"="Membership Segment",
  "Kelas Rawat"="Ward Class","Pulau"="Island","Kelompok Diagnostik"="Diagnostic Group"
)
EN_LAB_COLS <- c("grp","level","grpc","setting","owner","kategori","pbi","segmen","seg_lab",
                 "komorbid","perujuk","island","sex_lab","kelas_lab","char","severity","care_path","kelas_rs")
.relab <- function(x){
  if (is.factor(x)) { lv <- levels(x); hit <- lv %in% names(EN_LAB)
    if (any(hit)) { lv[hit] <- unname(EN_LAB[lv[hit]]); levels(x) <- lv }; x
  } else if (is.character(x)) { hit <- !is.na(x) & x %in% names(EN_LAB)
    if (any(hit)) x[hit] <- unname(EN_LAB[x[hit]]); x
  } else x }
.relab_df <- function(d){ if (is.data.frame(d)) for (cn in intersect(names(d), EN_LAB_COLS)) d[[cn]] <- .relab(d[[cn]]); d }
A <- lapply(A, function(e) if (is.data.frame(e)) .relab_df(e) else e)
pt <- A$pt
## share of patients with a hospital claim carrying each condition, for the text (English labels)
cpct <- setNames(A$comorbid$pct, as.character(A$comorbid$komorbid))
cp   <- function(lbl) formatC(cpct[[lbl]], format = "f", digits = 1)
## -----------------------------------------------------------------------------

## ---- The anchor gate result: the 89 published DJSN values against the sample (family, gap to the published figure, gated or held out)
ANC  <- read.csv("data/frozen/anchor/anchor_table.csv", stringsAsFactors=FALSE)
ANC$gap <- ANC$rel_diff_pct
gated_n <- sum(ANC$gated=="yes"); gated_ok <- sum(ANC$gated=="yes" & ANC$within_band %in% TRUE)
held_n  <- sum(ANC$held_out=="yes"); nonrepro_n <- sum(ANC$reproducible=="no")
fam <- function(f) ANC[ANC$family==f,]
PAP <- tryCatch(read.csv("data/frozen/anchor/anchor_papua_adjudication.csv", stringsAsFactors=FALSE), error=function(e) NULL)
VAR <- tryCatch(read.csv("data/frozen/anchor/anchor_variants.csv", stringsAsFactors=FALSE), error=function(e) NULL)
