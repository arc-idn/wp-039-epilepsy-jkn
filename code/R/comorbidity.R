## ==========================================================================
## NCD-Y-03  Pillar G (comorbidity) from raw hospital claims.
##
## Why this file exists: the engine counted the five conditions of the count table T45 (edition 5) in SQL. A condition whose diagnosis fields
## were all empty came out as NULL, the sum of the five terms became NULL, and the CASE that bins the sum filed that
## patient under "3+". A missing field is not a diagnosis: here a missing field counts as "no hit". The engine also divided
## the comorbidity table T44 (edition 5) by all 10,360 patients of the cohort while it scanned conditions only in the 9,467 patients with a hospital claim.
##
## Input: the hospital claims of the case patients written by R/00_extract.R (columns pid, fkl15a, sdx).
## Definitions are copied from the engine character for character, so the raw rows must reproduce the engine's
## per-condition patient counts (the report stops if they do not):
##   the comorbidity table T44 (edition 5) (eight conditions): a claim hits when upper(FKL15A) matches '^<rx>' or upper(SDX) matches '(^|[^A-Z])<rx>'.
##     The mental-disorder, brain-tumour and head-injury expressions contain a top-level alternation ('F0[0-9]|F2|F3'),
##     so only their first branch is anchored, exactly as the engine ran them (note for the PI).
##   the count table T45 (edition 5) (five conditions, counted): the same hit test without upper() and with every branch anchored.
## Output: list(comorbid = the comorbidity table T44 (edition 5), comorbid_count = the count table T45 (edition 5), n_hosp = patients with a hospital claim).
## ==========================================================================
COMORB <- data.frame(
  rx       = c("I6", "I1[0-5]", "E1[0-4]", "C7[01]|D33|D43", "S0[0-9]|T90", "F0[0-9]|F2|F3", "I2[0-5]", "A1[5-9]"),
  komorbid = c("Stroke (I60-69)", "Hipertensi (I10-15)", "Diabetes (E10-14)", "Tumor/Neoplasma Otak (C70-71/D33/D43)",
               "Cedera Kepala (S00-09/T90)", "Gangguan Jiwa (F0/F2/F3)", "Penyakit Jantung Iskemik (I20-25)", "Tuberkulosis (A15-19)"),
  stringsAsFactors = FALSE)
## the five conditions of the count table T45 (edition 5), each branch anchored (as the engine's count query)
COUNTED <- list(c("^I6", "(^|[^A-Z])I6"), c("^I1[0-5]", "(^|[^A-Z])I1[0-5]"), c("^E1[0-4]", "(^|[^A-Z])E1[0-4]"),
                c("^F0|^F2|^F3", "(^|[^A-Z])F0|(^|[^A-Z])F2|(^|[^A-Z])F3"), c("^I2[0-5]", "(^|[^A-Z])I2[0-5]"))

comorbidity_from_claims <- function(cl) {
  dx <- cl$fkl15a; sdx <- cl$sdx
  ## the comorbidity table T44 (edition 5): grepl() on a missing value is FALSE, which is the "missing is not a diagnosis" rule
  hit44 <- vapply(COMORB$rx, function(rx) grepl(paste0("^", rx), toupper(dx), perl = TRUE) |
                                           grepl(paste0("(^|[^A-Z])", rx), toupper(sdx), perl = TRUE), logical(nrow(cl)))
  pat44 <- rowsum(hit44 * 1L, cl$pid) > 0                   # patient-by-condition
  n_hosp <- nrow(pat44)
  per <- data.frame(komorbid = COMORB$komorbid, n_pts = as.numeric(colSums(pat44)), stringsAsFactors = FALSE)
  per$pct <- round(100 * per$n_pts / n_hosp, 1)
  per <- per[order(-per$n_pts), ]; rownames(per) <- NULL
  ## the count table T45 (edition 5)
  hit45 <- vapply(COUNTED, function(p) grepl(p[1], dx, perl = TRUE) | grepl(p[2], sdx, perl = TRUE), logical(nrow(cl)))
  pat45 <- rowsum(hit45 * 1L, cl$pid) > 0
  ncc <- rowSums(pat45)
  bin <- ifelse(ncc >= 3, "3+", as.character(ncc))
  cnt <- data.frame(n_komorbid = c("0", "1", "2", "3+"), stringsAsFactors = FALSE)
  cnt$n_pts <- as.numeric(vapply(cnt$n_komorbid, function(b) sum(bin == b), numeric(1)))
  cnt$pct   <- round(100 * cnt$n_pts / sum(cnt$n_pts), 1)
  list(comorbid = per, comorbid_count = cnt, n_hosp = n_hosp)
}
