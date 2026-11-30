## ==========================================================================
## NCD-Y-03  Pillar H (cost) rebuilt from the raw hospital claims, on the VERIFIED amount (FKL48).
##
## Why this file exists: the engine summed FKL47, the amount CLAIMED by the hospital, inside the database. The ARC JKN
## standard is the amount VERIFIED by BPJS Kesehatan (FKL48). R/00_extract.R now writes both columns for every hospital
## claim of the case patients, and this file recomputes the cost objects of the engine (cost_year, cost_status_year,
## cost_setting, cbg_top, status_cost_per_ep, pareto, the two totals) and the per-patient cost columns of the patient
## backbone from those rows, with the same filters and the same rounding as the engine's SQL.
##
## Parity rule: cost_tables(claims, "fkl47", A) must give back the frozen tables of the engine run of 5 September 2026
## (check_parity() below); only then is the amount switched to fkl48.
##
## Input : data frame of hospital claims (columns of data/raw/epilepsy_fkrtl_claims.csv.gz), A = frozen aggregates (for the
##         patient backbone A$pt: pid and the patient weight, which the engine took over primary-care rows as well).
## Output: list(cost_year, cost_status_year, cost_setting, cbg_top, status_cost_per_ep, pareto, cost_total_bil,
##              status_cost_total_bil, pt_cost) and, from cost_claimed_verified(), the claimed-and-verified table.
## ==========================================================================

## SQL "round(x, d)" on a positive numeric rounds half away from zero; R's round() rounds half to even
.pg_round <- function(x, d = 0) floor(x * 10^d + 0.5) / 10^d

## The engine's hospital-claim universe (table mh, FKRTL part): claims that carry G40 or G41 in FKL15A, FKL16, FKL17A or
## FKL18, or in SDX at a word start (the same expressions as the engine's EPI_DX_BOOL). A claim is a status epilepticus
## claim when any of those fields carries G41 (the engine's STATUS_BOOL); it is inpatient when FKL10 = 2 (lvl).
.mh_claims <- function(cl, amount) {
  up <- function(x) toupper(ifelse(is.na(x), "", x))
  dx <- function(rx_start, rx_word) grepl(rx_start, up(cl$fkl15a)) | grepl(rx_start, up(cl$fkl16)) |
        grepl(rx_start, up(cl$fkl17a)) | grepl(rx_start, up(cl$fkl18)) | grepl(rx_word, up(cl$sdx))
  epi <- dx("^G4[01]", "(^|[^A-Z])G4[01]")
  cl <- cl[epi, , drop = FALSE]
  status <- grepl("^G41", up(cl$fkl15a)) | grepl("^G41", up(cl$fkl16)) | grepl("^G41", up(cl$fkl17a)) |
            grepl("^G41", up(cl$fkl18)) | grepl("(^|[^A-Z])G41", up(cl$sdx))
  amt <- as.numeric(cl[[amount]])
  data.frame(pid = cl$pid, w = cl$w, yr = cl$year, status = status,
             inp = !is.na(cl$fkl10) & cl$fkl10 == 2,
             d = as.Date(cl$adm_date),
             cbg = toupper(trimws(ifelse(is.na(cl$fkl19a), "", cl$fkl19a))),
             cost = ifelse(!is.na(amt) & amt > 0, amt, NA_real_),    # a missing or non-positive amount is no cost
             stringsAsFactors = FALSE)
}

cost_tables <- function(cl, amount, A) {
  mh <- .mh_claims(cl, amount)
  hc <- mh[!is.na(mh$cost), ]                                       # engine: WHERE src='FKRTL' AND cost IS NOT NULL
  by_yr <- split(hc, hc$yr)
  cost_year <- do.call(rbind, lapply(by_yr, function(x) data.frame(
    yr = x$yr[1], n_claims = nrow(x), total_bil_idr = .pg_round(sum(x$cost * x$w) / 1e9, 1),
    mean_cost = .pg_round(mean(x$cost)), median_cost = unname(quantile(x$cost, .5, type = 7)))))
  cost_status_year <- do.call(rbind, lapply(by_yr, function(x) data.frame(
    yr = x$yr[1], status_bil = if (any(x$status)) .pg_round(sum((x$cost * x$w)[x$status]) / 1e9, 2) else NA_real_,   # SQL: NULL when no status claim
    all_epi_bil = .pg_round(sum(x$cost * x$w) / 1e9, 2), n_status_claims = sum(x$status))))
  kat <- ifelse(hc$status & hc$inp, "Status epileptikus (rawat inap)",
         ifelse(hc$status, "Status epileptikus (rawat jalan/IGD)",
         ifelse(hc$inp, "Rawat inap epilepsi (non-status)", "Rawat jalan epilepsi")))
  cost_setting <- do.call(rbind, lapply(unique(kat), function(k) { x <- hc[kat == k, ]; data.frame(
    kategori = k, n_claims = nrow(x), total_bil_idr = .pg_round(sum(x$cost * x$w) / 1e9, 2), mean_cost = .pg_round(mean(x$cost))) }))
  cost_setting <- cost_setting[order(-cost_setting$total_bil_idr), ]; rownames(cost_setting) <- NULL
  ## engine: cbg IS NOT NULL AND cbg<>'' over ALL claims of mh (also those without an amount), sum and mean over the amounts
  hb <- mh[mh$cbg != "", ]
  cbg_top <- do.call(rbind, lapply(split(hb, hb$cbg), function(x) data.frame(
    cbg = x$cbg[1], n_claims = nrow(x), total_bil_idr = .pg_round(sum(x$cost * x$w, na.rm = TRUE) / 1e9, 2),
    mean_cost = .pg_round(mean(x$cost, na.rm = TRUE)))))
  cbg_top <- cbg_top[order(-cbg_top$total_bil_idr, cbg_top$cbg), ][1:15, ]; rownames(cbg_top) <- NULL
  ## cost per status epilepticus episode: sum of the amounts of one patient on one admission date
  sg <- mh[mh$status & !is.na(mh$cost) & !is.na(mh$d), ]
  ep <- aggregate(cost ~ pid + d, data = sg, FUN = sum)
  ep$yr <- as.integer(format(ep$d, "%Y"))
  status_cost_per_ep <- do.call(rbind, lapply(split(ep, ep$yr), function(x) data.frame(
    yr = x$yr[1], n_episodes = nrow(x), mean_cost_per_ep = .pg_round(mean(x$cost)),
    median_cost_per_ep = unname(quantile(x$cost, .5, type = 7)))))
  ## patient totals over the engine's patient backbone (A$pt: every patient of the analytic cohort, weight as the engine took it)
  tc <- tapply(mh$cost, mh$pid, function(v) if (all(is.na(v))) NA_real_ else sum(v, na.rm = TRUE))
  sc <- tapply(ifelse(mh$status, mh$cost, NA_real_), mh$pid, function(v) if (all(is.na(v))) NA_real_ else sum(v, na.rm = TRUE))
  pt <- A$pt[, c("pid", "w")]
  pt$total_cost <- as.numeric(tc[pt$pid]); pt$status_cost <- as.numeric(sc[pt$pid])
  pc <- pt[!is.na(pt$total_cost) & pt$total_cost > 0, ]
  pc <- pc[order(-pc$total_cost), ]
  pc$cum <- cumsum(pc$total_cost * pc$w) / sum(pc$total_cost * pc$w); pc$cump <- cumsum(pc$w) / sum(pc$w)
  pareto <- data.frame(top_pct = c(1, 5, 10, 20),
    spend_share = sapply(c(.01, .05, .10, .20), function(p) .pg_round(100 * pc$cum[which(pc$cump >= p)[1]], 1)))
  rownames(cost_year) <- rownames(cost_status_year) <- rownames(status_cost_per_ep) <- NULL
  list(cost_year = cost_year, cost_status_year = cost_status_year, cost_setting = cost_setting, cbg_top = cbg_top,
       status_cost_per_ep = status_cost_per_ep, pareto = pareto,
       cost_total_bil = .pg_round(sum(pt$total_cost * pt$w, na.rm = TRUE) / 1e9, 1),
       status_cost_total_bil = .pg_round(sum(pt$status_cost * pt$w, na.rm = TRUE) / 1e9, 1),
       pt_cost = pt[, c("pid", "total_cost", "status_cost")])
}

## Claimed and verified spending by year (the small table added in edition 5): the same claims, both amounts, the same
## weight and the same filter (an amount counts when it is above zero), so the two columns are comparable.
cost_claimed_verified <- function(cl) {
  c47 <- .mh_claims(cl, "fkl47"); c48 <- .mh_claims(cl, "fkl48")
  yrs <- sort(unique(c(c47$yr, c48$yr)))
  out <- data.frame(yr = yrs)
  out$claims_claimed  <- vapply(yrs, function(y) sum(!is.na(c47$cost[c47$yr == y])), numeric(1))
  out$claims_verified <- vapply(yrs, function(y) sum(!is.na(c48$cost[c48$yr == y])), numeric(1))
  out$claimed_bil  <- vapply(yrs, function(y) .pg_round(sum((c47$cost * c47$w)[c47$yr == y], na.rm = TRUE) / 1e9, 1), numeric(1))
  out$verified_bil <- vapply(yrs, function(y) .pg_round(sum((c48$cost * c48$w)[c48$yr == y], na.rm = TRUE) / 1e9, 1), numeric(1))
  out$verified_pct_of_claimed <- ifelse(out$claimed_bil > 0, round(100 * out$verified_bil / out$claimed_bil, 1), NA_real_)
  out
}

## Parity check: the FKL47 run of cost_tables() against the frozen engine tables. Returns a data frame (object, ok, detail).
check_parity <- function(res, A) {
  cmp <- function(nm, new, old) {
    old <- as.data.frame(old); key <- NULL
    if (nm %in% c("cost_setting", "cbg_top")) {              # the first column is the label: align rows on it, then compare numbers
      key <- names(old)[1]; new <- new[match(old[[key]], new[[key]]), , drop = FALSE]
      old <- old[, -1, drop = FALSE]
    }
    new <- new[, names(old), drop = FALSE]
    num <- function(d) { d[] <- lapply(d, as.numeric, USE.NAMES = FALSE); d }
    new <- num(new); old <- num(old)
    d <- mapply(function(a, b) { i <- !(is.na(a) & is.na(b)); if (any(is.na(a) != is.na(b))) Inf else max(0, abs(a[i] - b[i]) / pmax(1, abs(b[i]))) }, new, old)
    data.frame(object = nm, ok = all(is.finite(d)) && max(d) < 1e-9, detail = paste0("max relative difference ", format(max(d), digits = 3)))
  }
  r <- rbind(cmp("cost_year", res$cost_year, A$cost_year), cmp("cost_status_year", res$cost_status_year, A$cost_status_year),
             cmp("cost_setting", res$cost_setting, A$cost_setting), cmp("cbg_top", res$cbg_top, A$cbg_top),
             cmp("status_cost_per_ep", res$status_cost_per_ep, A$status_cost_per_ep), cmp("pareto", res$pareto, A$pareto))
  tot <- data.frame(object = c("cost_total_bil", "status_cost_total_bil"),
                    ok = c(isTRUE(all.equal(res$cost_total_bil, as.numeric(A$cost_total_bil))),
                           isTRUE(all.equal(res$status_cost_total_bil, as.numeric(A$status_cost_total_bil)))),
                    detail = c(paste(res$cost_total_bil, "vs", A$cost_total_bil), paste(res$status_cost_total_bil, "vs", A$status_cost_total_bil)))
  pp <- merge(res$pt_cost, A$pt[, c("pid", "total_cost", "status_cost")], by = "pid", suffixes = c("_new", "_old"))
  same <- function(a, b) identical(is.na(a), is.na(b)) && all(abs(a[!is.na(a)] - b[!is.na(b)]) < 1e-6)
  ok_pt <- same(pp$total_cost_new, pp$total_cost_old) && same(pp$status_cost_new, pp$status_cost_old)
  rbind(r, tot, data.frame(object = "patient totals (10,360)", ok = ok_pt && nrow(pp) == nrow(A$pt), detail = paste(nrow(pp), "patients")))
}
