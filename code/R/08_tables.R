# Step 8. Tables of the paper, one function per table. Each writes the data it shows to outputs/tables/<name>.csv (and the workbook) through
# ex_tab() of R/04_house.R and returns the pipe table that its chunk in the text prints. The title of each table is its caption in the text.
# The file names T01 to T61 are the table numbers of the editions before, so the companion files can be compared one to one. Reads the objects
# of R/03_load.R and R/06_numbers.R.

# a numeric column shows the decimals the data carry (0, 1 or at most 2); a year is never given a thousands separator
.decs <- function(x) { x <- x[is.finite(x)]
  if (!length(x) || all(abs(x - round(x)) < 1e-9)) return(0L)
  if (all(abs(x * 10 - round(x * 10)) < 1e-9)) return(1L)
  2L }
xt <- function(d, name, right = NULL) {
  d <- as.data.frame(d, check.names = FALSE)
  num <- names(d)[vapply(d, is.numeric, logical(1))]
  num <- setdiff(num, intersect(num, c("Year", "yr", "year", "Tahun", "Province code")))
  ex_tab(d, name, digits = setNames(lapply(num, function(cn) .decs(d[[cn]])), num), right = right) }

# Table 1, Anchor gate result by family; reads ANC (the anchor table loaded above)
# plain-word labels of the five families of published values (display only; anchor_summary_df() keeps the keys)
FAMILY_LABEL <- c(membership_national_level = "National membership", membership_province_share = "Provincial share of membership",
                  membership_ward_class_share = "Ward class share of membership", utilisation_national_level = "National referral visits",
                  utilisation_rate_per_1000_members = "Referral visits per 1,000 members")
t_anchor_summary <- function() { d <- anchor_summary_df(); d$Family <- unname(FAMILY_LABEL[as.character(d$Family)]); xt(d, "T01_anchor_summary") }

# Table 2, Both readings of every share anchor, tested side by side; reads VAR (anchor_variants.csv loaded above)
t_variants <- function() {
  if (!is.null(VAR)) {
    v <- VAR[VAR$family %in% c("membership_province_share","membership_ward_class_share") & !is.na(VAR$closer_reading),]
    tb <- do.call(rbind, lapply(unique(v$family), function(f){
      g <- v[v$family==f,]
      data.frame(Family=unname(FAMILY_LABEL[f]), `Share anchors`=nrow(g),
                 `Weighted reading closer`=sum(g$closer_reading=="PSTV15 weighted"),
                 `Record-count reading closer`=sum(g$closer_reading=="record count"),
                 `Median absolute gap, weighted (%)`=round(median(abs(g$gap_weighted_pct),na.rm=TRUE),2),
                 `Median absolute gap, record count (%)`=round(median(abs(g$gap_rawcount_pct),na.rm=TRUE),2),
                 check.names=FALSE)}))
    xt(tb, "T02_anchor_variants")
  } else xt(data.frame(Note="The reading test was not produced in this run."), "T02_anchor_variants")
}

# Table 3, National JKN membership, published against sample weighted roster; reads the objects built above
t_anchor_member <- function() {
  mm <- fam("membership_national_level")[,c("year","published_value","reproduced_value","gap","tolerance_pct","gated","held_out","note")]
  names(mm) <- c("Year","Published members","Sample weighted roster","Gap (%)","Band (%)","Gated","Held out","Comparability")
  mm$`Gap (%)` <- round(mm$`Gap (%)`,2)
  xt(mm[order(mm$Year),], "T03_membership_level")
}

# Table 4, Provincial share of national membership 2015, twelve largest disagreements; reads the objects built above
t_anchor_prov <- function() {
  pp <- fam("membership_province_share"); pp$gap <- round(pp$gap,2)
  pp <- pp[order(-abs(pp$gap)), c("stratum","published_value","reproduced_value","gap","gated","held_out")]
  names(pp) <- c("Province","Published share (%)","Sample share (%)","Gap (%)","Gated","Held out")
  pp$`Published share (%)` <- round(pp$`Published share (%)`,3); pp$`Sample share (%)` <- round(pp$`Sample share (%)`,3)
  xt(head(pp,12), "T04_province_share")
}

# Table 5, The Papua transposition in the published reference, adjudicated against provincial population; reads the objects built above
t_papua <- function() {
  if (!is.null(PAP)) {
    pd <- PAP[,c("province","population_2015","published_implied_coverage_pct","sample_implied_coverage_pct","verdict")]
    names(pd) <- c("Province","Population 2015","Published implied coverage (%)","Sample implied coverage (%)","Reading")
    xt(pd, "T05_papua_adjudication")
  } else xt(data.frame(Note="not produced"), "T05_papua_adjudication")
}

# Table 6, Entitlement ward class composition, 2015; reads the objects built above
t_anchor_class <- function() {
  cc <- fam("membership_ward_class_share")[,c("stratum","published_value","reproduced_value","gap","tolerance_pct","gated","held_out")]
  names(cc) <- c("Ward class","Published share (%)","Sample share (%)","Gap (%)","Band (%)","Gated","Held out")
  for (j in 2:4) cc[[j]] <- round(cc[[j]],2)
  xt(cc, "T06_ward_class_share")
}

# Table 7, National referral visits, published against sample; reads the objects built above
t_anchor_util <- function() {
  uu <- fam("utilisation_national_level"); uu <- uu[uu$reproducible=="yes", c("stratum","year","published_value","reproduced_value","gap","gated","held_out")]
  uu$reproduced_value <- round(uu$reproduced_value); uu$gap <- round(uu$gap,2)
  names(uu) <- c("Setting","Year","Published visits","Sample weighted visits","Gap (%)","Gated","Held out")
  xt(uu[order(uu$Setting,uu$Year),], "T07_utilisation_level")
}

# Table 8, Visits per 1,000 members, published against sample; reads the objects built above
t_anchor_rate <- function() {
  rr <- fam("utilisation_rate_per_1000_members")[,c("stratum","year","published_value","reproduced_value","gap","tolerance_pct","gated","held_out")]
  rr$published_value <- round(rr$published_value,1); rr$reproduced_value <- round(rr$reproduced_value,1); rr$gap <- round(rr$gap,2)
  names(rr) <- c("Setting","Year","Published per 1,000 members","Sample per 1,000 members","Gap (%)","Band (%)","Gated","Held out")
  xt(rr[order(rr$Setting,rr$Year),], "T08_utilisation_rate")
}

# Table 9, Cohort construction; reads A$cohort_flow
t_cohort_flow <- function() {
  cf <- A$cohort_flow
  cfd <- data.frame(Step=c("Members in the 2024 roster","With any referral claim, 2015-2024",
                           "With an epilepsy diagnosis at referral level","With a status epilepticus code",
                           "With an epilepsy diagnosis in primary care","Analytic cohort, union of both routes"),
                    `Unique members`=c(cf$member_cohort, cf$any_fkrtl_claim, cf$epi_dx_pts, cf$status_pts,
                                       cf$fktp_epi_pts, cf$analytic_cohort), check.names=FALSE)
  cfd$`Share of roster (%)` <- round(cfd$`Unique members`/cf$member_cohort*100,3)
  xt(cfd, "T09_cohort_flow")
}

# Table 10, Seizure codes excluded from the epilepsy case definition; reads A$cohort_flow, A$excluded_codes
t_excluded <- function() {
  ec <- A$excluded_codes
  ecd <- data.frame(`Excluded code group`=c("Febrile convulsions (R56.0)","Convulsions, not elsewhere classified (R56.8)"),
                    `Patients excluded`=c(ec$r560_febrile_pts, ec$r568_convuls_nos_pts), check.names=FALSE)
  ecd$`Relative to the epilepsy cohort (%)` <- round(ecd$`Patients excluded`/A$cohort_flow$analytic_cohort*100,1)
  xt(ecd, "T10_excluded_codes")
}

# Table 11, Diagnostic composition of the served epilepsy population; reads A$strata_patient
t_strata <- function() {
  sp <- A$strata_patient; names(sp) <- c("Diagnostic group","Weighted patients","Raw sample patients","Share (%)")
  xt(sp, "T11_diagnostic_mix")
}

# Table 12, Weighted served patients by diagnostic group and year; reads A$subtype_year
t_subtype_year <- function() {
  sy <- A$subtype_year
  w <- tidyr::pivot_wider(sy[,c("yr","grp","wt_pts")], names_from=yr, values_from=wt_pts)
  xt(w, "T12_subtype_year")
}

# Table 13, Route into epilepsy care; reads A$coverage
t_coverage <- function() {
  cv <- A$coverage; names(cv) <- c("Route","Weighted patients","Raw sample patients","Share (%)")
  xt(cv, "T13_care_route")
}

# Table 14, Years of active contact per patient across the ten-year window; reads A$retention
t_retention <- function() {
  rt <- A$retention
  rtd <- data.frame(Measure=c("Patients in the cohort","Median years active in claims",
                              "Seen in one year only (%)","Seen in one year only, weighted (%)",
                              "Seen in three years or more (%)"),
                    Value=c(fmt(rt$n), fmt(rt$median_years_active), pctn(rt$pct_single_year,1),
                            pctn(rt$wt_pct_single,1), pctn(rt$pct_ge3_years,1)))
  xt(rtd, "T14_retention")
}

# Table 15, Contact intensity among active patients; reads A$aed_intensity_year
t_aed <- function() {
  ai <- A$aed_intensity_year
  names(ai) <- c("Year","Patient-years observed","Mean contacts per patient-year","Median contacts per patient-year")
  xt(ai, "T15_contact_intensity")
}

# Table 16, Status epilepticus episodes by year; reads A$status_year
t_status_year <- function() {
  sy <- A$status_year
  names(sy) <- c("Year","Raw episodes","Weighted episodes","Raw patients","Arriving via emergency (%)","Managed as inpatient (%)")
  xt(sy, "T16_status_year")
}

# Table 17, Case fatality, status epilepticus against all epilepsy admissions; reads A$cfr_inp, A$status_cfr
t_status_cfr <- function() {
  sc <- A$status_cfr; ce <- A$cfr_inp
  scd <- data.frame(Measure=c("Status epilepticus inpatient episodes","Deaths in those episodes","Status case fatality (%)",
                              "All epilepsy inpatient episodes","Deaths in those episodes","All-epilepsy inpatient case fatality (%)"),
                    Value=c(fmt(sc$n_inp), fmt(sc$n_death), pctn(sc$cfr_pct,2),
                            fmt(ce$n_inp), fmt(ce$n_death), pctn(ce$cfr_pct,2)))
  xt(scd, "T17_status_cfr")
}

# Table 18, Thirty-day readmission after an epilepsy admission; reads A$readmit
t_readmit <- function() {
  rd <- A$readmit
  rdd <- data.frame(Measure=c("Index epilepsy admissions","Readmitted within thirty days","Thirty-day readmission (%)"),
                    Value=c(fmt(rd$n_index), fmt(rd$n_readmit30), pctn(rd$pct_readmit30,1)))
  xt(rdd, "T18_readmission")
}

# Table 19, Emergency arrival among status epilepticus episodes; reads A$status_ed
t_status_ed <- function() {
  se <- A$status_ed
  sed <- data.frame(Measure=c("Status epilepticus episodes","Recorded as arriving via emergency","Emergency share (%)"),
                    Value=c(fmt(se$n_ep), fmt(se$n_igd), pctn(se$pct_igd,1)))
  xt(sed, "T19_status_emergency")
}

# Table 20, Served epilepsy prevalence by year; reads A$prev_year_total
t_prev_year <- function() {
  pv <- A$prev_year_total; pv$per100k <- per100k(pv$wt_pts, pv$yr)
  pv$members <- denom$jkn[match(pv$yr, denom$yr)]
  pv <- pv[,c("yr","raw_pts","wt_pts","members","per100k")]
  names(pv) <- c("Year","Raw sample patients","Weighted patients","JKN members (denominator)","Served per 100,000")
  xt(pv, "T20_served_prevalence")
}

# Table 21, Incident patients by year of first contact; reads A$incidence
t_incidence <- function() {
  inc <- A$incidence; inc$per100k <- per100k(inc$wt_new, inc$yr)
  names(inc) <- c("Year","Weighted new patients","Raw sample new patients","New per 100,000 members")
  xt(inc, "T21_incidence")
}

# Table 22, Age structure of the served epilepsy population; reads A$peds_elderly
t_peds <- function() {
  pe <- A$peds_elderly
  ped <- data.frame(Measure=c("Patients","Weighted patients","Under 18 (%)","Aged 18 to 59 (%)","Aged 60 and over (%)",
                              "Raw patients under 18","Raw patients 60 and over"),
                    Value=c(fmt(pe$n_raw), fmt(pe$wt), pctn(pe$pct_peds,1), pctn(pe$pct_18_59,1),
                            pctn(pe$pct_elderly,1), fmt(pe$raw_peds), fmt(pe$raw_elderly)))
  xt(ped, "T22_age_structure")
}

# Table 23, Paediatric share by year; reads A$peds_year
t_peds_year <- function() {
  py <- A$peds_year; names(py) <- c("Year","Weighted patients under 18","Weighted patients all ages","Paediatric share (%)")
  xt(py, "T23_paediatric_year")
}

# Table 24, Characteristics of the served population against all JKN members; reads A$table1
t_table1 <- function() {
  t1 <- A$table1; names(t1) <- c("Characteristic","Level","Primary care (%)","Referral (%)","Overall (%)","All members (%)")
  xt(t1, "T24_table1")
}

# Table 25, Denominators behind Table 24; reads A$table1_n
t_table1n <- function() {
  t1n <- A$table1_n; names(t1n) <- c("Column","Weighted denominator","Raw sample denominator")
  xt(t1n, "T25_table1_denominators")
}

# Table 26, Representation relative to share of membership; reads A$repr_index
t_repr <- function() {
  ri <- A$repr_index; names(ri) <- c("Characteristic","Level","Served share (%)","Member share (%)","Representation ratio")
  xt(ri, "T26_representation")
}

# Table 27, Served rate by island group; reads A$served_rate_island
t_island_rate <- function() {
  sri <- A$served_rate_island; names(sri) <- c("Island group","Weighted patients","Weighted members","Served per 100,000")
  xt(sri, "T27_island_rate")
}

# Table 28, Served rate by province, ranked; reads A$served_rate_prov
t_prov_rate <- function() {
  sp <- A$served_rate_prov[,c("prov_name","island","served_wt","genpop_wt","rate_per100k")]
  names(sp) <- c("Province","Island group","Weighted patients","Weighted members","Served per 100,000")
  xt(sp, "T28_province_rate")
}

# Table 29, Specialist-seen epilepsy patients by province; reads A$spec_rate_prov
t_spec_prov <- function() {
  spc <- A$spec_rate_prov[,c("prov_name","island","spec_wt","genpop_wt","rate_per100k")]
  names(spc) <- c("Province","Island group","Weighted specialist-seen patients","Weighted members","Per 100,000 members")
  xt(spc, "T29_specialist_province")
}

# Table 30, Distribution of weighted patients across 507 districts; reads A$district_prev
t_district <- function() {
  dp <- A$district_prev; q <- quantile(dp$wt_pts, c(0,.05,.25,.5,.75,.95,1))
  dq <- data.frame(Statistic=c("Minimum","5th percentile","Lower quartile","Median","Upper quartile","95th percentile","Maximum"),
                   `Weighted patients in the district`=round(as.numeric(q)), check.names=FALSE)
  xt(dq, "T30_district_distribution")
}

# Table 31, Alignment between member residence and registered primary-care facility; reads A$mf_geo
t_mfgeo <- function() {
  mg <- A$mf_geo
  mgd <- data.frame(Measure=c("Members with a registered facility","Registered in the same province (%)","Registered in the same district (%)"),
                    Value=c(fmt(mg$tot), pctn(mg$same_prov,1), pctn(mg$same_kab,1)))
  xt(mgd, "T31_member_facility")
}

# Table 32, Geography of referral; reads A$referral_geo
t_referral_geo <- function() {
  rg <- A$referral_geo
  rgd <- data.frame(Measure=c("Referrals within the same district","Referrals crossing a district boundary","Referrals crossing a province boundary","Total referral records"),
                    Records=c(rg$same_kab, rg$cross_kab, rg$cross_prov, rg$tot))
  rgd$`Share (%)` <- round(rgd$Records/rg$tot*100,1)
  xt(rgd, "T32_referral_geography")
}

# Table 33, Primary-care epilepsy contacts by year; reads A$fktp_year
t_fktp_year <- function() {
  fy <- A$fktp_year; names(fy) <- c("Year","Raw sample contacts","Weighted contacts")
  xt(fy, "T33_primary_care_year")
}

# Table 34, Primary-care contacts by diagnostic group; reads A$fktp_dx
t_fktp_dx <- function() {
  fd <- A$fktp_dx[,c("grp","raw","wt")]; fd$share <- round(fd$wt/sum(fd$wt)*100,1)
  names(fd) <- c("Diagnostic group","Raw sample contacts","Weighted contacts","Share (%)")
  xt(fd, "T34_primary_care_diagnosis")
}

# Table 35, Referral claims by setting; reads A$setting_split
t_setting <- function() {
  ss <- A$setting_split; ss$share <- round(ss$wt/sum(ss$wt)*100,1)
  names(ss) <- c("Setting","Raw claims","Weighted claims","Share (%)")
  xt(ss, "T35_setting_split")
}

# Table 36, Weighted contacts by year and level of care; reads A$util_year
t_util_year <- function() {
  uy <- A$util_year
  w <- tidyr::pivot_wider(uy[,c("yr","level","wt_visits")], names_from=level, values_from=wt_visits)
  xt(w, "T36_utilisation_by_level")
}

# Table 37, Share of referral episodes with a recorded primary-care referral; reads A$referral_rate_year
t_referral_rate <- function() {
  rr <- A$referral_rate_year; names(rr) <- c("Year","Referral episodes arriving via a primary-care referral (%)")
  xt(rr, "T37_referral_rate")
}

# Table 38, Type of referring facility; reads A$referrer_type
t_referrer <- function() {
  rt <- A$referrer_type[,c("perujuk","raw","pct")]; names(rt) <- c("Referring facility type","Raw referrals","Share (%)")
  xt(rt, "T38_referrer_type")
}

# Table 39, Referral episodes arriving through emergency; reads A$emergency_year
t_emergency <- function() {
  ey <- A$emergency_year
  names(ey) <- c("Year","Raw emergency episodes","Total referral episodes","Weighted emergency episodes","Emergency share (%)")
  xt(ey, "T39_emergency")
}

# Table 40, Length of stay by diagnostic group; reads A$los
t_los <- function() {
  lo <- A$los[,c("grp","n_inp","mean_los","median_los","q1","q3")]
  names(lo) <- c("Diagnostic group","Inpatient episodes","Mean length of stay (days)","Median","Lower quartile","Upper quartile")
  xt(lo, "T40_los_group")
}

# Table 41, Length of stay by hospital class; reads A$los_class
t_los_class <- function() {
  lc <- A$los_class; names(lc) <- c("Hospital class","Inpatient episodes","Mean length of stay (days)","Median")
  xt(lc, "T41_los_class")
}

# Table 42, Mortality; reads A$cfr_inp, A$mort_overall
t_mortality <- function() {
  cf <- A$cfr_inp
  cfd <- data.frame(Measure=c("Epilepsy inpatient episodes","In-hospital deaths","Case fatality (%)",
                              "Patients in the cohort","Deaths recorded in the member file","Crude mortality over ten years (%)"),
                    Value=c(fmt(cf$n_inp), fmt(cf$n_death), pctn(cf$cfr_pct,2),
                            fmt(A$mort_overall$n_pts), fmt(A$mort_overall$deaths_pstv18), pctn(A$mort_overall$crude_pct,2)))
  xt(cfd, "T42_mortality")
}

# Table 43, In-hospital deaths by year; reads A$mort_inhosp
t_mort_year <- function() {
  mi <- A$mort_inhosp; names(mi) <- c("Year","Raw in-hospital deaths","Weighted in-hospital deaths")
  xt(mi, "T43_inhospital_deaths")
}

# Table 44, Tracked comorbidities; reads A$comorbid
t_comorbid <- function() {
  cb <- A$comorbid; names(cb) <- c("Comorbidity","Patients","Share of patients with a hospital claim (%)")
  xt(cb, "T44_comorbidity")
}

# Table 45, Comorbidity count over five conditions; reads A$comorbid_count
t_comorbid_count <- function() {
  cc <- A$comorbid_count; names(cc) <- c("Number of the five counted conditions","Patients","Share (%)")
  xt(cc, "T45_comorbidity_count")
}

# Table 46, Spend by year; reads A$cost_year, A$prev_year_total
t_cost_year <- function() {
  cy <- A$cost_year
  cy$per_pt <- round(cy$total_bil_idr*1e9 / A$prev_year_total$wt_pts[match(cy$yr, A$prev_year_total$yr)])
  names(cy) <- c("Year","Claims","Total spend (IDR bn, weighted)","Mean cost per claim (IDR)","Median cost per claim (IDR)","Spend per served patient (IDR)")
  xt(cy, "T46_cost_year")
}

# Table 46a, Claimed and verified spending by year; reads the raw hospital claims through R/01_cost.R (FKL47 and FKL48 of every claim)
t_cost_verified <- function() {
  cv <- CV
  names(cv) <- c("Year","Claims with a claimed amount","Claims with a verified amount","Claimed spend (IDR bn, weighted)","Verified spend (IDR bn, weighted)","Verified as per cent of claimed")
  xt(cv, "T46a_claimed_verified")
}

# Table 47, Spend by category; reads A$cost_setting
t_cost_setting <- function() {
  cs <- A$cost_setting; cs$share <- round(cs$total_bil_idr/sum(cs$total_bil_idr)*100,1)
  names(cs) <- c("Category","Claims","Total spend (IDR bn)","Mean cost per claim (IDR)","Share of spend (%)")
  xt(cs, "T47_cost_setting")
}

# Table 48, Concentration of spend; reads A$pareto
t_pareto <- function() {
  pa <- A$pareto; names(pa) <- c("Top share of patients (%)","Share of spend (%)")
  xt(pa, "T48_pareto")
}

# Table 49, Status epilepticus spend by year; reads A$cost_status_year
t_status_cost <- function() {
  sc <- A$cost_status_year; sc$share <- round(sc$status_bil/sc$all_epi_bil*100,1)
  names(sc) <- c("Year","Status epilepticus spend (IDR bn)","All epilepsy spend (IDR bn)","Status claims","Status share of spend (%)")
  xt(sc, "T49_status_cost_year")
}

# Table 50, Cost per status epilepticus episode; reads A$status_cost_per_ep
t_status_cost_ep <- function() {
  se <- A$status_cost_per_ep; names(se) <- c("Year","Episodes","Mean cost per episode (IDR)","Median cost per episode (IDR)")
  xt(se, "T50_status_cost_per_episode")
}

# Table 51, Fifteen largest case-mix groups by spend; reads A$cbg_top
t_cbg <- function() {
  cg <- A$cbg_top; names(cg) <- c("Case-mix group","Claims","Total spend (IDR bn)","Mean cost per claim (IDR)")
  xt(cg, "T51_case_mix_groups")
}

# Table 52, Referral claims by facility ownership; reads A$ownership
t_ownership <- function() {
  ow <- A$ownership; ow$share <- round(ow$wt/sum(ow$wt)*100,1)
  names(ow) <- c("Facility ownership","Raw claims","Weighted claims","Share (%)")
  xt(ow, "T52_ownership")
}

# Table 53, Intervals between consecutive contacts; reads A$visit_gap
t_visitgap <- function() {
  vg <- A$visit_gap
  vgd <- data.frame(Measure=c("Intervals between consecutive contacts","Median interval (days)","Intervals longer than a year (%)"),
                    Value=c(fmt(vg$n_gaps), fmt(vg$median_gap), pctn(vg$pct_gap_gt365,1)))
  xt(vgd, "T53_visit_gap")
}

# Table 54, Served patients among members present in every roster; reads A$stable_prev
t_stable <- function() {
  st <- A$stable_prev; names(st) <- c("Year","Raw sample patients","Weighted patients")
  xt(st, "T54_stable_cohort")
}

# Table 55, Served rate by membership segment, crude; reads A$ses_gradient
t_ses <- function() {
  sg <- A$ses_gradient[,c("segmen","pbi","served_wt","genpop_wt","rate_per1000")]
  names(sg) <- c("Membership segment","Subsidy status","Weighted patients","Weighted members","Patients per 1,000 members")
  xt(sg, "T55_equity_crude")
}

# Table 56, Age-standardised served rate by membership segment; reads A$age_std_seg
t_age_std <- function() {
  as <- A$age_std_seg[,c("segmen","pbi","std_rate_per1000")]
  names(as) <- c("Membership segment","Subsidy status","Age-standardised patients per 1,000 members")
  xt(as, "T56_equity_age_standardised")
}

# Table 57, Specialist-seen epilepsy patients by segment; reads A$ses_gradient_spec
t_ses_spec <- function() {
  sgs <- A$ses_gradient_spec[,c("segmen","pbi","spec_wt","genpop_wt","rate_per100k")]
  names(sgs) <- c("Membership segment","Subsidy status","Weighted specialist-seen patients","Weighted members","Per 100,000 members")
  xt(sgs, "T57_equity_specialist")
}

# Table 58, What each class of number in the paper can bear; reads the objects built above
t_reading <- function() {
  rd <- data.frame(
    `Class of number`=c("Weighted patient and episode counts","Rupiah totals","Rates per 100,000 or 1,000 members",
                        "Years with a claim, coding shares, case fatality, readmission","Ratios between provinces, segments, groups or years",
                        "2024 rates specifically","District-level counts","Emergency arrival shares",
                        "Status epilepticus inpatient share after 2018","Served prevalence as epidemiology",
                        "Primary-care contact counts"),
    `How it may be read`=c(
      "Order of magnitude on the sample scale, not a national count",
      "Comparisons between years and categories, on the verified amount (FKL48); not a national budget figure",
      "Comparisons across places, groups and years; not levels, because numerator and denominator sit on different scales",
      "Sound and undisplaced, because both sides of each ratio come from inside the sample",
      "Sound; this is where the findings of the paper live",
      "As above, and with an unsourced denominator, since the published series ends in 2023",
      paste0("As a distribution only; ", N$n_cohort$text, " patients across ", N$n_districts$text, " districts is sampling noise"),
      paste0("Not usable; about 1% overall and ", N$status_igd$text, " for status epilepticus is a coding artefact, not a clinical fact"),
      "Not usable as a trend; a halving of the admitted share for a neurological emergency is not plausible practice change",
      paste0("Not epidemiology; ", N$rate24$text, " per 100,000 is an order of magnitude below expected population prevalence"),
      "Contacts, not patients; the contacts are never divided by patient counts anywhere in the paper"),
    check.names=FALSE)
  xt(rd, "T58_reading_rules")
}

# Table 59, Named gaps; reads the objects built above
t_gaps <- function() {
  gp <- data.frame(
    Gap=c("Antiseizure medicines","Seizure type in three quarters of patients","Reason for non-return",
          "Seizure frequency and control","The emergency flag","The 2024 membership denominator",
          "Primary-care visit anchors","Provider identity","Design-based variance","EEG and neuroimaging"),
    `What is missing`=c(
      "Drug claims are not separable in this sample, so the treatment that defines epilepsy control is invisible and the continuity finding cannot be linked to adherence",
      paste0(N$strata_unspec$text, " of patients carry an unspecified code, so the focal or generalised distinction that guides the choice of medicine is unavailable for most of the cohort"),
      "Claims cannot distinguish a controlled patient who stopped attending from one who disengaged, moved to out-of-pocket care, left the sample, or died",
      "There is no seizure count in claims, so no severity or control axis exists and a well-controlled and an uncontrolled patient are the same record",
      paste0("About 1% of epilepsy hospital claims and ", N$status_igd$text, " of status epilepticus episodes are flagged as emergency arrivals, which is not credible; the flag is not usable"),
      paste0("The DJSN published series ends in 2023; the ", N$jkn24_txt$text, " million figure used for 2024 has no published source"),
      "RJTP and RITP visits cannot be separated from capitation records in the sample tables; 18 published anchors are recorded and not reproduced",
      "There is no hospital identifier in the sample; the finest facility resolution is ownership, class and province",
      "Cluster and stratum identifiers are not used, so every estimate is a weighted point with a raw denominator beside it and no standard error",
      "Diagnostic investigations cannot be separated, so nothing can be said about how a diagnosis was reached or whether it was confirmed"),
    check.names=FALSE)
  xt(gp, "T59_named_gaps")
}

# Table 60, Reproduction path; reads the objects built above
t_repro <- function() {
  rp <- data.frame(
    Step=c("Anchor transcription","Anchor gate","Corruption probe","Reading test","Papua adjudication","Engine","Cost on the verified amount","Paper","Page checks"),
    Artefact=c("data/published_values.csv","R/sql_engine/02_anchor_gate.R -> data/frozen/anchor/anchor.json, anchor_table.csv",
               "R/sql_engine/02_anchor_gate.R in probe mode","data/frozen/anchor/anchor_variants.csv","data/frozen/anchor/anchor_papua_adjudication.csv",
               "R/sql_engine/01_engine_epilepsy.R -> epilepsy_jkn_aggregates.rds",
               "R/00_extract.R (FKL47 and FKL48 of every hospital claim of the case patients), R/01_cost.R",
               "report_epilepsy_EN.qmd with sections/*.qmd and the steps R/02_setup.R to R/10_revisions.R (one English source)","check_report_html.py and svg_overflow.py on the rendered file"),
    `What it establishes`=c(
      "89 published values with workbook, sheet and column recorded; 43 gated with bands fixed before the comparison",
      "The gate verdict family by family, with held-out anchors computed only afterwards",
      paste0("The gate rejects a corrupted value: the passing count falls from ", N$probe_before$text, " to ", N$probe_after$text),
      paste0("Both readings of every share anchor side by side; the published series follows the PSTV15-weighted reading, ", N$var_w$text, " anchors to ", N$var_r$text),
      "The Papua and Papua Barat transposition in the published reference, printed on every run",
      "65 aggregates from the regular sample; re-run on 5 September 2026 reproduced every one identically, including the 10,360 by 36 patient backbone",
      "The cost tables rebuilt from the raw claims reproduce the engine's tables on the claimed amount exactly (checked at every render), and are then priced at the verified amount",
      "One source whose steps are listed in the code map, so the paper and its code cannot diverge",
      "House style, vector figures and page layout measured off the rendered file rather than asserted"),
    check.names=FALSE)
  xt(rp, "T60_reproducibility")
}

# Table 61, Engine metadata as recorded in the bundle; reads A$meta
t_meta <- function() {
  mt <- A$meta
  mtd <- data.frame(Field=c("Source","Case definition","Excluded codes","Unspecified-code note","Years","Weight","Claim rows scanned","Patients in the claim universe"),
                    Value=c(mt$source, mt$case_def, mt$excl_def, mt$unspec_note, mt$years, mt$weight, fmt(mt$mh_rows), fmt(mt$mh_pids)))
  xt(mtd, "T61_engine_metadata")
}
