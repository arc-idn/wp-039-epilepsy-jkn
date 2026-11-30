# Step 6. The register of every number quoted in the text. Each number is computed once here from list A and the objects of R/03_load.R (or is an
# external figure, with its source on the same line) and registered with num(); the text reads it as N$key$text, so no number is typed by hand.
# Reads list A (R/03_load.R), the cost sentences CT of R/03_load.R, the frozen tables of the earlier analyses of ear, nose and throat claims and of
# prostate claims (data/frozen/ent_companion/, data/frozen/prostate_companion/) and the helpers of R/05_text_helpers.R; writes nothing
# (outputs/_numbers.csv is written at the end of the render).

n0 <- function(key, v) num(key, v, f(v, 0))                 # a count
p1 <- function(key, v, d = 1) num(key, v, pct(v, d))        # a share already in per cent
d1 <- function(key, v, d = 1) num(key, v, f(v, d))          # a number with decimals
yr_ <- function(d, y, col) d[[col]][d$yr == y]
words_ <- c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten")

## ---- External figures (source on the line) ------------------------------------------------------------------------------------------
num("fiest_studies", 222, "222"); num("fiest_prev", 6.38, "6.38"); num("fiest_inc", 61.44, "61.44")  # Fiest et al. 2017: studies, active epilepsy per 1,000, incidence per 100,000 person-years
num("gbd_n", 45.9, "45.9"); num("gbd_rate", 621.5, "621.5")                              # GBD 2016 Epilepsy Collaborators (Beghi et al. 2019): million people, age-standardised per 100,000
num("kwan_n", 525, "525"); num("kwan_all", 63, "63%"); num("kwan_untreated", 470, "470")  # Kwan and Brodie 2000: patients, seizure-free, previously untreated patients
num("kwan_first", 47, "47%"); num("kwan_second", 14, "14%")                              # Kwan and Brodie 2000: seizure-free on the first drug; on a second or third drug
num("meyer_mid", 50, "50%"); num("meyer_low", 75, "75%")                                 # Meyer et al. 2010: treatment gap above 50% (middle income) and above 75% (low income)
num("levira_rate", 19.8, "19.8"); num("levira_smr", 2.6, "2.6")                          # Levira et al. 2017: deaths per 1,000 people with epilepsy per year; weighted median SMR
num("levira_se_lo", 5, "5%"); num("levira_se_hi", 56.6, "56.6%")                         # Levira et al. 2017: proportional mortality of status epilepticus, range
num("leit_lo", 1.29, "1.29"); num("leit_hi", 73.7, "73.7")                               # Leitinger et al. 2020: status epilepticus patients per 100,000 adults, range
num("nandan_pse", 10, "10%")                                                             # Nandan et al. 2023: incidence of post-stroke epilepsy (95% CI 8% to 13%)
num("bench_fiest", 638, "638"); num("bench_lo", 490, "490"); num("bench_hi", 1270, "1,270")  # Fiest 6.38 per 1,000; Ngugi et al. 2010 medians of active epilepsy 4.9 to 12.7 per 1,000, per 100,000
## the anchor gate probe of 5 September 2026 (R/sql_engine/02_anchor_gate.R, probe mode): the passing count before and after one value is corrupted
num("probe_before", 29, "29"); num("probe_after", 28, "28")
## the 2023 rows of the DJSN published workbook read in the earlier analysis of the same sample (Papua and Papua Barat, population and membership)
num("pb23_pop", 1246162, "1,246,162"); num("pb23_mem", 4744095, "4,744,095"); num("p23_pop", 4744805, "4,744,805"); num("p23_mem", 1297574, "1,297,574")

## ---- The earlier analyses on the same sample (frozen tables, data/frozen/ent_companion/ and data/frozen/prostate_companion/) -----------------
ENTD <- "data/frozen/ent_companion"; PRD <- "data/frozen/prostate_companion"
ent_cv <- function(f) utils::read.csv(file.path(ENTD, f), check.names = FALSE, stringsAsFactors = FALSE)
pr_cv  <- function(f) utils::read.csv(file.path(PRD, f), check.names = FALSE, stringsAsFactors = FALSE)
rate_at <- function(tb, y) tb$`Served per 100,000`[tb$Year == y]
e19 <- rate_at(ent_cv("T10_served_prevalence.csv"), 2019); e20 <- rate_at(ent_cv("T10_served_prevalence.csv"), 2020)
q19 <- rate_at(pr_cv("T14_served_prevalence.csv"), 2019); q20 <- rate_at(pr_cv("T14_served_prevalence.csv"), 2020)
p1("ent_pand", 100 * (1 - e20 / e19), 0); p1("prostate_pand", 100 * (1 - q20 / q19), 0)   # fall of the served rate, 2019 to 2020
ent_mo <- ent_cv("T47_mortality.csv"); ENT_CFR <- as.numeric(ent_mo$Value[ent_mo$Measure == "Case fatality (%)"]); ENT_CRUDE <- as.numeric(ent_mo$Value[ent_mo$Measure == "Crude mortality (%)"])
p1("ent_cfr", ENT_CFR, 2); p1("ent_crude", ENT_CRUDE, 2)
pr_mo <- pr_cv("T43_mortality.csv"); p1("prostate_cfr", as.numeric(pr_mo$Value[pr_mo$Measure == "Case fatality (%)"]), 2)
ent_rt <- ent_cv("T17_care_route.csv"); p1("ent_fktp_only", ent_rt$`Share (%)`[ent_rt$Route == "FKTP only"])
ent_ow <- ent_cv("T58_ownership.csv"); p1("ent_priv", ent_ow$`Share (%)`[ent_ow$`Facility ownership` == "Private"], 1)
p1("ent_pub", 100 * ent_ow$`Weighted claims`[ent_ow$`Facility ownership` == "Public"] / sum(ent_ow$`Weighted claims`), 1)
isl_mp_ok <- function(tb) { tb <- tb[!grepl("Unknown", tb[[1]]), ]; tb[[1]][which.min(tb[[4]])] == "Maluku-Papua" }
ent_is <- ent_cv("T19_island_rate.csv"); pr_is <- pr_cv("T21_island_rate.csv")
if (!isl_mp_ok(ent_is) || !isl_mp_ok(pr_is)) stop("Maluku-Papua is no longer the lowest island group in the earlier analyses: edit the Discussion sentence.")
n0("ent_isl_mp", ent_is$`Served per 100,000`[ent_is$`Island group` == "Maluku-Papua"]); n0("prostate_isl_mp", pr_is$`Served per 100,000`[pr_is$`Island group` == "Maluku-Papua"])
ratio_ <- function(tb, col) { tb <- tb[!grepl("Unknown|diketahui", tb[[1]]), ]; max(tb[[col]]) / min(tb[[col]]) }
d1("ent_prov_ratio", ratio_(ent_cv("T20_province_rate.csv"), 5), 1); d1("prostate_prov_ratio", ratio_(pr_cv("T22_province_rate.csv"), 5), 1)
d1("ent_surg_ratio", ratio_(ent_cv("T30_surgery_rate_province.csv"), 5), 1); d1("prostate_surg_ratio", ratio_(pr_cv("T34_surgery_rate_province.csv"), 5), 1)
pw <- pr_cv("T55_equity_whole.csv"); pk <- pr_cv("T56_equity_at_risk.csv")
d1("prostate_ratio_whole", max(pw[[5]]) / min(pw[[5]]), 1); d1("prostate_ratio_risk", max(pk[[5]]) / min(pk[[5]]), 1)
p1("prostate_p1", pr_cv("T49_pareto.csv")[[2]][pr_cv("T49_pareto.csv")[[1]] == 1], 1)
n0("coh_ent", ent_cv("T08_cohort_flow.csv")$`Unique members`[grepl("Analytic cohort", ent_cv("T08_cohort_flow.csv")$Step)])
anchor_summary_df <- function() {
  do.call(rbind, lapply(unique(ANC$family[ANC$gated == "yes"]), function(f) {
    g <- ANC[ANC$family == f & ANC$gated == "yes", ]
    data.frame(Family = f, `Gated anchors` = nrow(g), `Within band` = sum(g$within_band %in% TRUE), `Band (%)` = unique(as.numeric(g$tolerance_pct))[1],
               `Worst absolute gap (%)` = round(max(abs(g$gap), na.rm = TRUE), 2), check.names = FALSE) })) }
same_gate <- function(tb) isTRUE(all.equal(as.data.frame(tb, check.names = FALSE), anchor_summary_df(), check.attributes = FALSE))
if (!same_gate(ent_cv("T01_anchor_summary.csv")) || !same_gate(pr_cv("T01_anchor_summary.csv"))) stop("The anchor gate result differs from the earlier analyses: edit the sentence on the replication of the gate.")
num("replic_same", TRUE, "the identical")

## ---- Cohort and data ------------------------------------------------------------------------------------------------------------------
cf <- A$cohort_flow
n0("n_members", cf$member_cohort); n0("n_cohort", cf$analytic_cohort); n0("n_epi_ref", cf$epi_dx_pts); n0("n_status_pts", cf$status_pts); n0("n_fktp_pts", cf$fktp_epi_pts)
n0("n_hosp", N_HOSP); n0("coh_epi", cf$analytic_cohort)
n0("febrile_n", A$excluded_codes$r560_febrile_pts); n0("convuls_n", A$excluded_codes$r568_convuls_nos_pts)
t1v <- function(ch, lv, col) A$table1[[col]][A$table1$char == ch & A$table1$level == lv]
## anchor gate
n0("n_anchor", nrow(ANC)); n0("gated_n", gated_n); n0("gated_ok", gated_ok); n0("held_n", held_n); n0("nonrepro_n", nonrepro_n)
fam_tab <- do.call(rbind, lapply(unique(ANC$family[ANC$gated == "yes"]), function(f) { g <- ANC[ANC$family == f & ANC$gated == "yes", ]; data.frame(f = f, inb = sum(g$within_band %in% TRUE)) }))
num("fam_fail", sum(fam_tab$inb == 0), c("one", "two", "three", "four", "five")[sum(fam_tab$inb == 0)])
mm <- fam("membership_national_level"); gp <- function(y) mm$gap[mm$year == y]
sg <- function(x, d = 1) paste0(ifelse(x >= 0, "+", "-"), f(abs(x), d), "%")
num("gap_mem15", gp(2015), sg(gp(2015))); num("gap_mem21", gp(2021), sg(gp(2021))); num("gap_mem22", gp(2022), sg(gp(2022))); num("gap_mem23", gp(2023), sg(gp(2023)))
num("gap_all_lo", min(mm$gap), paste0(f(min(mm$gap), 1), "%")); num("gap_all_hi", max(mm$gap), paste0(f(max(mm$gap), 1), "%"))
single <- gp(c(2021, 2022, 2023)); num("gap_mem_lo", min(single), sg(min(single))); num("gap_mem_hi", max(single), sg(max(single)))
pv <- fam("membership_province_share")
num("gap_papua", pv$gap[pv$stratum == "PAPUA"], sg(pv$gap[pv$stratum == "PAPUA"])); num("gap_pbarat", pv$gap[pv$stratum == "PAPUA BARAT"], sg(pv$gap[pv$stratum == "PAPUA BARAT"]))
pa <- PAP[PAP$province == "PAPUA BARAT", ]
n0("pbarat_pop", pa$population_2015); p1("pbarat_cov", pa$published_implied_coverage_pct, 0); p1("pbarat_cov_sample", pa$sample_implied_coverage_pct, 1)
p1("pbarat_pub_share", pa$published_share_pct, 2)
wc <- fam("membership_ward_class_share"); wcv <- function(s, col) wc[[col]][wc$stratum == s]
p1("wc_pub1", wcv("CI", "published_value")); p1("wc_pub2", wcv("CII", "published_value")); p1("wc_pub3", wcv("CIII", "published_value"))
p1("wc_smp1", wcv("CI", "reproduced_value")); p1("wc_smp2", wcv("CII", "reproduced_value")); p1("wc_smp3", wcv("CIII", "reproduced_value"))
num("wc_gap1", wcv("CI", "gap"), pct(abs(wcv("CI", "gap")), 1)); num("wc_gap2", wcv("CII", "gap"), sg(wcv("CII", "gap"))); num("wc_gap3", wcv("CIII", "gap"), pct(abs(wcv("CIII", "gap")), 1))
uu <- fam("utilisation_national_level"); uu <- uu[uu$reproducible == "yes" & uu$stratum == "RJTL", ]
p1("vis_gap_lo", min(abs(uu$gap))); p1("vis_gap_hi", max(abs(uu$gap))); p1("vis_gap15", abs(uu$gap[uu$year == 2015]))
ur <- fam("utilisation_rate_per_1000_members")
p1("rate_gap_lo", min(abs(ur$gap))); p1("rate_gap_hi", max(abs(ur$gap))); d1("rate_gap_span", round(max(abs(ur$gap)), 1) - round(min(abs(ur$gap)), 1))
num("jkn24_txt", jkn24, f(jkn24 / 1e6, 2))
## the reading test of the share anchors
vv <- VAR[VAR$family %in% c("membership_province_share", "membership_ward_class_share") & !is.na(VAR$closer_reading), ]
n0("var_n", nrow(vv)); n0("var_w", sum(vv$closer_reading == "PSTV15 weighted")); n0("var_r", sum(vv$closer_reading == "record count"))
vm <- function(fam_, col) median(abs(vv[[col]][vv$family == fam_]), na.rm = TRUE)
d1("var_prov_w", vm("membership_province_share", "gap_weighted_pct"), 2); d1("var_prov_r", vm("membership_province_share", "gap_rawcount_pct"), 2)
d1("var_cls_w", vm("membership_ward_class_share", "gap_weighted_pct"), 2); d1("var_cls_r", vm("membership_ward_class_share", "gap_rawcount_pct"), 2)

## ---- RQ1: size and trend ------------------------------------------------------------------------------------------------------------
pt_ <- A$prev_year_total
n0("w15", yr_(pt_, 2015, "wt_pts")); n0("w24", yr_(pt_, 2024, "wt_pts")); d1("w_fold", yr_(pt_, 2024, "wt_pts") / yr_(pt_, 2015, "wt_pts"), 1)
mem_fold <- jkn24 / denom$jkn[1]; d1("mem_fold", mem_fold, 1)
r_ <- function(y) per100k(yr_(pt_, y, "wt_pts"), y)
n0("rate15", r_(2015)); n0("rate18", r_(2018)); n0("rate19", r_(2019)); n0("rate20", r_(2020)); n0("rate24", r_(2024)); d1("rate_fold", r_(2024) / r_(2015), 1)
p1("rate_rise", 100 * (r_(2024) / r_(2015) - 1), 0)
n0("rate_plat_lo", min(sapply(2019:2022, r_))); n0("rate_plat_hi", max(sapply(2019:2022, r_)))
p1("pand_drop", 100 * (r_(2019) - r_(2020)) / r_(2019), 0)
if (abs((r_(2019) - r_(2020)) / r_(2019) / (1 - e20 / e19) - 0.2) > 0.05) stop("The pandemic dip is no longer about a fifth of the dip for ear, nose and throat disease: edit the hypothesis reading.")
if (!(r_(2022) > r_(2019) && r_(2021) < r_(2019))) stop("The served rate no longer passes the level of 2019 in 2022 and not before.")
if (abs(bench_ratio <- 638 / r_(2024) - 7) > 0.5) stop("The served rate is no longer about one seventh of the benchmark prevalence: edit the sentence.")
n0("new24", A$incidence$wt_new[A$incidence$yr == 2024]); p1("new_share24", 100 * A$incidence$wt_new[A$incidence$yr == 2024] / yr_(pt_, 2024, "wt_pts"), 0)
p1("new_share16", 100 * A$incidence$wt_new[A$incidence$yr == 2016] / yr_(pt_, 2016, "wt_pts"), 0)
n0("n_stable", A$stable_n); n0("stable_lo", min(A$stable_prev$raw_pts)); n0("stable_hi", max(A$stable_prev$raw_pts))

## ---- RQ2: profile and geography -------------------------------------------------------------------------------------------------------
sp_ <- A$strata_patient; spv <- function(pat) sp_$pct_w[grepl(pat, sp_$grp, fixed = TRUE)]
p1("strata_unspec", spv("Unspecified")); p1("strata_focal", spv("Focal")); p1("strata_status", spv("Status")); p1("strata_gen", spv("Generalized"))
fd_ <- A$fktp_dx; p1("fktp_unspec", 100 * fd_$wt[grepl("Unspecified", fd_$grp)] / sum(fd_$wt), 1)
p1("hosp_unspec", t1v("Diagnostic Group", "Other/Unspecified Epilepsy (G40.5-9)", "FKRTL"))
sy_ <- A$subtype_year; gf_ <- function(pat) { w <- function(y) sy_$wt_pts[sy_$yr == y & grepl(pat, sy_$grp, fixed = TRUE)]; w(2024) / w(2015) }
d1("unspec_fold", gf_("Unspecified"), 1); d1("focal_fold", gf_("Focal"), 1); d1("gen_fold", gf_("Generalized"), 1)
if (!(gf_("Unspecified") > max(gf_("Focal"), gf_("Generalized"), gf_("Status")))) stop("The unspecified group no longer grows fastest: edit the sentence.")
pe_ <- A$peds_elderly
p1("peds_pct", pe_$pct_peds); p1("mid_pct", pe_$pct_18_59); p1("peds_gen", t1v("Age Group", "<18", "GeneralPop"))
p1("age60_pat", t1v("Age Group", ">=60", "Overall")); p1("age60_gen", t1v("Age Group", ">=60", "GeneralPop"))
p1("male_pat", t1v("Sex", "Male", "Overall")); p1("male_gen", t1v("Sex", "Male", "GeneralPop"))
py_ <- A$peds_year
p1("peds15", yr_(py_, 2015, "pct_peds")); p1("peds24", yr_(py_, 2024, "pct_peds"))
n0("peds_n15", yr_(py_, 2015, "wt_peds")); n0("peds_n24", yr_(py_, 2024, "wt_peds")); d1("peds_fold", yr_(py_, 2024, "wt_peds") / yr_(py_, 2015, "wt_peds"), 1)
d1("adult_fold", (yr_(py_, 2024, "wt_all") - yr_(py_, 2024, "wt_peds")) / (yr_(py_, 2015, "wt_all") - yr_(py_, 2015, "wt_peds")), 1)
rv <- function(ch, lv) A$repr_index$repr[A$repr_index$char == ch & A$repr_index$level == lv]
d1("ri_child", rv("Age Group", "<18"), 2); d1("ri_1839", rv("Age Group", "18-39"), 2); d1("ri_pbpu", rv("Membership Segment", "PBPU (Self-paying)"), 2); d1("ri_java", rv("Island", "Java"), 2)
p1("pbpu_pat", t1v("Membership Segment", "PBPU (Self-paying)", "Overall")); p1("pbpu_gen", t1v("Membership Segment", "PBPU (Self-paying)", "GeneralPop"))
p1("apbn_pat", t1v("Membership Segment", "PBI APBN", "Overall")); p1("apbn_gen", t1v("Membership Segment", "PBI APBN", "GeneralPop"))
p1("java_pat", t1v("Island", "Java", "Overall")); p1("java_gen", t1v("Island", "Java", "GeneralPop"))
si <- A$served_rate_island; si <- si[si$island != "Unknown", ]; siv <- function(i) si$rate_per100k[si$island == i]
n0("isl_bali", siv("Bali-Nusra")); n0("isl_java", siv("Java")); n0("isl_mp", siv("Maluku-Papua"))
n0("isl_lo_other", min(si$rate_per100k[si$island != "Maluku-Papua"]))
if (!(siv("Maluku-Papua") < 0.5 * min(si$rate_per100k[si$island != "Maluku-Papua"]) && abs(siv("Java") / siv("Maluku-Papua") - 3) < 0.5)) stop("Maluku-Papua is no longer about a third of Java and under half of the next lowest island group: edit the sentence.")
if (si$island[which.min(si$rate_per100k[si$island != "Maluku-Papua"])] != "Sulawesi" || si$island[which.max(si$rate_per100k)] != "Bali-Nusra") stop("The island group with the lowest rate outside Maluku-Papua is no longer Sulawesi, or the highest is no longer Bali-Nusa Tenggara.")
spv_ <- A$served_rate_prov; spv_ <- spv_[!grepl("diketahui|Unknown", spv_$prov_name), ]
hi <- spv_[which.max(spv_$rate_per100k), ]; lo <- spv_[which.min(spv_$rate_per100k), ]
num("prov_hi_name", hi$prov_name, hi$prov_name); num("prov_lo_name", lo$prov_name, lo$prov_name); n0("prov_hi", hi$rate_per100k); n0("prov_lo", lo$rate_per100k)
d1("prov_ratio", hi$rate_per100k / lo$rate_per100k, 1)
num("prov_ratio_words", hi$rate_per100k / lo$rate_per100k, if (hi$rate_per100k / lo$rate_per100k >= 8.5 && hi$rate_per100k / lo$rate_per100k < 9) "nearly nine" else f(hi$rate_per100k / lo$rate_per100k, 1))
sc_ <- A$spec_rate_prov; sc_ <- sc_[!grepl("diketahui|Unknown", sc_$prov_name), ]; sc_ <- sc_[order(-sc_$rate_per100k), ]
num("spec_hi_name", sc_$prov_name[1], sc_$prov_name[1]); n0("spec_hi", sc_$rate_per100k[1]); num("spec_lo_name", sc_$prov_name[nrow(sc_)], sc_$prov_name[nrow(sc_)]); n0("spec_lo", sc_$rate_per100k[nrow(sc_)])
n0("dist_med", median(A$district_prev$wt_pts)); n0("n_districts", nrow(A$district_prev))
p1("mf_prov", A$mf_geo$same_prov, 1); p1("mf_kab", A$mf_geo$same_kab)
p1("ref_same", 100 * A$referral_geo$same_kab / A$referral_geo$tot); p1("ref_cross_prov", 100 * A$referral_geo$cross_prov / A$referral_geo$tot)

## ---- RQ3: pathway ----------------------------------------------------------------------------------------------------------------------
cv_ <- A$coverage; cvp <- function(s) cv_$pct[cv_$grpc == s]
p1("route_fkrtl", cvp("FKRTL only")); p1("route_both", cvp("FKTP + FKRTL")); p1("route_fktp", cvp("FKTP only"))
p1("fktp_u18", t1v("Age Group", "<18", "FKTP")); p1("fkrtl_u18", t1v("Age Group", "<18", "FKRTL")); p1("fktp_60", t1v("Age Group", ">=60", "FKTP")); p1("fkrtl_60", t1v("Age Group", ">=60", "FKRTL"))
fy_ <- A$fktp_year
n0("fktp_c15", yr_(fy_, 2015, "wt")); n0("fktp_c24", yr_(fy_, 2024, "wt")); d1("fktp_fold", yr_(fy_, 2024, "wt") / yr_(fy_, 2015, "wt"), 1)
ss_ <- A$setting_split; p1("outpat_share", 100 * ss_$wt[grepl("Outpatient", ss_$setting)] / sum(ss_$wt), 1)
ow_ <- A$ownership; p1("pub_share", 100 * ow_$wt[ow_$owner == "Public"] / sum(ow_$wt), 1); p1("priv_share", 100 * ow_$wt[ow_$owner == "Private"] / sum(ow_$wt), 1)
rr_ <- A$referral_rate_year
p1("ref_rate15", yr_(rr_, 2015, "pct_via_fktp")); p1("ref_rate18", yr_(rr_, 2018, "pct_via_fktp")); p1("ref_rate24", yr_(rr_, 2024, "pct_via_fktp"))
p1("ref_rate_peak", max(rr_$pct_via_fktp)); p1("ref_rate_lo", min(rr_$pct_via_fktp[rr_$yr >= 2021])); p1("ref_rate_hi", max(rr_$pct_via_fktp[rr_$yr >= 2021]))
if (rr_$yr[which.max(rr_$pct_via_fktp)] != 2020) stop("The recorded referral no longer peaks in 2020: edit the sentence.")
rf_ <- A$referrer_type; rfv <- function(s) rf_$pct[rf_$perujuk == s][1]
p1("refr_pusk", rfv("Community Health Centre (Puskesmas)")); p1("refr_hosp", rfv("Hospital")); p1("refr_clin", rfv("Primary Clinic")); p1("refr_gp", rfv("General Practitioner"))
ey_ <- A$emergency_year; p1("igd_lo", min(ey_$pct_igd)); p1("igd_hi", max(ey_$pct_igd))

## ---- RQ4: continuity -------------------------------------------------------------------------------------------------------------------
rt_ <- A$retention
p1("single_pct", rt_$pct_single_year); p1("single_wt", rt_$wt_pct_single); p1("ge3_pct", rt_$pct_ge3_years); num("median_years", rt_$median_years_active, words_[rt_$median_years_active])
ptc <- A$pt; single_n <- sum(ptc$n_years_active == 1, na.rm = TRUE)
n0("single_n", single_n); n0("cens_n", A$incidence$raw_new[A$incidence$yr == 2024])
p1("cens_floor", 100 * (single_n - A$incidence$raw_new[A$incidence$yr == 2024]) / nrow(ptc), 1)
n0("deaths_n", A$mort_overall$deaths_pstv18); p1("crude_mort", A$mort_overall$crude_pct, 2)
p1("death_max_share", 100 * A$mort_overall$deaths_pstv18 / single_n, 1)
ai_ <- A$aed_intensity_year
d1("aed_lo", min(ai_$mean_visits), 2); d1("aed_hi", max(ai_$mean_visits), 2); n0("aed_med_lo", min(ai_$median_visits)); n0("aed_med_hi", max(ai_$median_visits))
d1("aed_py_fold", ai_$n_pt_years[ai_$yr == 2024] / ai_$n_pt_years[ai_$yr == 2015], 1); n0("aed_py15", ai_$n_pt_years[ai_$yr == 2015]); n0("aed_py24", ai_$n_pt_years[ai_$yr == 2024])
n0("gap_med", A$visit_gap$median_gap); p1("gap_gt365", A$visit_gap$pct_gap_gt365)

## ---- RQ5: status epilepticus and readmission ------------------------------------------------------------------------------------------
sty_ <- A$status_year
n0("status_ep_total", A$status_ed$n_ep); n0("status_raw15", yr_(sty_, 2015, "raw_episodes")); n0("status_raw24", yr_(sty_, 2024, "raw_episodes"))
n0("status_pts15", yr_(sty_, 2015, "raw_pts")); n0("status_pts24", yr_(sty_, 2024, "raw_pts"))
d1("status_fold", yr_(sty_, 2024, "raw_episodes") / yr_(sty_, 2015, "raw_episodes"), 1)
d1("raw_fold", yr_(pt_, 2024, "raw_pts") / yr_(pt_, 2015, "raw_pts"), 1)
p1("status_cfr", A$status_cfr$cfr_pct, 2); n0("status_inp", A$status_cfr$n_inp); n0("status_deaths", A$status_cfr$n_death)
p1("cfr_all", A$cfr_inp$cfr_pct, 2)
p1("status_igd", A$status_ed$pct_igd); p1("status_igd_lo", min(sty_$pct_via_igd)); p1("status_igd_hi", max(sty_$pct_via_igd))
p1("status_inp15", yr_(sty_, 2015, "pct_inpatient")); p1("status_inp24", yr_(sty_, 2024, "pct_inpatient"))
n0("readmit_index", A$readmit$n_index); n0("readmit_n", A$readmit$n_readmit30); p1("readmit_pct", A$readmit$pct_readmit30)

## ---- RQ6: stay, outcomes and comorbidity ----------------------------------------------------------------------------------------------
lg_ <- A$los; lgv <- function(pat, col) lg_[[col]][grepl(pat, lg_$grp, fixed = TRUE)]
d1("los_unspec", lgv("Unspecified", "mean_los"), 1); d1("los_focal", lgv("Focal", "mean_los"), 1); d1("los_status", lgv("Status", "mean_los"), 1)
n0("los_unspec_q1", lgv("Unspecified", "q1")); n0("los_unspec_q3", lgv("Unspecified", "q3")); n0("los_focal_q1", lgv("Focal", "q1")); n0("los_focal_q3", lgv("Focal", "q3"))
lc_ <- A$los_class; d1("los_a", lc_$mean_los[lc_$kelas_rs == "Hospital Class A"], 1); d1("los_d", lc_$mean_los[lc_$kelas_rs == "Hospital Class D"], 1)
lr_ <- lc_$mean_los[lc_$kelas_rs == "Hospital Class A"] / lc_$mean_los[lc_$kelas_rs == "Hospital Class D"]
d1("los_ratio", lr_, 1); num("los_ratio_words", lr_, if (lr_ >= 2.75 && lr_ < 3.25) "three" else f(lr_, 1))
if (!(lgv("Focal", "mean_los") > lgv("Status", "mean_los") && lgv("Status", "mean_los") > lgv("Unspecified", "mean_los"))) stop("The order of the length of stay by diagnostic group changed: edit the sentence.")
if (!(A$cfr_inp$cfr_pct > ENT_CFR && A$cfr_inp$cfr_pct < A$status_cfr$cfr_pct && A$mort_overall$crude_pct > ENT_CRUDE)) stop("The order of case fatality and mortality against the earlier analysis changed: edit the sentence.")
cm_ <- A$comorbid; cmv <- function(l) cm_$pct[cm_$komorbid == l]
p1("cm_stroke", cmv("Stroke (I60-69)")); p1("cm_ht", cmv("Hypertension (I10-15)")); p1("cm_dm", cmv("Diabetes (E10-14)")); p1("cm_mental", cmv("Mental Disorder (F0/F2/F3)"))
p1("cm_head", cmv("Head Injury (S00-09/T90)")); p1("cm_tumour", cmv("Brain Tumour/Neoplasm (C70-71/D33/D43)"))
cc_ <- A$comorbid_count; ccv <- function(k) cc_$pct[cc_$n_komorbid == k]
p1("cm_none", ccv("0")); p1("cm_one", ccv("1")); p1("cm_two", ccv("2")); p1("cm_three", ccv("3+"))
if (!(ccv("0") > 50 && abs(ccv("2") + ccv("3+") - 20) <= 3)) stop("The comorbidity count no longer has a majority with none and about one in five with two or more: edit the sentence.")

## ---- RQ7: cost (every figure on the verified amount, from the cost tables of R/03_load.R) ------------------------------------------------
bn <- function(key, v) num(key, v, f0(v))
bn("ct_bn15", yv(cy0, 2015, "total_bil_idr")); bn("ct_bn24", yv(cy0, 2024, "total_bil_idr")); d1("ct_sp_fold", yv(cy0, 2024, "total_bil_idr") / yv(cy0, 2015, "total_bil_idr"), 1)
bn("ct_cl15", yv(cy0, 2015, "n_claims")); bn("ct_cl24", yv(cy0, 2024, "n_claims"))
bn("ct_m15", yv(cy0, 2015, "mean_cost")); bn("ct_m24", yv(cy0, 2024, "mean_cost")); bn("ct_med15", yv(cy0, 2015, "median_cost")); bn("ct_med24", yv(cy0, 2024, "median_cost"))
num("ct_mean_para", mean_nom, CT$mean_para)
p1("ct_inp_spend", as.numeric(CT$inp_spend), 1); p1("ct_inp_claims", as.numeric(CT$inp_claims), 1)
num("ct_total_bn", sum(cs0$total_bil_idr), CT$total_bn); num("ct_blocks", NA, CT$blocks)
bn("ct_ns_mean", gv(K_NS, "mean_cost")); bn("ct_op_mean", gv(K_OP, "mean_cost"))
p1("ct_op_claims", 100 - as.numeric(CT$inp_claims), 1)
p1("ct_p1", as.numeric(CT$p1), 1); p1("ct_p5", as.numeric(CT$p5), 1); p1("ct_p10", as.numeric(CT$p10), 1)
if (!(pp(1) > pr_cv("T49_pareto.csv")[[2]][pr_cv("T49_pareto.csv")[[1]] == 1])) stop("The top 1% of patients no longer carry more of the spending than in the earlier analysis of prostate claims: edit the sentence.")
cb_ <- A$cbg_top
n0("cbg1_bn", cb_$total_bil_idr[1]); n0("cbg1_n", cb_$n_claims[1]); n0("cbg2_bn", cb_$total_bil_idr[2]); n0("cbg2_n", cb_$n_claims[2]); n0("cbg2_mean", cb_$mean_cost[2])
if (!grepl("PENYAKIT KRONIS KECIL LAIN-LAIN", cb_$cbg[1]) || !grepl("SERANGAN KEJANG RINGAN", cb_$cbg[2])) stop("The two largest case-mix groups changed: edit the sentence.")
vent <- cb_[grepl("VENTILASI MEKANIKAL LONG TERM", cb_$cbg), ]
num("cbg_vent_k", nrow(vent), words_[nrow(vent)]); n0("cbg_vent_bn", sum(vent$total_bil_idr)); n0("cbg_vent_n", sum(vent$n_claims))
n0("cbg_vent_hi", max(vent$mean_cost)); n0("cbg_vent_lo", min(vent$mean_cost))
num("ct_em15", NA, CT$em15); num("ct_em24", NA, CT$em24); num("ct_edrop", NA, CT$edrop)
num("ct_md15", NA, CT$md15); num("ct_mdlow", NA, CT$mdlow); num("ct_md24", NA, CT$md24); num("ct_ylow", CT$ylow, as.character(CT$ylow)); num("ct_mdfactor", NA, CT$mdfactor)
p1("ct_sh15", as.numeric(CT$sh15), 1); p1("ct_sh24", as.numeric(CT$sh24), 1); d1("ct_sgrow", as.numeric(CT$sgrow), 1); d1("ct_agrow", as.numeric(CT$agrow), 1)

## ---- RQ8: inequality -------------------------------------------------------------------------------------------------------------------
sg_ <- A$ses_gradient; as_ <- A$age_std_seg; ssp_ <- A$ses_gradient_spec
sgv <- function(s) sg_$rate_per1000[sg_$segmen == s]; asv <- function(s) as_$std_rate_per1000[as_$segmen == s]; spv2 <- function(s) ssp_$rate_per100k[ssp_$segmen == s]
d1("ses_ratio_crude", max(sg_$rate_per1000) / min(sg_$rate_per1000), 1); d1("ses_ratio_std", max(as_$std_rate_per1000) / min(as_$std_rate_per1000), 1)
if (!identical(unname(as_$segmen[order(-as_$std_rate_per1000)]), unname(sg_$segmen[order(-sg_$rate_per1000)]))) stop("Standardisation reorders the segments: edit the sentence.")
d1("ses_pbpu", sgv("PBPU (Self-paying)"), 2); d1("ses_apbn", sgv("PBI APBN"), 2); d1("ses_apbd", sgv("PBI APBD"), 2); d1("ses_nw", sgv("Non-worker"), 2); d1("ses_ppu", sgv("PPU"), 2)
d1("std_nw", asv("Non-worker"), 2); d1("std_ppu", asv("PPU"), 2)
oth <- setdiff(sg_$segmen, c("Non-worker", "PPU")); d1("std_other_move", max(abs(sapply(oth, asv) - sapply(oth, sgv))), 2)
d1("ses_ppu_apbn", sgv("PPU") / sgv("PBI APBN"), 1)
d1("spec_seg_ratio", max(ssp_$rate_per100k) / min(ssp_$rate_per100k), 1); d1("spec_pbpu", spv2("PBPU (Self-paying)"), 1); d1("spec_apbn", spv2("PBI APBN"), 1)
gs_ <- A$genpop_seg; p1("sub_share", 100 * sum(gs_$wt[gs_$seg %in% c(2, 3)]) / sum(gs_$wt), 1)
if (!all(ssp_$segmen[order(ssp_$rate_per100k)][1:2] %in% c("PBI APBN", "PBI APBD")) || !all(sg_$segmen[order(sg_$rate_per1000)][1:2] %in% c("PBI APBN", "PBI APBD"))) stop("The two subsidised segments are no longer the two lowest: edit the sentence.")
