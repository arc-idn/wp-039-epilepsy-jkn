# Step 7. Figures of the paper, one function per figure. Each returns the ggplot that its chunk in the text prints; the title, the note and the
# source of each figure are written in its caption in the text. Reads the objects of R/03_load.R and R/06_numbers.R, the chart theme and the
# colours of R/04_house.R; every figure also writes the numbers it shows to outputs/tables/<figure>_fig<n>.csv. The axes are black lines on every
# chart (theme_arc).

# ---- Conceptual framework: no data ----------------------------------------------------------------------------------------------
# the pathway of a person with epilepsy in JKN and what claims record at each step; reads nothing; writes outputs/tables/framework_fig1.csv.
f_framework <- function() {
  wrap <- function(x, w = 17) vapply(x, function(s) paste(strwrap(s, w), collapse = "\n"), "")
  step <- c("Seizures in the community", "Contact with primary care (FKTP)", "Referral to a hospital (FKRTL)", "Hospital care: clinic, emergency, admission", "Care over the years")
  seen <- c("Not recorded: only the person who reaches a covered service appears", "Primary-care diagnosis, mostly without a seizure type; capitation, so no fee per visit",
            "Referral number and type of the referring facility", "Diagnoses, status epilepticus code, case-mix group, stay and verified amount", "Years with a claim, readmission, in-hospital death, cost")
  hyp  <- c("H1, H2", "H3, H4", "H3, H5", "H5, H6", "H4, H7")
  xmin <- 1 + (0:4) * 19.8; w <- 17.8
  top  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 46, y1 = 66, lab = wrap(step), tag = hyp)
  mid  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 18, y1 = 38, lab = wrap(seen))
  out  <- data.frame(x0 = 1, x1 = 99, y0 = 3, y1 = 12,
    lab = "Outside claims: people with seizures who do not seek care, antiseizure medicines dispensed, seizure counts, electroencephalogram and imaging results, care paid out of pocket, deaths outside hospital")
  addXL("framework_fig1", rbind(data.frame(row = "pathway", label = step), data.frame(row = "recorded in claims", label = seen), data.frame(row = "outside claims", label = out$lab)))
  sz <- 3.5
  ggplot2::ggplot() +
    ggplot2::geom_rect(data = top, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = 69.5, label = tag), size = sz, fontface = "bold", colour = ARC_INK) +
    ggplot2::geom_segment(data = top[-5, ], ggplot2::aes(x = x1, xend = x1 + 2, y = 56, yend = 56), colour = "black", linewidth = 0.5,
                          arrow = grid::arrow(length = grid::unit(2.2, "mm"), type = "closed")) +
    ggplot2::geom_segment(data = top, ggplot2::aes(x = (x0 + x1) / 2, xend = (x0 + x1) / 2, y = y0, yend = 38), colour = "black", linewidth = 0.4, linetype = "22") +
    ggplot2::geom_rect(data = mid, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = mid, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_rect(data = out, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5, linetype = "22") +
    ggplot2::geom_text(data = out, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = vapply(lab, function(s) paste(strwrap(s, 80), collapse = "\n"), "")),
                       size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::scale_x_continuous(limits = c(0, 100), expand = c(0, 0)) + ggplot2::scale_y_continuous(limits = c(0, 72), expand = c(0, 0)) +
    ggplot2::theme_void() + ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA), plot.margin = ggplot2::margin(4, 4, 4, 4))
}

# The published shares follow the weighted reading, and it is not close; reads the objects built above
f_variants <- function() {
  if (!is.null(VAR)) {
    v <- VAR[VAR$family %in% c("membership_province_share","membership_ward_class_share") & !is.na(VAR$closer_reading),]
    d <- rbind(data.frame(g=abs(v$gap_weighted_pct), r="PSTV15 weighted"),
               data.frame(g=abs(v$gap_rawcount_pct), r="Record count"))
    ggplot(d, aes(x=r, y=g, fill=r)) +
      geom_boxplot(width=.45, outlier.size=1) +
      scale_fill_manual(values=c(`PSTV15 weighted`=NAVY, `Record count`=AMBER), guide="none") +
      labs(x = NULL, y="Absolute gap from the published share (%)") + th()
  }
}

# The sample roster is larger than the published membership in every year; reads ANC (anchor table)
f_anchor_member <- function() {
  d <- fam("membership_national_level")
  ggplot(d, aes(x=year, y=gap, fill=gated)) + geom_col(width=.62) +
    geom_hline(yintercept=c(-2,2), linetype="22", colour=RED) +
    scale_fill_manual(values=c(no=GREY, yes=NAVY), name="Gated") + scale_x_continuous(breaks=2015:2023) +
    labs(x = NULL, y="Gap (%)") + th()
}

# The ratio does not survive either, and it fails in the same direction every time; reads ANC (anchor table)
f_anchor_rate <- function() {
  d <- fam("utilisation_rate_per_1000_members"); d$lab <- paste0(d$stratum," ",d$year)
  ggplot(d, aes(x=reorder(lab, gap), y=gap, fill=stratum)) + geom_col(width=.6) + coord_flip() +
    geom_hline(yintercept=c(-10,10), linetype="22", colour=RED) +
    scale_fill_manual(values=c(RJTL=NAVY, RITL=AMBER), name=NULL,
      labels=c(RITL="Referral inpatient", RJTL="Referral outpatient")) +
    labs(x = NULL, y="Gap (%)") + th()
}

# Ten thousand epilepsy patients out of a 2.6 million member roster; reads A$cohort_flow
f_cohort <- function() {
  cf2 <- A$cohort_flow
  d <- data.frame(step=factor(c("Roster","Any referral claim","Epilepsy referral dx","Epilepsy primary care","Analytic cohort"),
          levels=rev(c("Roster","Any referral claim","Epilepsy referral dx","Epilepsy primary care","Analytic cohort"))),
         n=c(cf2$member_cohort, cf2$any_fkrtl_claim, cf2$epi_dx_pts, cf2$fktp_epi_pts, cf2$analytic_cohort))
  ggplot(d, aes(x=step, y=n)) + geom_col(fill=NAVY, width=.62) +
    geom_text(aes(label=fmt(n)), hjust=-0.08, size=3.2, colour=NAVY) + coord_flip() +
    scale_y_continuous(labels=scales::comma, expand=expansion(mult=c(0,.18))) +
    labs(x = NULL, y="Unique members, raw sample") + th()
}

# The excluded seizure codes outnumber the epilepsy cohort itself; reads A$cohort_flow, A$excluded_codes
f_excluded <- function() {
  ec2 <- A$excluded_codes
  d <- data.frame(g=factor(c("Epilepsy cohort (G40/G41)","Febrile convulsions (R56.0)","Convulsions NOS (R56.8)"),
                  levels=c("Convulsions NOS (R56.8)","Febrile convulsions (R56.0)","Epilepsy cohort (G40/G41)")),
                  n=c(A$cohort_flow$analytic_cohort, ec2$r560_febrile_pts, ec2$r568_convuls_nos_pts))
  ggplot(d, aes(x=g, y=n, fill=g)) + geom_col(width=.6) + coord_flip() +
    geom_text(aes(label=fmt(n)), hjust=-0.1, size=3.2, colour=NAVY) +
    scale_fill_manual(values=c(GREY,GREY,NAVY), guide="none") +
    scale_y_continuous(expand=expansion(mult=c(0,.16))) +
    labs(x = NULL, y="Raw sample patients") + th()
}

# Three quarters of epilepsy in the scheme is coded without a seizure type; reads A$strata_patient
f_strata <- function() {
  ggplot(A$strata_patient, aes(x=reorder(grp, pct_w), y=pct_w)) + geom_col(fill=BLUE, width=.55) +
    geom_text(aes(label=paste0(pct_w,"%")), hjust=-0.12, size=3.2, colour=NAVY) + coord_flip() +
    scale_y_continuous(expand=expansion(mult=c(0,.14))) +
    labs(x = NULL, y="Share of served patients (%)") + th()
}

# The unspecified group grows fastest, so coding does not improve with volume; reads A$subtype_year
f_subtype <- function() {
  ggplot(A$subtype_year, aes(x=yr, y=wt_pts/1000, colour=grp)) + geom_line(linewidth=.95) + geom_point(size=1.7) +
    scale_colour_manual(values=COLS7, name=NULL) + yrx() +
    scale_y_continuous(limits=c(0,NA), labels=scales::comma) + guides(colour=guide_legend(nrow=2)) +
    labs(x = NULL, y="Weighted patients (thousands)") + th()
}

# Nine patients in ten reach a hospital at some point; reads A$coverage
f_coverage <- function() {
  ggplot(A$coverage, aes(x=reorder(grpc, pct), y=pct)) + geom_col(fill=TEAL, width=.55) +
    geom_text(aes(label=paste0(pct,"%")), hjust=-0.12, size=3.2, colour=NAVY) + coord_flip() +
    scale_y_continuous(expand=expansion(mult=c(0,.16))) +
    labs(x = NULL, y="Share of served patients (%)") + th()
}

# Two patients in three are seen in a single year and never again; reads A$retention
f_retention <- function() {
  rt <- A$retention
  d <- data.frame(g=factor(c("One year only","Two years","Three years or more"),
                           levels=c("One year only","Two years","Three years or more")),
                  p=c(rt$pct_single_year, 100-rt$pct_single_year-rt$pct_ge3_years, rt$pct_ge3_years))
  ggplot(d, aes(x=g, y=p, fill=g)) + geom_col(width=.55) +
    geom_text(aes(label=sprintf("%.1f%%", p)), vjust=-0.5, size=3.4, colour=NAVY) +
    scale_fill_manual(values=c(RED, AMBER, TEAL), guide="none") +
    scale_y_continuous(limits=c(0,75), expand=expansion(mult=c(0,.05))) +
    labs(x = NULL, y="Share of patients (%)") + th()
}

# An active epilepsy patient generates about three contacts a year, and that has not changed; reads A$aed_intensity_year
f_aed <- function() {
  ai <- A$aed_intensity_year
  ggplot(ai, aes(x=yr)) +
    geom_line(aes(y=mean_visits, colour="Mean"), linewidth=1.05) +
    geom_line(aes(y=median_visits, colour="Median"), linewidth=1.05) +
    geom_point(aes(y=mean_visits, colour="Mean"), size=2.2) +
    geom_point(aes(y=median_visits, colour="Median"), size=2.2) +
    scale_colour_manual(values=c(Mean=NAVY, Median=AMBER), name=NULL) +
    yrx() + scale_y_continuous(limits=c(0,NA)) +
    labs(x = NULL, y="Contacts per patient-year") + th()
}

# Two columns that do not behave: the admitted share halves and the emergency flag never fires; reads A$status_year
f_status_share <- function() {
  sy3 <- A$status_year
  d <- rbind(data.frame(yr=sy3$yr, v=sy3$pct_inpatient, k="Managed as inpatient"),
             data.frame(yr=sy3$yr, v=sy3$pct_via_igd,   k="Recorded via emergency"))
  ggplot(d, aes(x=yr, y=v, colour=k)) + geom_line(linewidth=1.05) + geom_point(size=2.2) +
    scale_colour_manual(values=c(`Managed as inpatient`=NAVY, `Recorded via emergency`=RED), name=NULL) +
    yrx() + scale_y_continuous(limits=c(0,100)) + guides(colour=guide_legend(nrow=2)) +
    labs(x = NULL, y="Share of status episodes (%)") + th()
}

# Status epilepticus episodes rise nearly eightfold across the decade; reads A$status_year
f_status <- function() {
  sy2 <- A$status_year
  ggplot(sy2, aes(x=yr, y=raw_episodes)) + geom_col(fill=RED, width=.62) +
    geom_text(aes(label=raw_episodes), vjust=-0.5, size=3, colour=NAVY) +
    yrx() + scale_y_continuous(limits=c(0,NA), expand=expansion(mult=c(0,.14))) +
    labs(x = NULL, y="Raw status epilepticus episodes") + th()
}

# The served rate rises by three quarters, with a flat middle and a late acceleration; reads A$prev_year_total
f_prev_year <- function() {
  pv <- A$prev_year_total; pv$per100k <- per100k(pv$wt_pts, pv$yr)
  ggplot(pv, aes(x=yr, y=per100k)) + geom_line(colour=NAVY, linewidth=1.1) + geom_point(colour=NAVY, size=2.6) +
    geom_text(aes(label=fmt(per100k)), vjust=-1.0, size=3, colour=NAVY) +
    yrx() + scale_y_continuous(limits=c(0,NA), expand=expansion(mult=c(0,.14))) +
    labs(x = NULL, y="Served epilepsy patients per 100,000 members") + th()
}

# Nearly half of the patients seen in any year are appearing for the first time; reads A$incidence, A$prev_year_total
f_incidence <- function() {
  inc <- A$incidence; inc$v <- per100k(inc$wt_new, inc$yr)
  pv <- A$prev_year_total; pv$v <- per100k(pv$wt_pts, pv$yr)
  d <- rbind(data.frame(yr=pv$yr, v=pv$v, s="All served patients"), data.frame(yr=inc$yr, v=inc$v, s="First observed contact"))
  ggplot(d, aes(x=yr, y=v, colour=s)) + geom_line(linewidth=1) + geom_point(size=2.2) +
    scale_colour_manual(values=c(`All served patients`=NAVY, `First observed contact`=TEAL), name=NULL) +
    yrx() + scale_y_continuous(limits=c(0,NA)) +
    labs(x = NULL, y="Per 100,000 members") + th()
}

# A third children, half working-age adults, a sixth elderly; reads A$peds_elderly
f_agestruct <- function() {
  pe2 <- A$peds_elderly
  d <- data.frame(g=factor(c("Under 18","18 to 59","60 and over"), levels=c("60 and over","18 to 59","Under 18")),
                  p=c(pe2$pct_peds, pe2$pct_18_59, pe2$pct_elderly))
  ggplot(d, aes(x=g, y=p, fill=g)) + geom_col(width=.55) + coord_flip() +
    geom_text(aes(label=sprintf("%.1f%%", p)), hjust=-0.12, size=3.3, colour=NAVY) +
    scale_fill_manual(values=c(AMBER,NAVY,PURPLE), guide="none") +
    scale_y_continuous(expand=expansion(mult=c(0,.16))) +
    labs(x = NULL, y="Share of served patients (%)") + th()
}

# A third of served epilepsy patients are children, and the share is drifting down; reads A$peds_year
f_peds <- function() {
  ggplot(A$peds_year, aes(x=yr, y=pct_peds)) + geom_line(colour=PURPLE, linewidth=1.1) + geom_point(colour=PURPLE, size=2.5) +
    yrx() + scale_y_continuous(limits=c(0,NA)) +
    labs(x = NULL, y="Paediatric share (%)") + th()
}

# Children and self-paying members are over-represented; the subsidised segments are not; reads A$repr_index
f_repr <- function() {
  ggplot(A$repr_index, aes(x=reorder(level, repr), y=repr, fill=repr>=1)) +
    geom_col(width=.62) + geom_hline(yintercept=1, colour=NAVY, linewidth=.5) + coord_flip() +
    scale_fill_manual(values=c(`TRUE`=TEAL, `FALSE`=RED), guide="none") +
    facet_wrap(~char, scales="free_y", ncol=2) +
    labs(x = NULL, y="Representation ratio") + th(10)
}

# Maluku and Papua are served at a third of the rate of Bali and Java; reads A$served_rate_island
f_island_rate <- function() {
  d <- A$served_rate_island; d <- d[!grepl("diketahui|Unknown", d$island),]
  ggplot(d, aes(x=reorder(island, rate_per100k), y=rate_per100k)) + geom_col(fill=NAVY, width=.6) +
    geom_text(aes(label=fmt(rate_per100k)), hjust=-0.1, size=3.2, colour=NAVY) + coord_flip() +
    scale_y_continuous(expand=expansion(mult=c(0,.16))) +
    labs(x = NULL, y="Served patients per 100,000 members") + th()
}

# Bali is served at nearly nine times the rate of Papua; reads A$served_rate_prov
f_prov_rate <- function() {
  d <- A$served_rate_prov; d <- d[!grepl("diketahui|Unknown", d$prov_name),]
  ggplot(d, aes(x=reorder(prov_name, rate_per100k), y=rate_per100k, fill=island)) +
    geom_col(width=.7) + coord_flip() + scale_fill_manual(values=COLS7, name=NULL) +
    labs(x = NULL, y="Served patients per 100,000 members") + th(10)
}

# Specialist reach follows the same provincial ordering as overall contact; reads A$spec_rate_prov
f_spec_prov <- function() {
  d <- A$spec_rate_prov; d <- d[!grepl("diketahui|Unknown", d$prov_name),]
  ggplot(d, aes(x=reorder(prov_name, rate_per100k), y=rate_per100k, fill=island)) +
    geom_col(width=.7) + coord_flip() + scale_fill_manual(values=COLS7, name=NULL) +
    labs(x = NULL, y="Specialist-seen patients per 100,000 members") + th(10)
}

# A cohort of 10,360 spread over 507 districts is sampling noise below the province; reads A$district_prev
f_district <- function() {
  ggplot(A$district_prev, aes(x=wt_pts)) + geom_histogram(bins=48, fill=BLUE, colour="white", linewidth=.2) +
    scale_x_continuous(labels=scales::comma) +
    labs(x="Weighted patients in the district", y="Districts") + th()
}

# Epilepsy care is overwhelmingly outpatient at both tiers; reads A$util_year
f_util <- function() {
  ggplot(A$util_year, aes(x=yr, y=wt_visits, fill=level)) + geom_col(position="stack", width=.68) +
    scale_fill_manual(values=c(NAVY,BLUE,AMBER), name=NULL) + yrx() +
    scale_y_continuous(labels=scales::comma) + guides(fill=guide_legend(nrow=1)) +
    labs(x = NULL, y="Weighted contacts") + th()
}

# Recorded referral rises to about three fifths and then stops rising; reads A$referral_rate_year
f_referral <- function() {
  rr3 <- A$referral_rate_year
  ggplot(rr3, aes(x=yr, y=pct_via_fktp)) + geom_line(colour=NAVY, linewidth=1.05) + geom_point(colour=NAVY, size=2.4) +
    yrx() + scale_y_continuous(limits=c(0,NA)) +
    labs(x = NULL, y="Episodes with a recorded referral (%)") + th()
}

# The emergency flag sits near one per cent for a disease whose defining event is a seizure; reads A$emergency_year
f_emergency <- function() {
  ggplot(A$emergency_year, aes(x=yr, y=pct_igd)) + geom_line(colour=RED, linewidth=1.05) + geom_point(colour=RED, size=2.4) +
    yrx() + scale_y_continuous(limits=c(0,3)) +
    labs(x = NULL, y="Emergency share of referral episodes (%)") + th()
}

# A class A hospital keeps an epilepsy patient three times as long as a class D; reads A$los_class
f_los <- function() {
  ggplot(A$los_class, aes(x=reorder(kelas_rs, mean_los), y=mean_los)) + geom_col(fill=TEAL, width=.6) +
    geom_text(aes(label=sprintf("%.1f", mean_los)), hjust=-0.15, size=3.2, colour=TEAL) + coord_flip() +
    scale_y_continuous(expand=expansion(mult=c(0,.16))) +
    labs(x = NULL, y="Mean length of stay (days)") + th()
}

# Stroke leads the comorbidity profile, which is what an adult-onset epilepsy cohort looks like; reads A$comorbid
f_comorbid <- function() {
  ggplot(A$comorbid, aes(x=reorder(komorbid, pct), y=pct)) + geom_col(fill=BLUE, width=.62) +
    geom_text(aes(label=paste0(pct,"%")), hjust=-0.12, size=3.2, colour=NAVY) + coord_flip() +
    scale_y_continuous(expand=expansion(mult=c(0,.18))) +
    labs(x = NULL, y="Share of patients (%)") + th()
}

# Epilepsy spend against the mean claim (the title is computed from the table); reads A$cost_year
f_cost_year <- function() {
  cy2 <- A$cost_year
  ggplot(cy2, aes(x=yr, y=total_bil_idr)) + geom_col(fill=NAVY, width=.62) +
    geom_text(aes(label=fmt(total_bil_idr)), vjust=-0.6, size=3, colour=NAVY) +
    yrx() + scale_y_continuous(limits=c(0,NA), expand=expansion(mult=c(0,.14)), labels=scales::comma) +
    labs(x = NULL, y="Weighted spend (IDR bn)") + th()
}

# Inpatient share of spend against its share of claims (the title is computed from the table); reads A$cost_setting
f_cost_setting <- function() {
  ggplot(A$cost_setting, aes(x=reorder(kategori, total_bil_idr), y=total_bil_idr)) +
    geom_col(fill=AMBER, width=.6) + geom_text(aes(label=fmt(total_bil_idr)), hjust=-0.12, size=3.2, colour=NAVY) +
    coord_flip() + scale_y_continuous(expand=expansion(mult=c(0,.20)), labels=scales::comma) +
    labs(x = NULL, y="Weighted spend (IDR bn)") + th()
}

# Concentration of spend (the title is computed from the table); reads A$pareto
f_pareto <- function() {
  pa <- A$pareto; d <- rbind(data.frame(x=0,y=0), data.frame(x=pa$top_pct, y=pa$spend_share))
  ggplot(d, aes(x=x, y=y)) + geom_line(colour=NAVY, linewidth=1.1) + geom_point(colour=NAVY, size=2.6) +
    geom_abline(slope=1, intercept=0, linetype="22", colour=GREY) +
    scale_x_continuous(limits=c(0,20)) + scale_y_continuous(limits=c(0,NA)) +
    labs(x="Top share of patients (%)", y="Share of spend (%)") + th()
}

# The median status episode collapses (the title and the factor are computed from the table); reads A$status_cost_per_ep
f_status_cost <- function() {
  se2 <- A$status_cost_per_ep
  ggplot(se2, aes(x=yr)) +
    geom_line(aes(y=mean_cost_per_ep/1e6, colour="Mean"), linewidth=1.05) +
    geom_line(aes(y=median_cost_per_ep/1e6, colour="Median"), linewidth=1.05) +
    geom_point(aes(y=mean_cost_per_ep/1e6, colour="Mean"), size=2.2) +
    geom_point(aes(y=median_cost_per_ep/1e6, colour="Median"), size=2.2) +
    scale_colour_manual(values=c(Mean=NAVY, Median=RED), name=NULL) +
    yrx() + scale_y_continuous(limits=c(0,NA)) +
    labs(x = NULL, y="Cost per status episode (IDR mn)") + th()
}

# Twelve largest case-mix groups by epilepsy spend; reads A$cbg_top
f_cbg <- function() {
  cg2 <- A$cbg_top; cg2$lab <- substr(cg2$cbg, 1, 46)
  ggplot(head(cg2[order(-cg2$total_bil_idr),],12), aes(x=reorder(lab, total_bil_idr), y=total_bil_idr)) +
    geom_col(fill=BLUE, width=.7) + coord_flip() +
    scale_y_continuous(expand=expansion(mult=c(0,.10)), labels=scales::comma) +
    labs(x = NULL, y="Weighted spend (IDR bn)") + th(10)
}

# Age standardisation barely moves the epilepsy gradient, unlike the prostate one; reads A$age_std_seg, A$ses_gradient
f_agestd <- function() {
  a <- A$ses_gradient[,c("segmen","rate_per1000")]; names(a)[2] <- "crude"
  b <- A$age_std_seg[,c("segmen","std_rate_per1000")]; names(b)[2] <- "std"
  d <- merge(a,b,by="segmen")
  dd <- rbind(data.frame(seg=d$segmen, v=d$crude, k="Crude"), data.frame(seg=d$segmen, v=d$std, k="Age-standardised"))
  dd$k <- factor(dd$k, levels=c("Crude","Age-standardised"))
  ggplot(dd, aes(x=reorder(seg, v), y=v, fill=k)) + geom_col(position="dodge", width=.68) + coord_flip() +
    scale_fill_manual(values=c(Crude=GREY, `Age-standardised`=NAVY), name=NULL) +
    labs(x = NULL, y="Patients per 1,000 members") + th()
}

# Both subsidised segments reach specialist epilepsy care least; reads A$ses_gradient_spec
f_ses_spec <- function() {
  ggplot(A$ses_gradient_spec, aes(x=reorder(segmen, rate_per100k), y=rate_per100k, fill=pbi)) +
    geom_col(width=.62) + geom_text(aes(label=fmt(rate_per100k)), hjust=-0.12, size=3.2, colour=NAVY) +
    coord_flip() + scale_fill_manual(values=c(NAVY, AMBER), name=NULL) +
    scale_y_continuous(expand=expansion(mult=c(0,.18))) +
    labs(x = NULL, y="Specialist-seen patients per 100,000 members") + th()
}
