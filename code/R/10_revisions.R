# Step 10. The rows of the revision history (Appendix A.5). Editions 1 to 4 are as published. The row of edition 5 is written from the cost tables themselves:
# every cost figure quoted in the text, old (claimed amount, FKL47, the engine tables of 5 September 2026) to new (verified, FKL48). The row of edition 6
# lists the corrections of this edition, old to new, with the new figures read from the number register. Reads list A, the cost tables of R/03_load.R and
# the number register of R/06_numbers.R; writes nothing.
ROWS_OLD <- c(
  r"---(| 1 | 1 August 2026 | First edition. |)---",
  r"---(| 2 | 5 September 2026 | Rebuilt to the stage-5 depth contract: the engine was re-run and all 65 aggregates reproduced; an external anchor gate on 89 published DJSN values was added (43 gated, 6 held out, 18 not reproducible; verdict FAIL) with the Papua adjudication and the reading test. The August editions were archived and an Indonesian edition at this depth is outstanding. |)---",
  r"---(| 3 | 8 September 2026 | Executable technical edition with every source block visible; text and numbers as in edition 2. |)---",
  r"---(| 4 | 7 November 2026 | ARC house layout, one Quarto source in English reading its inputs from the folder; every table and number identical to edition 3 except the corrections below. Corrections: (1) Table 45, three or more conditions: the 15.3 per cent printed before was in part an artefact of missing diagnosis fields filed as three or more (its rows implied 7,931 condition records against 6,890 for the same five conditions in Table 44); the count is now recomputed from the hospital diagnosis rows of the 9,467 patients (none 57.1 to 61.3 per cent, one 17.2 to 18.0, two 10.3 to 10.6, three or more 15.3 to 10.1). (2) Table 44 shares are over the 9,467 patients with a hospital claim, not all 10,360 (stroke 20.8 to 22.8, hypertension 20.3 to 22.3, diabetes 9.9 to 10.8, mental disorder 8.8 to 9.6, ischaemic heart disease 6.7 to 7.3, tuberculosis 6.5 to 7.1, head injury 5.1 to 5.6, brain tumour 2.6 to 2.9); patient counts unchanged. (3) The text no longer says "eight tracked comorbidities" for the count in Table 45, which covers five, and "a substantial minority" with heavy multimorbidity is now "a minority". (4) Twenty section cross-references pointed at the wrong section (the Summary carried number 1, so each number read one too low, and three named a section that does not hold the content); they now name the section. (5) The reproduction table names the files of the folder. The long descriptive subtitle was replaced by the data line. |)---")
old_f <- cost_figs(OLD, A); new_f <- cost_figs(NEW, A)
rel <- abs(new_f - old_f) / pmax(abs(old_f), 1)
rel[is.na(rel)] <- as.numeric(is.na(old_f) != is.na(new_f))[is.na(rel)]   # a figure that appears or disappears counts as changed
show <- function(x, nm) if (grepl("per cent$|IDR bn$", nm)) f1(x) else f0(x)
headline <- c("Spend in 2015, IDR bn", "Spend in 2024, IDR bn", "Spend 2015 to 2024, all categories, IDR bn",
              "Mean cost per claim in 2024, IDR", "Inpatient share of spend, per cent", "Median cost per status episode in 2024, IDR")
fmt_pair <- function(nm) sprintf("%s %s to %s", sub(", (IDR bn|IDR|per cent)$", " (\\1)", nm), show(old_f[[nm]], nm), show(new_f[[nm]], nm))
chg <- if (max(rel) < 0.001) {
  paste0("every rupiah figure moves by under 0.1 per cent (headline: ", paste(vapply(headline, fmt_pair, ""), collapse = "; "), ")")
} else {
  paste0("figures that change, old (claimed) to new (verified): ", paste(vapply(names(old_f)[rel > 0], fmt_pair, ""), collapse = "; "))
}
row5 <- paste0("| 5 | 8 November 2026 | Every cost figure is now on the verified amount (FKL48, verified by BPJS Kesehatan), where editions 1 to 4 summed the amount claimed by the hospital (FKL47). The cost tables (Tables 46 to 51) are rebuilt in R from the raw hospital claims in the folder (`R/01_cost.R`); the same code on the claimed amount first reproduced the engine tables of 5 September 2026 exactly. Table 46a sets claimed against verified spending by year. Tables and figures that carry no rupiah are unchanged from edition 4; in the cost text: ", chg, ". The cost sentences and the titles of the cost figures are now written from the tables, so they follow the amount. The title of the category figure said two thirds of spend on four per cent of the claims, while its table gave ", f1(old_f[["Inpatient share of spend, per cent"]]), " per cent of spend on ", f1(100 * sum(OLD$cost_setting$n_claims[OLD$cost_setting$kategori %in% c(K_NS, K_SI)]) / sum(OLD$cost_setting$n_claims)), " per cent of the claims on the claimed amount; it now states what the table shows. |")

row6 <- paste0("| 6 | 19 November 2026 | Rewritten as a paper with an abstract, eight research questions, a framework with seven hypotheses, a data section with the anchor gate, methods, results by research question, a discussion with the literature, data still required, answers to the research questions and references; the language of every section was revised, and a conceptual figure of the pathway was added. Every table and figure of edition 5 is kept (A.3). Every number in the text is now computed from the tables (the register in the output folder). Corrections, old to new: ",
  "(1) The series of contacts per patient-year is described as the engine computes it, primary-care epilepsy contacts per patient-year among patients with a primary-care contact; the text described the contacts of all active patients. ",
  "(2) The stable cohort is described as the engine defines it, patients with a first claim in 2015 or 2016 and a last claim in 2023 or 2024; the text said members present in every roster. ",
  "(3) Men are ", N$male_pat$text, " of the cohort, where the text gave 53.7% (the primary-care column). ",
  "(4) Java holds ", N$java_pat$text, " of the patients, where the text gave 61.3%. ",
  "(5) Five island groups, not four, form the band from ", N$isl_lo_other$text, " to ", N$isl_bali$text, " per 100,000 members. ",
  "(6) The served rate stayed between ", N$rate_plat_lo$text, " and ", N$rate_plat_hi$text, " from 2019 to 2022 (four years, not five) and rose to ", f(r_(2023), 0), " in 2023. ",
  "(7) The served rate grew ", N$rate_fold$text, "-fold and not \"roughly doubled\" against membership that grew ", N$mem_fold$text, "-fold. ",
  "(8) If every patient first seen in 2024 returned, the single-year share would fall from ", N$single_pct$text, " to ", N$cens_floor$text, ", about one patient in two and not two in five. ",
  "(9) Patients aged 18 years and over grew ", N$adult_fold$text, "-fold, where the text gave a range of 2.6-fold to 5.4-fold. ",
  "(10) Against the benchmark prevalence of ", N$bench_fiest$text, " per 100,000 people [@fiest2017] the served rate is about one seventh, where the text gave a factor of five to eleven against a range of 500 to 1,000 per 100,000 without a source. ",
  "(11) The two subsidised segments hold ", N$sub_share$text, " of the membership, where the text gave 61.2%. ",
  "(12) Standardisation for age moves the segment subsidised by local governments by ", N$std_other_move$text, " patients per 1,000 members, where the text said that only two segments move. ",
  "(13) The recorded primary-care referral peaked at ", N$ref_rate_peak$text, " in 2020 and has stood between ", N$ref_rate_lo$text, " and ", N$ref_rate_hi$text, " since 2021, where the title said that it rose to three fifths and stopped rising. ",
  "(14) Case fatality is stated over inpatient claims, where the text said inpatient episodes. ",
  "(15) The figures taken from the earlier analyses of ear, nose and throat claims and of prostate claims are read from frozen copies of the tables of those analyses (provincial ratios ", N$ent_prov_ratio$text, " and ", N$prostate_prov_ratio$text, "; surgical ratios ", N$ent_surg_ratio$text, " and ", N$prostate_surg_ratio$text, "; the text gave 7.2 and 8.4 for consultation and 36 and 31 for surgery). ",
  "Tables 58 to 60 are reworded for the paper; every other table is unchanged from edition 5. |")

row7 <- "| 7 | 24 November 2026 | Reader language: builder terms and references to builder appendices removed from the reader's text; no number changed. |"

row8 <- "| 8 | 26 November 2026 | English wording revised throughout under the ARC Editorial Standard (substantive prose edit). Numbers, exhibits and pages unchanged. |"