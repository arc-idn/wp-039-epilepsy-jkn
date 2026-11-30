# Epilepsy in Indonesia’s National Health Insurance, 2015-2024

ARC Working Paper No. 39, version 1 (29 November 2026). ARC Research Center, Non-Communicable Diseases. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/39/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-039-epilepsy-jkn/releases/tag/v1) (ARC-WP-039-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Epilepsy is a common brain disease, and control depends on diagnosis, review and an unbroken supply of an antiseizure medicine for years (Fiest et al., 2017; Kwan & Brodie, 2000). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), covers most of the Indonesian population. Little is known from JKN claims about the number of people served for epilepsy, how long patients stay in the claims, how the diagnosis and the emergency form of the disease are recorded, what care costs or whether access is equal between members. The analysis described epilepsy in JKN claims from 2015 to 2024. Eight questions covered the size and trend of the served population, patient profile and geography, the pathway into care, continuity, status epilepticus, hospital stay and comorbidity, cost and inequality.

<details><summary>Abstract</summary>

Background. Epilepsy is a common brain disease, and control depends on diagnosis, review and an unbroken supply of an antiseizure medicine for years (Fiest et al., 2017; Kwan & Brodie, 2000). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), covers most of the Indonesian population. Little is known from JKN claims about the number of people served for epilepsy, how long patients stay in the claims, how the diagnosis and the emergency form of the disease are recorded, what care costs or whether access is equal between members. The analysis described epilepsy in JKN claims from 2015 to 2024. Eight questions covered the size and trend of the served population, patient profile and geography, the pathway into care, continuity, status epilepticus, hospital stay and comorbidity, cost and inequality.

Methods. The analysis used the regular sample of the BPJS Kesehatan Sample Data, about one per cent of members, weighted to national projections. A patient was a member with at least one claim coded ICD-10 G40 or G41. The cohort included 10,360 patients among 2,590,751 members. The analysis described served patients per 100,000 members, years with a claim per patient, the diagnostic group, status epilepticus episodes, case fatality and thirty-day readmission. The analysis also covered comorbidity among 9,467 patients with a hospital claim, hospital spending based on the verified amount and inequality by membership segment, crude and standardised for age. An anchor gate compared the sample with 89 published national values. The descriptive analysis read the exhibits against seven hypotheses in the framework.

Findings. The weighted number of patients served rose from 82,193 in 2015 to 254,902 in 2024, while the served rate rose from 52 to 92 per 100,000 members. Of the patients, 63.2% had an epilepsy claim in one year only and 21.8% in three years or more. Claims recorded a code for other or unspecified epilepsy for 75.0% of patients. Case fatality among inpatient status epilepticus claims was 11.84%. The emergency flag was set on 2.2% of status epilepticus episodes. Of the index admissions, 23.1% were followed by another admission within thirty days. Based on the verified amount, hospital spending reached IDR 847 billion in 2024. Inpatient care was 59.7% of the spending on 5.1% of the claims, and the top 10% of patients carried 52.8% of the spending. The ratio between the highest and the lowest membership segment was 3.7 before and 3.6 after standardising for age. The served rate was 8.7 times higher in Bali than in Papua. The weighted membership roster of the sample exceeded published membership by 8.2% to 22.6%. The weighted levels are therefore orders of magnitude.

Interpretation. JKN claims show a rapidly growing number of people served for epilepsy, and most patients are seen in one year only and then leave the records. The served rate is a floor under the disease, because people who do not seek care or whose diagnosis is not coded are absent. The code for unspecified epilepsy, the emergency flag and the cost of a status epilepticus episode point to a status epilepticus series that follows coding practice as much as disease. Standardising for age barely changes the gradient between membership segments, and the provincial gap is wide. Claims do not record antiseizure medicines, so the paper cannot say whether patients who leave the records receive treatment elsewhere. The sample does not reproduce the published national scale. Linking claims to dispensing records of antiseizure medicines and tracking the share of patients with a claim in the year after the first contact, the share of claims with a recorded seizure type and the served rate by province would allow monitoring of continuity, coding and access.

Keywords: epilepsy; status epilepticus; continuity of care; national health insurance; claims data; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_epilepsy_EN.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (16 scripts in R, with the style files of the render; 20 files in all). |
| `outputs/` | 1 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 92 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

**JKN membership and use statistics (public).** National totals of members and services come from the public statistics of the National Social Security Council (DJSN).

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `bit64`, `dplyr`, `ggplot2`, `gt`, `jsonlite`, `knitr`, `lubridate`, `scales`, `tibble`, `tidyr`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`, `code/R/sql_engine/01_engine_epilepsy.R`, `code/R/sql_engine/02_anchor_gate.R`.
5. The render reads intermediate files written by the analysis steps (`epilepsy_jkn_aggregates.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render report_epilepsy_EN.qmd`. The header comment of `report_epilepsy_EN.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/39/ and update the suppression first.

## Disclosure control in the code

No count of people, claims, episodes or deaths under 10 may reach the paper, and the code enforces the rule each time
the paper is rendered, not only in this version:

- `code/R/sdc.R` is sourced by the number register: a registered count of 1 to 9 prints as "fewer than 10" in the text
  (numbers that are not counts of people, such as medians of days or numbers of checks, are listed in `SDC_KEEP`), and
  `sdc_fold()` folds the categories of a bar chart that hold fewer than 10 into a larger category;
- `paper/disclosure/gate.py` runs after every render (post-render step in `paper/_quarto.yml`). In every table it
  writes a count under 10 as `<10`, a value computed from it as `n<10`, and a further cell as `withheld` where a total
  or another printed number would reveal the hidden count by subtraction; it then stops the render with an error when a
  count under 10 is still written in the text or in a figure label. The phrases it accepts (proportions, category labels,
  definitions) are listed in `paper/disclosure/allow.json`;
- `.github/workflows/disclosure.yml` runs the same gate on every push and pull request (`gate.py --tree .`).

The gate needs Python 3 with `beautifulsoup4` (`pip install -r paper/disclosure/requirements.txt`).

## Disclosure check of the tables

Every table of the analysis was checked before it entered `outputs/`, and anything the check could not verify was left out. A table is kept only when it holds aggregates, with no row-level or person-level column; when every row that carries a number also carries the raw number of people it describes and that number is 10 or more; when every count cell is 10 or more; when no share implies a group of fewer than 10 people; and when no cell can be recovered by subtracting it from a total or from another published number of the paper or of another table.

<details><summary>Tables in outputs/ (1)</summary>

- `outputs/tables/framework_fig1.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (92)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/T03_membership_level.csv`
- `tables/T04_province_share.csv`
- `tables/T05_papua_adjudication.csv`
- `tables/T06_ward_class_share.csv`
- `tables/T07_utilisation_level.csv`
- `tables/T08_utilisation_rate.csv`
- `tables/T09_cohort_flow.csv`
- `tables/T10_excluded_codes.csv`
- `tables/T11_diagnostic_mix.csv`
- `tables/T12_subtype_year.csv`
- `tables/T13_care_route.csv`
- `tables/T14_retention.csv`
- `tables/T15_contact_intensity.csv`
- `tables/T16_status_year.csv`
- `tables/T17_status_cfr.csv`
- `tables/T18_readmission.csv`
- `tables/T19_status_emergency.csv`
- `tables/T20_served_prevalence.csv`
- `tables/T21_incidence.csv`
- `tables/T22_age_structure.csv`
- `tables/T23_paediatric_year.csv`
- `tables/T24_table1.csv`
- `tables/T25_table1_denominators.csv`
- `tables/T26_representation.csv`
- `tables/T27_island_rate.csv`
- `tables/T28_province_rate.csv`
- `tables/T29_specialist_province.csv`
- `tables/T30_district_distribution.csv`
- `tables/T31_member_facility.csv`
- `tables/T32_referral_geography.csv`
- `tables/T33_primary_care_year.csv`
- `tables/T34_primary_care_diagnosis.csv`
- `tables/T35_setting_split.csv`
- `tables/T36_utilisation_by_level.csv`
- `tables/T37_referral_rate.csv`
- `tables/T38_referrer_type.csv`
- `tables/T39_emergency.csv`
- `tables/T40_los_group.csv`
- `tables/T41_los_class.csv`
- `tables/T42_mortality.csv`
- `tables/T43_inhospital_deaths.csv`
- `tables/T44_comorbidity.csv`
- `tables/T45_comorbidity_count.csv`
- `tables/T46_cost_year.csv`
- `tables/T46a_claimed_verified.csv`
- `tables/T47_cost_setting.csv`
- `tables/T48_pareto.csv`
- `tables/T49_status_cost_year.csv`
- `tables/T50_status_cost_per_episode.csv`
- `tables/T51_case_mix_groups.csv`
- `tables/T52_ownership.csv`
- `tables/T53_visit_gap.csv`
- `tables/T54_stable_cohort.csv`
- `tables/T55_equity_crude.csv`
- `tables/T56_equity_age_standardised.csv`
- `tables/T57_equity_specialist.csv`
- `tables/T58_reading_rules.csv`
- `tables/T59_named_gaps.csv`
- `tables/T60_reproducibility.csv`
- `tables/T61_engine_metadata.csv`
- `tables/aed_fig1.csv`
- `tables/agestd_fig1.csv`
- `tables/agestruct_fig1.csv`
- `tables/cbg_fig1.csv`
- `tables/cohort_fig1.csv`
- `tables/comorbid_fig1.csv`
- `tables/cost-setting_fig1.csv`
- `tables/cost-year_fig1.csv`
- `tables/coverage_fig1.csv`
- `tables/district_fig1.csv`
- `tables/emergency_fig1.csv`
- `tables/excluded_fig1.csv`
- `tables/incidence_fig1.csv`
- `tables/island-rate_fig1.csv`
- `tables/los_fig1.csv`
- `tables/pareto_fig1.csv`
- `tables/peds_fig1.csv`
- `tables/prev-year_fig1.csv`
- `tables/prov-rate_fig1.csv`
- `tables/referral_fig1.csv`
- `tables/repr_fig1.csv`
- `tables/retention_fig1.csv`
- `tables/ses-spec_fig1.csv`
- `tables/spec-prov_fig1.csv`
- `tables/status-cost_fig1.csv`
- `tables/status-share_fig1.csv`
- `tables/status_fig1.csv`
- `tables/strata_fig1.csv`
- `tables/subtype_fig1.csv`
- `tables/util_fig1.csv`
- `tables/variants_fig1.csv`

</details>

## How to cite

ARC Research Center, Non-Communicable Diseases (2026). *Epilepsy in Indonesia’s National Health Insurance, 2015-2024* (ARC Working Paper No. 39, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/39/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
