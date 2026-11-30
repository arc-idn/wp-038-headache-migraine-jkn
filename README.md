# Headache and Migraine in JKN, 2015-2024

ARC Working Paper No. 38, version 1 (29 November 2026). ARC Research Center, Non-Communicable Diseases. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/38/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-038-headache-migraine-jkn/releases/tag/v1) (ARC-WP-038-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Headache disorders are among the most common and most disabling conditions worldwide, and migraine ranks second among all diseases as a cause of disability and first among young women (GBD 2016 Headache Collaborators, 2018; Steiner et al., 2020; Stovner et al., 2022). Indonesia’s national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for primary care and hospital services (Agustina et al., 2019). Little is known from JKN claims about how many patients with headache or migraine the scheme serves, who the patients are, how the headache is coded, where and how often the patients receive care, what the care costs and whether access is equal. The analysis described patients with headache served by JKN from 2015 to 2024 and addressed eight questions on patient numbers and characteristics, diagnostic coding, care, referral, imaging and outcomes, cost and equity.

<details><summary>Abstract</summary>

Background. Headache disorders are among the most common and most disabling conditions worldwide, and migraine ranks second among all diseases as a cause of disability and first among young women (GBD 2016 Headache Collaborators, 2018; Steiner et al., 2020; Stovner et al., 2022). Indonesia’s national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for primary care and hospital services (Agustina et al., 2019). Little is known from JKN claims about how many patients with headache or migraine the scheme serves, who the patients are, how the headache is coded, where and how often the patients receive care, what the care costs and whether access is equal. The analysis described patients with headache served by JKN from 2015 to 2024 and addressed eight questions on patient numbers and characteristics, diagnostic coding, care, referral, imaging and outcomes, cost and equity.

Methods. The analysis used the regular sample of the BPJS Kesehatan Sample Data, weighted to national projections. The sample included 286,742 patients with a claim coded G43 (migraine), G44 (other headache syndromes, mainly tension-type headache) or R51 (headache recorded as a symptom). Of the patients, 46,143 had a hospital claim, 259,045 had a primary-care claim and 18,446 had both. The analysis described patients served per 100,000 members and compared patients with all members by sex, age, membership segment and island. The analysis also described diagnostic codes, levels of care, referral, CT scans and magnetic resonance imaging (MRI) named in the package text of hospital claims, admissions, other diseases recorded, the amount verified by BPJS Kesehatan and the concentration of spending. Equity across membership segments was assessed using representation indices, inverse care law ratios and a concentration index. The descriptive analysis compares the exhibits with seven hypotheses stated in the framework.

Findings. JKN served 5,485,549 weighted patients in 2024, or 1,974 per 100,000 members, compared with 1,543,726 patients and 985 per 100,000 members in 2015. The rate fell in 2020 and 2021. By diagnostic group, 64.9% of patients were classified under the symptom code R51, 25.2% under other headache syndromes (G44) and 10.0% under migraine (G43). Women accounted for 59.3% of patients with a known sex, and 84.8% of weighted patients were seen only in primary care. A CT scan or MRI was named for 5.5% of patients with a hospital claim from 2017 onward, and every claim naming imaging was an outpatient claim. Of hospital admissions with a headache code, 1.03% ended in death in hospital. About seven in ten weighted patients (71.1%) appeared in only one calendar year. The verified amount of hospital claims was IDR 1,089.1 billion in 2024 and IDR 5,374 billion over the ten years, an upper bound. The costliest 10% of patients carried 47.7% of the amount. The cumulative served rate in non-subsidised segments was 1.79 times the rate in subsidised segments.

Interpretation. JKN claims record headache mostly as a symptom, in primary care and among working-age women. The rate of patients served is about one fifth of the benchmark prevalence of migraine alone, so the claims describe care recorded in the scheme and not the burden of headache in the community. The number of patients is a lower bound because people who treat headache at home or are not enrolled do not appear. The claims record neither the type, the frequency nor the medicines of the headache. Recording diagnoses beyond the symptom code and monitoring the served rate by membership segment and province would enable tracking of headache care.

Keywords: headache; migraine; tension-type headache; national health insurance; claims data; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_headache_migraine.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (19 scripts in R, with the style files of the render; 23 files in all). |
| `outputs/` | 2 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 49 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `dplyr`, `ggplot2`, `gt`, `jsonlite`, `knitr`, `lubridate`, `ragg`, `readxl`, `rmapshaper`, `sf`, `stringr`, `svglite`, `tibble`, `tidyr`, `tidyselect`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`.
5. The render reads intermediate files written by the analysis steps (`fkrtl_hm_claims.rds`, `fktp_hm_claims.rds`, `member_hm.rds`, `member_latest.rds`, `ref_counts.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render report_headache_migraine.qmd`. The header comment of `report_headache_migraine.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/38/ and update the suppression first.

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

<details><summary>Tables in outputs/ (2)</summary>

- `outputs/tables/A5_geo_island.csv`
- `outputs/tables/A8_mgmt_intensity.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (49)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/A1_served_prev_per100k.csv`
- `tables/A2_stable_cohort.csv`
- `tables/A3_diagnostic_subgroups.csv`
- `tables/A3_subtype_year.csv`
- `tables/A4_age_sex.csv`
- `tables/A5_geo_prov.csv`
- `tables/A6_neuroimaging_cost.csv`
- `tables/A6_neuroimaging_overall.csv`
- `tables/A6_neuroimaging_year.csv`
- `tables/A7_chronic_episodic.csv`
- `tables/A7_chronic_year.csv`
- `tables/A9_demographics.csv`
- `tables/B1_fktp_dx.csv`
- `tables/B2_coverage.csv`
- `tables/B_contacts_level_year.csv`
- `tables/C1_setting.csv`
- `tables/C2_los_class.csv`
- `tables/C2_los_subtype.csv`
- `tables/C3_severity.csv`
- `tables/C3_severity_tab.csv`
- `tables/C4_emergency.csv`
- `tables/C4_ownership.csv`
- `tables/D1_referral_rate.csv`
- `tables/D2_referrer.csv`
- `tables/D3_referral_geo.csv`
- `tables/E1_member_facility.csv`
- `tables/E2_out_of_district.csv`
- `tables/F1_cfr_mortality.csv`
- `tables/F1_cohort_flow.csv`
- `tables/F1_deaths_inhospital_year.csv`
- `tables/F2_iceberg_served_vs_need.csv`
- `tables/F3_continuity.csv`
- `tables/G1_comorbidity.csv`
- `tables/G2_comorbid_count.csv`
- `tables/H1_cost_year.csv`
- `tables/H2_cost_setting.csv`
- `tables/H3_pareto.csv`
- `tables/H4_cbg_top.csv`
- `tables/I1_representation_index.csv`
- `tables/I2_served_rate_prov.csv`
- `tables/I3_ses_gradient.csv`
- `tables/I3_ses_gradient_specialist.csv`
- `tables/I4_specialist_deserts.csv`
- `tables/I5_formal_equity.csv`
- `tables/I7_age_standardised.csv`
- `tables/I7_age_standardised_tab.csv`
- `tables/L0_first_contact_year.csv`
- `tables/Table1_characteristics.csv`

</details>

## How to cite

ARC Research Center, Non-Communicable Diseases (2026). *Headache and Migraine in JKN, 2015-2024* (ARC Working Paper No. 38, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/38/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
