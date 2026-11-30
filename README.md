# Maternal Care in Indonesia’s National Health Insurance (JKN), 2015-2024

ARC Working Paper No. 41, version 1 (29 November 2026). ARC Research Center, Maternal Neonatal and Child Health. ARC Working Papers, Volume 1, Issue 3 (Mothers, children and older people).

- Paper page: https://arcinstitute.or.id/working-papers/41/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-041-maternal/releases/tag/v1) (ARC-WP-041-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Say and colleagues attributed 27.1% of maternal deaths worldwide between 2003 and 2009 to haemorrhage, 14.0% to hypertensive disorders and 10.7% to sepsis (Say et al., 2014). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), covers most Indonesian women. Little is known from JKN claims about how many mothers the scheme serves over time, how mothers reach care and give birth, which complications and costs the claims record, or whether care is equal between regions and membership segments. The analysis described maternal care in JKN claims from 2015 to 2024. Eight questions covered the size and trend of the served population, the profile and geography of mothers, the pathway of care, reasons for hospital care, delivery alongside antenatal and postnatal care, complications and deaths, spending and inequality.

<details><summary>Abstract</summary>

Background. Say and colleagues attributed 27.1% of maternal deaths worldwide between 2003 and 2009 to haemorrhage, 14.0% to hypertensive disorders and 10.7% to sepsis (Say et al., 2014). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), covers most Indonesian women. Little is known from JKN claims about how many mothers the scheme serves over time, how mothers reach care and give birth, which complications and costs the claims record, or whether care is equal between regions and membership segments. The analysis described maternal care in JKN claims from 2015 to 2024. Eight questions covered the size and trend of the served population, the profile and geography of mothers, the pathway of care, reasons for hospital care, delivery alongside antenatal and postnatal care, complications and deaths, spending and inequality.

Methods. The analysis used two parts of the BPJS Kesehatan Sample Data. The regular sample, about one per cent of members and weighted to national projections, supported trends and rates per 1,000 women of reproductive age. A maternal cohort of 390,307 mothers with a maternal hospital claim provided cross-sectional detail. A maternal claim carried an ICD-10 code from O00 to O99, a code for the supervision of pregnancy, or a delivery group of the Indonesian case-base groups (INA-CBG). The analysis described mothers served each year, deliveries and mode of delivery, level of care and referral, and antenatal and postnatal contacts. The analysis also described obstetric conditions and deaths recorded in hospital, hospital spending based on the verified amount, and inequality by membership segment, province and island. The descriptive analysis examines the exhibits against eight hypotheses.

Findings. The weighted number of mothers served rose from 2,649,915 in 2015 to 4,856,591 in 2024 after a fall of 6.5% from 2019 to 2021. JKN paid for 1,816,437 hospital deliveries in 2024. The caesarean ratio among deliveries paid in hospital rose from 59.9% in 2017 to 67.0% in 2024. Caesarean delivery accounted for 82.2% of spending on the cohort’s delivery claims. Mothers aged 25 to 34 years made up 55.5% of the cohort, compared with 29.2% of women of reproductive age. Claims recorded four or more antenatal contacts for 7.1% of the delivery episodes and a postnatal contact for 15.1%. Claims recorded obstructed labour for 23.6% of the mothers and severe pre-eclampsia or eclampsia for 9.2%. A non-obstetric condition was recorded for 12.5% of the mothers. Claims recorded 287 deaths in hospital, a proxy of 67 per 100,000 JKN deliveries. Maternal hospital spending rose from IDR 5,476 billion in 2015 to IDR 12,840 billion in 2024. The served rate for the self-paying segment was 2.7 times the rate for the regionally subsidised segment. For mothers in Maluku and Papua, 22.7% of hospital episodes took place in another province.

Interpretation. JKN pays for a large and growing volume of hospital care around childbirth, and two in three deliveries paid by the scheme are caesarean. Mothers in the east and in the subsidised segments are reached least. The number served is a lower bound on need because mothers who do not reach a claiming facility are absent. Claims capture only part of antenatal and postnatal care outside hospital and record neither clinical indications for caesarean delivery nor deaths outside hospital. The delivery series start in 2017. Five tables retain values from an earlier calculation of the same data, without recomputation for the report. Four indicators would show whether maternal care improves. The indicators are the share of delivery episodes with four or more antenatal contacts, the caesarean ratio by Robson group and province, the share of hospital episodes served in another province, and the served rate per 1,000 women of reproductive age by province and segment.

Keywords: maternal health; national health insurance; claims data; caesarean section; antenatal care; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_maternal_jkn_EN.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (18 scripts in R, with the style files of the render; 23 files in all). |
| `outputs/` | 5 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 54 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `bit64`, `dplyr`, `ggplot2`, `gt`, `htmltools`, `jsonlite`, `knitr`, `lubridate`, `patchwork`, `scales`, `tibble`, `tidyr`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`, `code/R/sql_engine/engine_maternal_jkn.R`.
5. The render reads intermediate files written by the analysis steps (`maternal_jkn_aggregates.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render report_maternal_jkn_EN.qmd`. The header comment of `report_maternal_jkn_EN.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/41/ and update the suppression first.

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

<details><summary>Tables in outputs/ (5)</summary>

- `outputs/tables/A_served_year_reguler.csv`
- `outputs/tables/F_anc_distribution.csv`
- `outputs/tables/I_equity_segment.csv`
- `outputs/tables/L0_cohort_flow.csv`
- `outputs/tables/framework_fig1.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (54)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/A_age_distribution.csv`
- `tables/A_delivery_cs_year_reguler.csv`
- `tables/A_geo_provinsi.csv`
- `tables/A_kabupaten_top20.csv`
- `tables/B_coverage_levels.csv`
- `tables/B_fktp_year_reguler.csv`
- `tables/C_care_setting.csv`
- `tables/C_cs_by_class.csv`
- `tables/C_los_by_group.csv`
- `tables/C_ownership.csv`
- `tables/C_util_year_reguler.csv`
- `tables/D_referral_geo.csv`
- `tables/D_referral_rate_year.csv`
- `tables/D_referrer_type.csv`
- `tables/E_geo_resfac_out_of_district.csv`
- `tables/E_member_faskes_overall.csv`
- `tables/E_member_faskes_prov.csv`
- `tables/E_out_of_district_by_island.csv`
- `tables/E_service_deserts.csv`
- `tables/F_anc_by_segment.csv`
- `tables/F_anc_trimester.csv`
- `tables/F_cs_by_kelas.csv`
- `tables/F_cs_by_provinsi.csv`
- `tables/F_cs_by_segment.csv`
- `tables/F_delivery_mode.csv`
- `tables/F_morbidity.csv`
- `tables/F_mortality_proxy.csv`
- `tables/F_mortality_year.csv`
- `tables/F_pnc.csv`
- `tables/F_riskesdas_triangulation.csv`
- `tables/F_robson.csv`
- `tables/F_visit_typology.csv`
- `tables/G_comorbidity.csv`
- `tables/G_cooccurrence_matrix.csv`
- `tables/G_multimorbidity.csv`
- `tables/H_cost_delivery.csv`
- `tables/H_cost_group.csv`
- `tables/H_cost_year_reguler.csv`
- `tables/H_inacbg_top.csv`
- `tables/H_pareto.csv`
- `tables/I_age_std_segment.csv`
- `tables/I_concentration_index.csv`
- `tables/I_equity_island.csv`
- `tables/I_repr_index.csv`
- `tables/I_served_rate_prov.csv`
- `tables/I_served_rate_segment.csv`
- `tables/I_ses_gradient_inp.csv`
- `tables/I_table1.csv`
- `tables/L0_design_validation.csv`
- `tables/L0_seed_distribution.csv`
- `tables/L0_strata_patient.csv`
- `tables/T00_headline.csv`
- `tables/T01_changed_values.csv`

</details>

## How to cite

ARC Research Center, Maternal Neonatal and Child Health (2026). *Maternal Care in Indonesia’s National Health Insurance (JKN), 2015-2024* (ARC Working Paper No. 41, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/41/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
