# Accumulated Nurse Experience and Productivity in a Public Digital Clinic

Analysis code for the article:

> Mauno, V., Kivimäki, A., Dahlberg, A., Leskelä, R-L., Mustonen, A., & Kortelainen, M. (2026).
> Accumulated Nurse Experience and Productivity in a Public Digital Clinic. *medRxiv*.

## Overview

The study examines how nurses' accumulated experience in a public digital clinic
(measured as the number of previously handled chats) is associated with productivity,
measured as chat length (minutes) and chats handled per day and hour. Analyses are run
for all chats and separately by symptom/diagnostic group.

Main models:
- OLS (linear, log, quadratic)
- Professional fixed-effects models (linear, log, quadratic) with standard errors
  clustered by professional (`fixest::feols`)
- Model comparison with AIC/BIC and Wald tests

## Scripts

| Script | Content |
|---|---|
| `00_paths_template.R` | Template for local file paths (see *Data*) |
| `01_population_characteristics.R` | Patient characteristics: age, gender, acting on behalf of another person, municipality type (urban / semi-urban / rural) |
| `02_professional_activity_per_day_hour.R` | Chats per professional per working day, working-day length, active chats by hour of day and experience category |
| `03_chat_length_by_experience_dg_group.R` | Descriptive chat length by experience category and diagnostic group (cells with fewer than 3 chats suppressed) |
| `04_experience_chat_length_models.R` | OLS and professional fixed-effects models of chat length on accumulated experience, for all chats and by symptom group; figures, AIC/BIC, singleton counts, Wald tests |
| `05_response_times.R` | Average message response times of patients and nurses by category |

Run the scripts from the repository root.

## Data

The data are pseudonymised register data from a public digital clinic: chat event logs,
professional identifiers, diagnoses and patient characteristics. The data were processed
in a secure analysis environment and **cannot be shared**. No data are included in this
repository.

Analysis used pseudonymised data under the Finnish Act on Secondary Use of Health and Social Data (552/2019), approved by the Päijät-Häme Wellbeing Services County (decision number HA/5021/07.01.04.05/2025). 

Input files and the output folder are defined in `scripts/00_paths.R`, which is not
included in the repository. To run the scripts, copy `scripts/00_paths_template.R`
to `scripts/00_paths.R` and set the paths.

| Variable in `00_paths.R` | Content | Used in |
|---|---|---|
| `f_digivisits_sameday` | Chat events, study population | 02, 03, 04, 05 |
| `f_digipop_sameday` | Patients, study population | 02 |
| `f_digivisits_dgs` | Chats with diagnoses | 01 |
| `f_digivisits_samenext` | Chat events, same and next day | 01 |
| `f_digipop_samenext` | Patients, same and next day | 01 |
| `f_fkayntidigi` | Visit register | 01 |
| `f_kunnat` | Municipality register | 01 |
| `out_dir` | Folder for result tables and figures | all |

Key variables: `KESKUSTELU_TUNNISTE` (chat ID), `KASITTELIJA_TUNNISTE` (professional ID),
`HENKILOTUNNUS_TUNNISTE` (patient ID), `exp` (number of previous chats handled by the
professional), `exp_cat` (experience category), `mins_to_last` (chat length in minutes),
`DG_GROUP` (diagnostic/symptom group), `TYPE` and `DT` (event type and timestamp).

## Software

R. Scripts 03 and 04 source an environment-specific `R:/R/setup_libs.R`,
which is not included.

```r
install.packages(c("data.table","dplyr","tidyr","stringr","lubridate","readr","dbplyr",
                   "purrr","tibble","here","ggplot2","scales","patchwork","visreg",
                   "broom","plm","fixest","knitr","kableExtra"))
```

## Citation

If you use this code, please cite:

> Mauno, V., Kivimäki, A., Dahlberg, A., Leskelä, R-L., Mustonen, A., & Kortelainen, M. (2026).
> Accumulated Nurse Experience and Productivity in a Public Digital Clinic. *medRxiv*.
> https://doi.org/XXX

```bibtex
@article{mauno2026accumulated,
  title   = {Accumulated Nurse Experience and Productivity in a Public Digital Clinic},
  author  = {Mauno, Vivi and Kivimäki, Alex and Dahlberg, Alexandra and Leskelä, Riikka-Leena and Mustonen, Aaro and Kortelainen, Mika},
  year    = {2026},
  journal = {medRxiv},
  doi     = {XXX}
}
```
