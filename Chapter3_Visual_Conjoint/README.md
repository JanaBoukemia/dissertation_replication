# Chapter 3: Accepting Visual Appeals

## Replication materials

Replication code for Chapter 3 of the dissertation *Visual Appeals and Their Limits*. The chapter reports a visual conjoint experiment with women respondents in Switzerland, Germany and the United Kingdom.

Respondents saw pairs of AI-generated Instagram profiles of politicians and chose which profile made them feel more represented and which they found more trustworthy. The profiles varied the politician's gender, an issue-based appeal (a speech on affordable housing or equal pay) and an identity-based appeal (an image with men or with women voters).

## Folder structure

```         
Chapter3_Visual_Conjoint/
├── Scripts/          R scripts (described below)
├── Inputs/           MP data; the survey data are not included (see "Data")
└── Outputs/          created by the scripts
    ├── Data/         cleaned data and the long-format analysis file (not included)
    ├── Tables/       Word tables
    ├── Plots/        figures (.png and .svg)
    ├── Results/      result files (.csv)
    └── Figures/      stimuli and design figures, not produced by the code
```

## How to run

1.  Set the working directory to the folder `Chapter3_Visual_Conjoint`: `setwd("path/to/Chapter3_Visual_Conjoint")`. All paths in the scripts are relative to this folder.
2.  Install the packages listed in `Scripts/00_Setup.R`. The script stops and names any that are missing.
3.  Run `source("Scripts/00_Run_All.R")`. It runs the scripts in order, each in a fresh R session, and shows their output in the R console. Each script can also be run on its own, as long as the scripts it depends on have run before.

`01_Prepare_Raw_Data.R` needs the raw Qualtrics exports, which are not shared.

The survey files in `Inputs` are not included either; they will be released on Harvard Dataverse. Place them in `Inputs` before running the scripts. `00_Run_All.R` skips `01_Prepare_Raw_Data.R` when the raw exports are missing and starts from these files. It also skips `14_Instagram_Use_by_Country.R` when its input files are missing.

## Scripts

**`00_Setup.R`**: packages, paths, number formats, table layout, cleaning helpers and loading of the analysis data. Sourced by every script.

- Inputs: `Scripts/dissertation_style.R`, `Scripts/dissertation_tables.R`
- Outputs: creates the `Outputs` folders

**`00_Run_All.R`**: runs all scripts in order.

**`dissertation_style.R`**: figure style shared by all chapters.

**`dissertation_tables.R`**: number formats and Word table layout shared by all chapters.

**`01_Prepare_Raw_Data.R`**:

- Removes timers and identifying data from the raw exports (not shared) and saves the time spent on the two task pages.

  - Inputs: `Inputs/0_Survey1_raw.csv`, `Inputs/0_Survey2_CH_raw.csv`, `Inputs/0_Survey2_DE_raw.csv`, `Inputs/0_Survey2_UK_raw.csv`
  - Outputs: `Inputs/1_Survey1.csv`, `Inputs/1_Survey2_CH.csv`, `Inputs/1_Survey2_DE.csv`, `Inputs/1_Survey2_UK.csv`, `Inputs/1_Task_timers.csv`

**`02_Fieldwork_Dates.R`**:

- First and last response of each survey.

  - Inputs: `Inputs/1_Survey1.csv`, `Inputs/1_Survey2_CH.csv`, `Inputs/1_Survey2_DE.csv`, `Inputs/1_Survey2_UK.csv`

  - Outputs: `Outputs/Results/Fieldwork_dates.csv`

**`03_Clean_Survey1.R`**:

- Cleans survey 1 (all three countries in one file).

  - Inputs: `Inputs/1_Survey1.csv`
  - Outputs: `Outputs/Data/2_Survey1_clean.csv`

**`04_Clean_Survey2.R`**:

- Cleans survey 2 (one file per country).

  - Inputs: `Inputs/1_Survey2_CH.csv`, `Inputs/1_Survey2_DE.csv`, `Inputs/1_Survey2_UK.csv`
  - Outputs: `Outputs/Data/2_Survey2_clean.csv`

**`05_Attention_Checks_Long_Format.R`**:

- Excludes respondents who never clicked the button to see both profiles, scores the attention checks and reshapes the data to one row per profile.

  - Inputs: `Outputs/Data/2_Survey1_clean.csv`, `Outputs/Data/2_Survey2_clean.csv`
  - Outputs: `Outputs/Data/Fullsample_long.csv`, `Outputs/Tables/Table_B.1_Women_per_Survey_Country.docx`, `Outputs/Results/Table_B.1_Women_per_survey_country.csv`, `Attention_check_accuracy.csv`, `Attention_check_pass_rates.csv`, `Attention_check_wrong_answers.csv`

**`06_AMCE_Main.R`**:

- AMCEs of MP gender and the appeals, differences between women and men MPs, test of H1 and H2.

  - Inputs: `Outputs/Data/Fullsample_long.csv`
  - Outputs: `Outputs/Plots/Figure_3.5_AMCE_Gender.png` to `Figure_3.9_AMCE_Identity_Men_MPs.png`; `Outputs/Tables/Table_B.5_Interaction_Gender_Appeal.docx`, `Table_B.6_H1_H2_Test.docx`; `Outputs/Results/AMCE_main.csv`, `AMCE_women_profiles.csv`, `H1_H2_test.csv`, `Contrasts_within_gender.csv`, `Interaction_gender_appeal.csv`

**`07_Marginal_Means.R`**:

- Marginal means.

  - Inputs: `Outputs/Data/Fullsample_long.csv`
  - Outputs: `Outputs/Tables/Table_3.3_MM_Gender_Appeal.docx`; `Outputs/Plots/Figure_B.5_MM_Gender.png`, `Figure_B.6_MM_Issue_Men_MPs.png`, `Figure_B.7_MM_Identity_Men_MPs.png`; `Outputs/Results/MM_main.csv`, `Table_3.3_MM_gender_appeal.csv`

**`08_Robustness_Samples.R`**:

- AMCEs in samples filtered by the attention checks.

  - Inputs: `Outputs/Data/Fullsample_long.csv`
  - Outputs: `Outputs/Plots/Figure_B.2_AMCE_Gender_Samples.png`, `Figure_B.3_AMCE_Issue_Men_MPs_Samples.png`, `Figure_B.4_AMCE_Identity_Men_MPs_Samples.png`; `Outputs/Results/AMCE_samples.csv`, `Sample_sizes_filtered.csv`

**`09_Robustness_Estimators.R`**:

- The main AMCEs with three estimators (cregg, cjoint, OLS with clustered standard errors).

  - Inputs: `Outputs/Data/Fullsample_long.csv`
  - Outputs: `Outputs/Results/AMCE_methods.csv`

**`10_Subgroups_Country.R`**:

- AMCEs and differences in marginal means by country.

  - Inputs: `Outputs/Data/Fullsample_long.csv`
  - Outputs: `Outputs/Plots/Figure_B.8_AMCE_Gender_Country.png` to `Figure_B.12_AMCE_Identity_Men_MPs_Country.png`; `Outputs/Results/AMCE_country.csv`, `MM_diff_country.csv`

**`11_Subgroups_Ideology.R`**:

- AMCEs and differences in marginal means by respondent ideology.

  - Inputs: `Outputs/Data/Fullsample_long.csv`
  - Outputs: `Outputs/Plots/Figure_B.13_AMCE_Gender_Ideology.png` to `Figure_B.17_AMCE_Identity_Men_MPs_Ideology.png`; `Outputs/Results/AMCE_ideology.csv`, `MM_diff_ideology.csv`

**`12_Subgroups_Device.R`**:

- AMCEs and differences in marginal means by device.

  - Inputs: `Outputs/Data/Fullsample_long.csv`
  - Outputs: `Outputs/Plots/Figure_B.18_AMCE_Gender_Device.png`, `Figure_B.19_AMCE_Issue_Men_MPs_Device.png`, `Figure_B.20_AMCE_Identity_Men_MPs_Device.png`; `Outputs/Results/AMCE_device.csv`, `MM_diff_device.csv`

**`13_Task_Durations.R`**:

- Time spent on the two task pages.

  - Inputs: `Inputs/1_Task_timers.csv`, `Outputs/Data/Fullsample_long.csv`
  - Outputs: `Outputs/Results/Task_durations.csv`

**`14_Instagram_Use_by_Country.R`**:

- Share of MPs with an Instagram account, by country and gender.

  - Inputs: `Inputs/CH_Instagram.csv`, `Inputs/DE_Instagram.csv`, `Inputs/UK_Instagram.csv`
  - Outputs: `Outputs/Results/Table_3.1_Instagram_use_MPs.csv`

## Tables and figures

| Item | Content | Source |
|----|----|----|
| Table 3.1 | Word: Instagram use of MPs and population by country | `Tables/Table_3.1_Instagram_Use.docx` |
| Table 3.2 | Image: Faces used in experiment | `Tables/Table_3.2_Faces_Experiment.png` |
| Table 3.3 | Marginal means by MP gender and visual appeal | `07_Marginal_Means.R` |
| Table B.1 | Number of women respondents per survey and country | `05_Attention_Checks_Long_Format.R` |
| Table B.2 | Word: Power analysis for detecting AMCEs by effect size | Not included |
| Table B.3 | Word: Pretest results for generated politicians' faces | Not included |
| Table B.4 | Word: Full vignette universe | Not included |
| Table B.5 | Differences in appeal effects between women and men MPs | `06_AMCE_Main.R` |
| Table B.6 | Test of H1 and H2: equal pay versus depicting women for men MPs | `06_AMCE_Main.R` |
| Figure 3.1 | Image: Example of the first conjoint task | `Outputs/Figures/Figure_3.1_Example_First_Task.png` |
| Figure 3.2 | Image: Issue-based appeal | `Outputs/Figures/Figure_3.2_Issue-based_Appeal.png` |
| Figure 3.3 | Image: Identity-based appeal | `Outputs/Figures/Figure_3.3_Identity-based_Appeal.png` |
| Figure 3.4 | Image: Explanation of the conjoint vignette | `Outputs/Figures/Figure_3.4_Conjoint_Vignette_Explanation.png` |
| Figure 3.5 | AMCE of MP gender | `06_AMCE_Main.R` |
| Figure 3.6 | AMCEs of issue-based appeals, women MPs | `06_AMCE_Main.R` |
| Figure 3.7 | AMCEs of issue-based appeals, men MPs | `06_AMCE_Main.R` |
| Figure 3.8 | AMCEs of identity-based appeals, women MPs | `06_AMCE_Main.R` |
| Figure 3.9 | AMCEs of identity-based appeals, men MPs | `06_AMCE_Main.R` |
| Figure B.1 | Image: Placebo vignettes for UK respondents | Not included |
| Figures B.2–B.4 | AMCEs in samples filtered by the attention checks | `08_Robustness_Samples.R` |
| Figures B.5–B.7 | Marginal means | `07_Marginal_Means.R` |
| Figures B.8–B.12 | AMCEs by country | `10_Subgroups_Country.R` |
| Figures B.13–B.17 | AMCEs by respondent ideology | `11_Subgroups_Ideology.R` |
| Figures B.18–B.20 | AMCEs by device | `12_Subgroups_Device.R` |

## Data

| File | Content |
|----|----|
| `Inputs/1_Survey1.csv` | Not included. Survey 1 (all three countries), without timers and identifying fields |
| `Inputs/1_Survey2_CH.csv`, `1_Survey2_DE.csv`, `1_Survey2_UK.csv` | Not included. Survey 2, one file per country, without timers and identifying fields |
| `Inputs/1_Task_timers.csv` | Not included. Seconds spent on each of the two task pages, per respondent |
| `Inputs/CH_Instagram.csv`, `DE_Instagram.csv`, `UK_Instagram.csv` | Members of parliament with gender and Instagram handle |

The survey data will be released on Harvard Dataverse.

### Coding notes

- Analysis sample: women respondents who clicked the button to see both profiles and made both choices (N = 5,465). The exclusion of respondents who never clicked the button was not pre-registered (Appendix B.7).
- Outcomes: choosing the profile that makes the respondent feel more represented (primary outcome) and the profile she finds more trustworthy.
- AMCEs and marginal means are estimated with cregg, with standard errors clustered by respondent. Marginal means are tested against .5; subgroup differences are tested as differences in marginal means (Leeper et al., 2020).
- Ideology: left (1–5) versus right (7–11) on the 1–11 scale; the centre (6) is excluded.
- The profiles show AI-generated politicians.

## Software

RStudio 2026.11.1+204 "Montauk Daisy" Release (89da039685c00351300e398e01e286111e5b99d3, 2026-11-12) for windows Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) RStudio/2026.11.1+204 Chrome/152.0.7977.169 Electron/44.10.0 Safari/537.36, Quarto 1.10.19
