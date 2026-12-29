# Chapter 4: The Costs of Motherhood

## Replication materials

Replication code for Chapter 4 of the dissertation *Visual Appeals and Their Limits* (Jana Boukemia, University of Basel). The chapter reports two survey experiments: a mirror experiment in Switzerland (Study 1, stimulus politician Sarah Wyss) and a replication in Germany (Study 2, with an SPD and a CDU party label).

Respondents saw a woman politician in a masculine image, a feminine image, a maternal appeal at home or at work, or the maternal appeal at home with a soft or a hard issue message, and rated her warmth, competence and viability.

## Folder structure

```         
Chapter4_Costs_Motherhood/
├── Scripts/          R scripts (described below)
├── Inputs/           pretest data and MP coding (see "Data")
└── Outputs/          created by the scripts
    ├── Data/         analysis files in long format
    ├── Tables/       Word tables
    ├── Plots/        figures (.png)
    ├── Results/      result files (.csv)
    └── Figures/      hand-made design figures (draw.io), not produced by the code
```

## How to run

1.  Set the working directory to the folder `Chapter4_Costs_Motherhood`: `setwd("path/to/Chapter4_Costs_Motherhood")`. All paths in the scripts are relative to this folder.
2.  Install the packages listed in `Scripts/00_Setup.R`. The script stops and names any that are missing.
3.  Run `source("Scripts/00_Run_All.R")`. It runs the scripts in order, each in a fresh R session, and shows their output in the R console. Each script can also be run on its own, as long as the scripts it depends on have run before.

Scripts `01_Prepare_Raw_Data.R`, `02_Clean_CH.R`, and `03_Clean_DE.R` need the survey exports, which are not shared to protect the respondents. `00_Run_All.R` skips them when the files are missing and starts from the analysis files in `Outputs/Data`.

## Scripts

**`00_Setup.R`**: packages, paths, number formats, table layout, cleaning helpers (incl. item recoding) and loading of the analysis data. Sourced by every script. - Inputs: `Scripts/dissertation_style.R`, `Scripts/dissertation_tables.R` - Outputs: creates the `Outputs` folders

**`00_Run_All.R`**: Runs all scripts in order.

**`dissertation_style.R`**: Figure style shared by all chapters.

**`dissertation_tables.R`**: Number formats and Word table layout shared by all chapters.

**`01_Case_Selection_Similarity.R`**:

- Similarity of eight candidate countries to Switzerland (case selection, Appendix C.1).

  - Inputs: indicator values entered in the script (sources in Table C.1)

  - Outputs: `Outputs/Tables/Table_C.1_Case_Selection.docx`, `Outputs/Results/Similarity_to_CH.csv`

**`01_Prepare_Raw_Data.R`**:

- Removes timers and identifying data from the raw exports (not shared).

  - Inputs: `Inputs/Data_Raw.csv`, `Inputs/Pretest_Prolific.csv`

  - Outputs: `Inputs/1_Survey.csv`, `Inputs/1_Pretest.csv`

**`02_Clean_CH.R`**:

- Cleans Study 1 (Switzerland).

  - Inputs: `Inputs/1_Survey.csv`

  - Outputs: `Outputs/Data/CH_long.csv`

**`03_Clean_DE.R`**:

- Cleans Study 2 (Germany).

  - Inputs: `Inputs/1_Survey.csv`

  - Outputs: `Outputs/Data/DE_long.csv`

**`04_Polarity_Checks.R`**:

- Item correlations and reliability by country and device (checks the recoding).

  - Inputs: `Outputs/Data/CH_long.csv`, `Outputs/Data/DE_long.csv`

  - Outputs: `Outputs/Results/Polarity_checks.csv`

**`05_Pretest.R`**:

- Image pretest, mean ratings and paired Cohen's d.

  - Inputs: `Inputs/1_Pretest.csv`

  - Outputs: `Outputs/Tables/Table_C.3_Pretest_Ratings.docx`, `Outputs/Results/Pretest_ratings.csv`, `Outputs/Results/Pretest_cohens_d.csv`

**`06_Instagram_Mothers.R`**:

- Mother MPs who show their children on Instagram.

  - Inputs: `Inputs/Mothers_Instagram/CH_2024.csv`, `Inputs/Mothers_Instagram/DE_2025.csv`

  - Outputs: `Outputs/Tables/Table_4.1_Mothers_Instagram.docx`

**`07_Main_Results.R`**:

- Descriptives, main effects, mediation, home vs. work, issue messages.

  - Inputs: `Outputs/Data/CH_long.csv`, `Outputs/Data/DE_long.csv`

  - Outputs: `Outputs/Tables/Table_4.5_Descriptives.docx`, `Table_4.6_Main_Effects.docx`, `Table_4.7_Mediation.docx`, `Table_4.8_Home_vs_Work.docx`, `Table_4.9_Issue_Messages.docx`; `Outputs/Results/Mediation_main.csv`, `Issue_message_contrasts.csv`

**`08_Figures.R`**:

- Figures of the main results.

  - Inputs: `Outputs/Data/CH_long.csv`, `Outputs/Data/DE_long.csv`, `Outputs/Results/Mediation_main.csv` (from 07)

  - Outputs: `Outputs/Plots/Figure_4.6_Warmth_Competence.png`, `Figure_4.8_Suppression.png`, `Figure_4.9_Viability_Items.png`

**`09_Appendix.R`**:

- Robustness checks and exploratory analyses.

  - Inputs: `Outputs/Data/CH_long.csv`, `Outputs/Data/DE_long.csv`, `Outputs/Results/Mediation_main.csv` (from 07)

  - Outputs: Tables C.4 to C.17 in `Outputs/Tables`

## Tables and figures

| Item | Content | Source |
|------------------------|---------------------------|------------------------|
| Table 4.1 | Word: Maternal self-presentation on Instagram, Swiss and German MPs | `Outputs/Tables/Table_4.1_Mothers_Instagram.docx` |
| Table 4.2 | Word: Percentage of MPs and total population active on Instagram per country | `Outputs/Tables/Table_4.2_MPs_Population_Instagram.docx` |
| Table 4.3 | Draw.io: Experimental conditions, Switzerland | Not shared (photos) |
| Table 4.4 | Draw.io: Experimental conditions, Germany | Not shared (photos) |
| Table 4.5 | Descriptives by condition | `07_Main_Results.R` |
| Table 4.6 | Main effects on warmth and competence | `07_Main_Results.R` |
| Table 4.7 | Mediation | `07_Main_Results.R` |
| Table 4.8 | Home vs. work | `07_Main_Results.R` |
| Table 4.9 | Issue messages | `07_Main_Results.R` |
| Table 4.10 | Word: Summary of hypotheses and results | `Tables/Table_4.10_Results_Summary.docx` |
| Table C.1 | Indicator values, similarity to Switzerland, and Prolific participants | `01_Case_Selection_Similarity.R` |
| Table C.2 | Word: Research summary on stereotypically feminine and masculine visual communication styles | `Outputs/Tables/Table_C.2_Visual_Communication_Styles.docx` |
| Table C.3 | Pretest ratings | `05_Pretest.R` |
| Table C.4 | Party label | `09_Appendix.R` |
| Table C.5 | Single warmth items | `09_Appendix.R` |
| Table C.6 | Country interaction | `09_Appendix.R` |
| Table C.7 | Covariates | `09_Appendix.R` |
| Table C.8 | Mediation with covariates | `09_Appendix.R` |
| Table C.9 | Single viability items | `09_Appendix.R` |
| Table C.10 | Issue-specific competence | `09_Appendix.R` |
| Table C.11 | Respondent gender | `09_Appendix.R` |
| Table C.12 | Familiarity: descriptives | `09_Appendix.R` |
| Table C.13 | Familiarity: subgroups | `09_Appendix.R` |
| Table C.14 | Parental status | `09_Appendix.R` |
| Table C.15 | Ideology | `09_Appendix.R` |
| Table C.16 | Gender attitudes, Switzerland | `09_Appendix.R` |
| Table C.17 | Gender attitudes, Germany | `09_Appendix.R` |
| Figure 4.1 | Image: Sarah Wyss and Hanna Steinmüller in parliament | Not shared |
| Figure 4.2 | Draw.io: Rohrbach’s (2025) three-stage model of trait evaluation | `Outputs/Figures/Figure_4.2_Rohrbach.drawio` |
| Figure 4.3 | Image: Two visual maternal appeals by New Zealand Prime Minister Jacinda Ardern | Not shared |
| Figure 4.4 | Image: Visual maternal appeals at home and at work | Not shared |
| Figure 4.5 | Draw.io: How visual maternal appeals shape warmth, competence and candidate viability | `Outputs/Figures/Figure_4.5_Hypothesis_paths.drawio` |
| Figure 4.6 | Effects on warmth and competence | `08_Figures.R` |
| Figure 4.7 | Draw.io: Structure of the mediation model | `Outputs/Figures/Figure_4.7_Mediation.drawio` |
| Figure 4.8 | Suppression structure of the mediation | `08_Figures.R` |
| Figure 4.9 | Single viability items | `08_Figures.R` |

## Data

| File | Content |
|------------------------------------|------------------------------------|
| `Outputs/Data/CH_long.csv`, `DE_long.csv` | Analysis files of Study 1 and Study 2, one row per respondent. Respondent IDs are replaced by running numbers. |
| `Inputs/1_Survey.csv` | Not included. Survey export of both studies |
| `Inputs/1_Pretest.csv` | Image pretest (Prolific), without identifying fields |
| `Inputs/Mothers_Instagram/CH_2024.csv`, `DE_2025.csv` | Members of parliament with gender, motherhood and whether they show their children on Instagram |

### Coding notes

- Warmth is the mean of three items (cold/warm, likeable, trustworthy). The desktop item "sympathisch:unsympathisch" has the negative pole on the right and is reversed; the mobile sliders are not. `04_Polarity_Checks.R` checks that all item correlations are positive after recoding.
- Competence is a single item; the second pre-registered item was not fielded (Appendix C.7).
- Education is coded as university entrance qualification (Matura, Abitur, Fachhochschulreife) or higher versus lower.
- In Germany, the SPD and CDU versions of each condition are pooled (Appendix C.6).

## Software

RStudio 2026.11.1+204 "Montauk Daisy" Release (89da039685c00351300e398e01e286111e5b99d3, 2026-11-12) for windows Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) RStudio/2026.11.1+204 Chrome/152.0.7977.169 Electron/44.10.0 Safari/537.36, Quarto 1.10.19
