# Chapter 1: Introduction

## Replication materials

Replication code for Chapter 1 of the dissertation. The introduction reports descriptive figures on how much citizens expect MPs to give special attention to women and other social groups, and whether they feel represented by women and men MPs of their preferred party.

The data come from the survey "When and Why Do Citizens Distrust Politicians? The Role of the Representative Function" (Bailer et al., 2025; about 6,000 respondents in the UK, Germany and Switzerland).

## Folder structure

```         
Chapter1_Introduction/
├── Scripts/          R script (described below)
├── Inputs/           survey data (not shared, see "Data")
└── Outputs/
    └── Figures/      hand-made figures (draw.io), not produced by the code
```

## How to run

1.  Set the working directory to the folder `Chapter1_Introduction`: `setwd("path/to/Chapter1_Introduction")`. All paths in the script are relative to this folder.
2.  Install the packages dplyr and tidyr.
3.  Place `S1.csv` in `Inputs` (see "Data") and run `source("Scripts/01_Calculate_Gender_Gap.R")`. The script prints its results in the R console; it writes no files.

## Scripts

**`01_Calculate_Gender_Gap.R`**:

- Cleans the survey data, builds unified gender, country, class and age variables, and computes the figures reported in the introduction: feeling represented by women and men MPs of the preferred party, and the share of respondents who say MPs should give special attention to women, workers, migrants and young people, by respondent gender, country, class and age.

  - Inputs: `Inputs/S1.csv` (not shared)
  - Outputs: console output only

## Tables and figures

| Item | Content | Source |
|------------------------|------------------------|------------------------|
| Table 1.1 | Word: Contributions and research gaps of existing literature | `Outputs/Tables/Table_1.1_Contributions_Gaps.docx` |
| Table 1.2 | Word: Two types of visual appeals | `Outputs/Tables/Table_1.2_Two_Visuals_Appeals.docx` |
| Figure 1.1 | Image: Instagram post by Heidi Reichinnek | Not shared |
| Figure 1.2 | Image: Instagram post by Sibel Arslan | Not shared |
| Figure 1.3 | Image: Instagram post by Patrick Hässig | Not shared |
| Figure 1.4 | Image: Instagram post by Anna Rosenwasser | Not shared |
| Figure 1.5 | Draw.io: Saward's representative claim applied to visual appeals | `Outputs/Figures/Figure_1.5_Saward_Visual_Appeals.drawio` |
| Figure 1.6 | Draw.io: Research design of the dissertation | `Outputs/Figures/Figure_1.6_Research_Design.drawio` |

## Data

| File | Content |
|------------------------------------|------------------------------------|
| `Inputs/S1.csv` (not shared) | Raw Qualtrics export of the survey, one row per respondent, UK, Germany and Switzerland |

The survey is a co-authored dataset and is not included. It will be released on Harvard Dataverse.

## Software

RStudio 2026.11.1+204 "Montauk Daisy" Release (89da039685c00351300e398e01e286111e5b99d3, 2026-11-12) for windows Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) RStudio/2026.11.1+204 Chrome/152.0.7977.169 Electron/44.10.0 Safari/537.36, Quarto 1.10.19
