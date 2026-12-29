# Chapter 2: From Pixels to Parliament

## Replication materials

Replication code for Chapter 2 of the dissertation *Visual Appeals and Their Limits*. The chapter compares the share of women among the people UK MPs show in their Instagram images with the share of women-specific written parliamentary questions (PQs) they submitted between 10 May 2022 and 30 May 2024.

Face verification identifies the images in which the MP appears, and FairFace classifies the gender of all other people in these images. A seeded dictionary classifies each written PQ as women-specific or not.

## Folder structure

```         
Chapter2_Pixels/
├── Scripts/          R scripts (described below)
│   └── python/       image pipeline: face verification, face detection, gender classification
├── Inputs/           MP data, image counts and validation data (see "Data")
│   └── Dictionary/   PQ corpus, dictionary, hand-coded samples
└── Outputs/          created by the scripts
    ├── Tables/       Word tables
    ├── Plots/        figures (.png)
    └── Results/      result files (.csv, .xlsx)
```

## How to run

1.  Set the working directory to the folder `Chapter2_Pixels`: `setwd("path/to/Chapter2_Pixels")`. All paths in the scripts are relative to this folder.
2.  Install the packages listed in `Scripts/00_Setup.R`. The script stops and names any that are missing.
3.  Run `source("Scripts/00_Run_All.R")`. It runs scripts 02 to 09 in order, each in a fresh R session, and shows their output in the R console. Each script can also be run on its own, as long as the scripts it depends on have run before.

`01_Collect_PQs.R`: Collects the PQ corpus from the UK Parliament Written Questions API. It is not part of the run, because the API can change; its output `Inputs/Dictionary/Full_PQs_2022_2024.csv` is included.

The Python scripts in `Scripts/python` ran in Google Colab on the Instagram images, which are not shared. Their output is `Inputs/Images_Classified.csv`.

## Scripts

**`00_Setup.R`**: packages, paths, number formats, table layout, shared definitions (party commitment, congruence groups, verification thresholds). Sourced by every script.

- Inputs: `Scripts/dissertation_style.R`, `Scripts/dissertation_tables.R`
- Outputs: creates the `Outputs` folders

**`00_Run_All.R`**: runs scripts 02 to 09 in order.

**`dissertation_style.R`**: figure style shared by all chapters.

**`dissertation_tables.R`**: number formats and Word table layout shared by all chapters.

**`01_Collect_PQs.R`**:

- Collects all written PQs tabled in the House of Commons in the observation window (not part of the run).

  - Inputs: UK Parliament Written Questions API
  - Outputs: `Inputs/Dictionary/PQ_2022_24_days/` (one file per day, not included), `Inputs/Dictionary/PQ_2022_24_fulltexts.rds`, `Inputs/Dictionary/Full_PQs_2022_2024.csv`

**`02_Validate_Face_Verification.R`**:

- Validation of face verification and gender classification on 1,000 hand-coded images; sets the verification thresholds.

  - Inputs: `Inputs/Validation_Fairface.csv`
  - Outputs: `Outputs/Tables/Table_2.2_Verification.docx`, `Outputs/Tables/Table_2.3_Gender_Accuracy.docx`, `Outputs/Plots/Figure_2.2_Validation_Outcome_by_Group.png`, `Outputs/Results/R_thresholds.csv`

**`03_Classify_PQs.R`**:

- Classifies all written PQs with the seeded dictionary and validates the classification.

  - Inputs: `Inputs/Dictionary/women_specific_dictionary_v6.yml`, `Inputs/Dictionary/Full_PQs_2022_2024.csv`, `Inputs/Dictionary/Coding_Sample_PQs.xlsx`, `Inputs/Dictionary/Validation_Sample_PQs_2023_24.csv`, `Inputs/Dictionary/Validation_Sample_PQs_2023_24_v2.csv`, `Inputs/Dictionary/Validation_Sample_PQs_final.csv`
  - Outputs: `Inputs/Dictionary/Classified_PQs.csv`, `Outputs/Results/R_dictionary_validation.csv`, `Outputs/Results/Dictionary_Errors_Development.xlsx`

**`04_Build_MP_Dataset.R`**:

- Builds the MP-level dataset: Instagram posts, people shown in images in which the MP was recognized, and women-specific PQs.

  - Inputs: `Inputs/UK_Final.csv`, `Inputs/Images_Classified.csv`, `Inputs/Dictionary/Classified_PQs.csv`, `Outputs/Results/R_thresholds.csv` (from 02)
  - Outputs: `Inputs/UK_Final_Fair.csv`

**`05_Build_Congruence_Sample.R`**:

- Congruence sample: MPs who appear with at least one other person in their images and submitted at least one PQ.

  - Inputs: `Inputs/UK_Final_Fair.csv`
  - Outputs: `Inputs/UK_Scatter.csv`

**`06_Results.R`**:

- Sample, descriptives, gender and party gaps, congruence, profiles.

  - Inputs: `Inputs/UK_Final_Fair.csv`
  - Outputs: `Outputs/Tables/Table_2.4_Sample_Description.docx`, `Table_2.5_Congruence_Groups.docx`, `Table_2.6_Profiles.docx`; `Outputs/Plots/Figure_2.3` to `Figure_2.14` (see "Tables and figures"); result files in `Outputs/Results` (`R_correlations.csv`, `R_correlation_differences.csv`, `R_H1_models.csv`, `R_gap_tests_MP_level.csv`, `R_party_gap_models.csv`, `R_pooled_shares.csv`, `R_PQ_shares.csv`, `R_descriptives.csv`, `R_Table_2.4.csv`, `R_Table_2.5.csv`, `R_groups_by_gender.csv`, `R_named_MPs.csv`, `R_profile_candidates.csv`)

**`07_Appendix.R`**:

- Validation, account adoption, significance tests and robustness checks.

  - Inputs: `Inputs/UK_Final_Fair.csv`, `Inputs/Validation_Deepface.csv`, `Inputs/Validation_Fairface.csv`, `Inputs/Images_Classified.csv`, `Outputs/Results/R_dictionary_validation.csv` (from 03), `Outputs/Results/R_thresholds.csv` (from 02)
  - Outputs: Tables A.1–A.4 and A.6–A.12 in `Outputs/Tables`; `Outputs/Results/R_DeepFace_share_bias.csv`, `Outputs/Results/R_Table_A.9_PanelB.csv`

**`08_Robustness_Strict_PQs.R`**:

- Robustness check with a strict definition of women-specific PQs.

  - Inputs: `Inputs/Dictionary/Classified_PQs.csv`, `Inputs/UK_Scatter.csv`
  - Outputs: `Outputs/Tables/Table_A.5_Strict_PQ_Robustness.docx`, `Outputs/Results/Strict_PQ_shares_by_MP.csv`

**`09_Robustness_All_Images.R`**:

- Robustness check with a visual measure based on all images.

  - Inputs: `Inputs/UK_Scatter.csv`, `Inputs/UK_Final_Fair.csv`, `Inputs/Images_Classified.csv`
  - Outputs: `Outputs/Tables/Table_A.13_All_Images_Robustness.docx`, `Outputs/Results/R_robustness_all_images.csv`

**`python/01_check_image_counts.py` to `python/05_gender_fairface.py`**:

- Image pipeline (Google Colab): checks the image counts per MP (01), verifies whether the MP appears in each image (02), DeepFace baseline gender classification (03, superseded, values in Table A.1), face detection with RetinaFace (04), gender classification with FairFace (05). Each script lists its inputs and outputs in its header.

  - Inputs: Instagram images and reference photos (not shared)
  - Outputs: the counts and verification distances in `Inputs/Images_Classified.csv`

**`python/06_figure_pipeline_example.py`**: illustration of the verification step on one example image; not part of the data pipeline.

## Tables and figures

| Item | Content | Source |
|------------------------|------------------------|------------------------|
| Table 2.1 | Word: Automated analysis of Instagram images | `Tables/Table_2.1_Automated_Classification.docx` |
| Table 2.2 | Validation of face verification: performance metrics by MP group | `02_Validate_Face_Verification.R` |
| Table 2.3 | Accuracy of gender classification (FairFace) by MP group and face type | `02_Validate_Face_Verification.R` |
| Table 2.4 | Sample description: Parliament, visual and substantive representation | `06_Results.R` |
| Table 2.5 | Congruence groups: 2x2 classification of MPs | `06_Results.R` |
| Table 2.6 | Visual and substantive representation of women, selected MPs | `06_Results.R` |
| Table A.1 | Validation of the DeepFace classifier | `07_Appendix.R` |
| Table A.2 | Bias in the share of women detected per image (FairFace) | `07_Appendix.R` |
| Table A.3 | MPs whose own face was classified as the other gender | `07_Appendix.R` |
| Table A.4 | Validation of the seeded dictionary | `07_Appendix.R` |
| Table A.5 | Main results under the broad and the strict definition of women-specific PQs | `08_Robustness_Strict_PQs.R` |
| Table A.6 | Average age of MPs by gender and party commitment | `07_Appendix.R` |
| Table A.7 | Account adoption and posting frequency by gender and age | `07_Appendix.R` |
| Table A.8 | Account adoption and posting frequency by party and age | `07_Appendix.R` |
| Table A.9 | Significance tests for gender and party gaps (Panels A and B) | `07_Appendix.R` |
| Table A.10 | Congruence correlations across three sample restrictions | `07_Appendix.R` |
| Table A.11 | Party-level correlations | `07_Appendix.R` |
| Table A.12 | Nested OLS models with interactions | `07_Appendix.R` |
| Table A.13 | Main results under the main visual measure and a measure based on all images | `09_Robustness_All_Images.R` |
| Figure 2.1 | Image: Instagram posts by Boris Johnson and Keir Starmer | Not shared |
| Figure 2.2 | Validation outcome by MP group | `02_Validate_Face_Verification.R` |
| Figure 2.3 | Instagram adoption and posting behavior by MP gender | `06_Results.R` |
| Figure 2.4 | Instagram adoption and posting behavior by party commitment | `06_Results.R` |
| Figure 2.5 | Share of women shown in Instagram images by MP gender | `06_Results.R` |
| Figure 2.6 | Submission of at least one PQ by MP gender | `06_Results.R` |
| Figure 2.7 | Women-specific PQs by MP gender | `06_Results.R` |
| Figure 2.8 | Share of women shown in Instagram images by party commitment | `06_Results.R` |
| Figure 2.9 | Submission of at least one PQ by party commitment | `06_Results.R` |
| Figure 2.10 | Women-specific PQs by party commitment | `06_Results.R` |
| Figure 2.11 | Relationship between visual and substantive representation | `06_Results.R` |
| Figure 2.12 | Visual and substantive representation by MP gender | `06_Results.R` |
| Figure 2.13 | Visual and substantive representation by party commitment | `06_Results.R` |
| Figure 2.14 | Distribution across congruence groups by MP gender and party commitment | `06_Results.R` |
| Figures 2.15, 2.16, 2.19, 2.20 | Image: Instagram posts by Liam Byrne | Not shared |
| Figures 2.17, 2.18 | Image: Instagram posts by Stella Creasy | Not shared |
| Figures 2.21, 2.22 | Image: Instagram posts by Emily Thornberry | Not shared |

## Data

| File | Content |
|---------------------------------------------|------------------------------------|
| `Inputs/UK_Final.csv` | MPs of the 2019 Parliament with gender, ethnicity, party, dates in office and Instagram handles |
| `Inputs/Images_Classified.csv` | One row per Instagram post: face verification distance and FairFace gender counts (output of the Python scripts). Captions and engagement figures are removed. |
| `Inputs/Validation_Fairface.csv`, `Inputs/Validation_Deepface.csv` | 1,000 hand-coded validation images |
| `Inputs/Dictionary/Full_PQs_2022_2024.csv` | All written PQs tabled in the House of Commons, 10 May 2022 to 30 May 2024 |
| `Inputs/Dictionary/women_specific_dictionary_v6.yml` | Seeded dictionary |
| `Inputs/Dictionary/Coding_Sample_PQs.xlsx` | 1,000 hand-coded PQs used to develop the dictionary |
| `Inputs/Dictionary/Validation_Sample_PQs_2023_24.csv`, `..._v2.csv` | Development samples 1 and 2 |
| `Inputs/Dictionary/Validation_Sample_PQs_final.csv` | Validation sample, hand-coded blind (Table A.4) |

Instagram images are not shared. The Python scripts document how the counts in `Images_Classified.csv` were produced.

### Coding notes

- The visual measure counts only images in which face verification recognized the MP; the MP's own face is removed from the count. Verification thresholds differ by MP gender and visible minority status (Table 2.2).
- Gender is classified with FairFace, which replaced the DeepFace classifier because of its bias against women's faces (Appendix A.1–A.2).
- A PQ is women-specific if the seeded dictionary flags it. The coding rules are in Appendix A.5; a strict definition is tested in Table A.5.
- Party commitment to gender equality: high (Labour and Labour Co-operative, Liberal Democrats, SNP, Greens, Plaid Cymru) versus low (Conservatives, DUP, Alliance, Alba, SDLP). Independents, Sinn Féin and the Speaker are excluded from party comparisons.

## Software

RStudio 2026.11.1+204 "Montauk Daisy" Release (89da039685c00351300e398e01e286111e5b99d3, 2026-11-12) for windows Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) RStudio/2026.11.1+204 Chrome/152.0.7977.169 Electron/44.10.0 Safari/537.36, Quarto 1.10.19

Python scripts: Google Colab with deepface, retina-face, torch (FairFace) and opencv.
