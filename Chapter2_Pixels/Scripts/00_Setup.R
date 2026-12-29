# Shared settings for all Chapter 2 scripts: packages, paths, number formats,
# table layout, cleaning helpers, recoding

if (!file.exists(file.path("Scripts", "00_Setup.R"))) {
  stop("Set the working directory to the project folder (Chapter2_Pixels), ",
       "for example by opening Chapter2_Pixels.Rproj.", call. = FALSE)
}

packages <- c("dplyr", "tidyr", "stringr", "readr", "purrr", "ggplot2", "scales",
              "flextable", "officer", "lubridate", "broom", "yaml", "readxl",
              "writexl", "gridExtra", "cowplot")
missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages) > 0) {
  stop("Install these packages first: ", paste(missing_packages, collapse = ", "), call. = FALSE)
}

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(readr)
  library(purrr)
  library(ggplot2)
  library(flextable)
  library(officer)
})

input_dir   <- "Inputs"
dict_dir    <- file.path(input_dir, "Dictionary")
table_dir   <- file.path("Outputs", "Tables")
plot_dir    <- file.path("Outputs", "Plots")
results_dir <- file.path("Outputs", "Results")
for (d in c(table_dir, plot_dir, results_dir)) dir.create(d, showWarnings = FALSE, recursive = TRUE)

source(file.path("Scripts", "dissertation_style.R"))

# Observation window: start of the 2022-23 session to dissolution
win_start <- as.Date("2022-05-10")
win_end   <- as.Date("2024-05-30")

source(file.path("Scripts", "dissertation_tables.R"))   # number formats and Word tables

# Accuracy tables (Tables 2.3 and A.1): one block per MP group, group and N
# shown once per block, "Overall" in bold
accuracy_table <- function(acc, caption, note) {
  first <- !duplicated(acc$Group)
  df <- tibble(Group       = ifelse(first, acc$Group, ""),
               `Face type` = acc$Face_Type,
               N           = ifelse(first, fmt_int(acc$N), ""),
               MAE         = fmt_num(acc$MAE),
               Bias        = fmt_num(acc$Bias),
               r           = fmt_nz(acc$r))
  block_ends <- which(c(acc$Group[-1] != acc$Group[-nrow(acc)], FALSE))
  ft <- make_table(df, caption, note, labels = list(Group = "MP group")) %>%
    italic(j = c("N", "r"), part = "header") %>%
    bold(i = which(acc$Group == "Overall"), part = "body")
  if (length(block_ends) > 0) {
    ft <- hline(ft, i = block_ends, border = fp_border(color = "grey60", width = 0.5))
  }
  ft
}

# Shared data definitions --------------------------------------------------------

std_gender <- function(x) {
  x <- tolower(trimws(as.character(x)))
  case_when(x %in% c("f", "female", "w") ~ "F",
            x %in% c("m", "male")        ~ "M",
            TRUE                         ~ NA_character_)
}

# Party commitment to gender equality (Section 2.2.3). Independents, Sinn Fein
# and the Speaker have no code.
assign_party_commitment <- function(party, labels = c("High commitment", "Low commitment")) {
  case_when(
    party %in% c("Lab", "Labour", "LCo", "Lab Co-op", "Labour Co-operative", "Labour (Co-op)",
                 "LD", "Lib Dem", "Liberal Democrat", "Liberal Democrats",
                 "SNP", "Scottish National Party", "Green", "Grn", "Green Party",
                 "PC", "Plaid Cymru") ~ labels[1],
    party %in% c("Con", "Conservative", "DUP", "Democratic Unionist Party", "Alliance",
                 "Alba", "Alba Party", "SDLP", "Social Democratic and Labour Party") ~ labels[2],
    TRUE ~ NA_character_)
}

group_party <- function(party) {
  factor(case_when(party %in% c("Lab", "Labour")                     ~ "Labour",
                   party %in% c("Con", "Conservative")               ~ "Conservative",
                   party %in% c("LD", "Lib Dem", "Liberal Democrat") ~ "Lib Dem",
                   party %in% c("SNP", "Scottish National Party")    ~ "SNP",
                   TRUE                                              ~ "Other"),
         levels = c("Labour", "Conservative", "Lib Dem", "SNP", "Other"))
}

group_levels <- c("Group 1: Working for Women", "Group 2: Critical Actors",
                  "Group 3: Non-Actors", "Group 4: Showing Women")

# Median split on both dimensions (Table 2.5)
congruence_groups <- function(visual, substantive) {
  v <- visual >= median(visual, na.rm = TRUE)
  s <- substantive >= median(substantive, na.rm = TRUE)
  factor(case_when(!v &  s ~ group_levels[1],
                    v &  s ~ group_levels[2],
                   !v & !s ~ group_levels[3],
                    v & !s ~ group_levels[4]),
         levels = group_levels)
}

# Face verification thresholds by MP gender and ethnicity (Table 2.2), written
# by 02_Validate_Face_Verification.R
add_thresholds <- function(df) {
  thresholds <- read.csv2(file.path(results_dir, "R_thresholds.csv"))
  df %>%
    mutate(gender_key = tolower(std_gender(gender_pol))) %>%
    left_join(thresholds, by = c("visible_minority", "gender_key" = "gender_pol")) %>%
    select(-gender_key) %>%
    mutate(politician_verified_adjusted = verification_distance <= threshold)
}
