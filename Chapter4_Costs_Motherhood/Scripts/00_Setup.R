# Shared settings for all Chapter 4 scripts: packages, paths, number formats,
# table layout, cleaning helpers, recoding and polarity check
# - Outputs/Results/Polarity_checks.csv"

if (!file.exists(file.path("Scripts", "00_Setup.R"))) {
  stop("Set the working directory to the project folder (Chapter4_Costs_Motherhood), ",
       "for example by opening Chapter4_Costs_Motherhood.Rproj.", call. = FALSE)
}

packages <- c("dplyr", "tidyr", "stringr", "purrr", "ggplot2", "scales", "flextable",
              "officer", "broom", "mediation", "effectsize")
missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages) > 0) {
  stop("Install these packages first: ", paste(missing_packages, collapse = ", "), call. = FALSE)
}

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(ggplot2)
  library(flextable)
  library(officer)
  library(broom)
})

input_dir   <- "Inputs"
data_dir    <- file.path("Outputs", "Data")
table_dir   <- file.path("Outputs", "Tables")
plot_dir    <- file.path("Outputs", "Plots")
results_dir <- file.path("Outputs", "Results")
for (d in c(data_dir, table_dir, plot_dir, results_dir)) dir.create(d, showWarnings = FALSE, recursive = TRUE)

source(file.path("Scripts", "dissertation_style.R"))

# Year of the survey
survey_year <- 2026

source(file.path("Scripts", "dissertation_tables.R"))

# Cleaning helpers (02_Clean_CH.R, 03_Clean_DE.R) -------------------------------

# Reads Qualtrics export and detects the encoding
read_qualtrics <- function(file) {
  path <- file.path(input_dir, file)
  if (!file.exists(path)) stop("Missing input file: ", path, call. = FALSE)
  if (file.size(path) == 0) stop(path, " is empty: run 01_Prepare_Raw_Data.R again.", call. = FALSE)
  b <- readBin(path, "raw", n = 3)
  enc <- if (length(b) >= 2 && b[1] == as.raw(0xFF) && b[2] == as.raw(0xFE)) {
    "UTF-16LE"
  } else if (length(b) == 3 && all(b == as.raw(c(0xEF, 0xBB, 0xBF)))) {
    "UTF-8-BOM"
  } else if (all(validUTF8(readLines(path, warn = FALSE)))) {
    "UTF-8"
  } else {
    "windows-1252"
  }
  con <- file(path, encoding = enc); header <- readLines(con, n = 1, warn = FALSE); close(con)
  header <- sub("^﻿", "", header)
  counts <- c("," = lengths(regmatches(header, gregexpr(",", header))),
              ";" = lengths(regmatches(header, gregexpr(";", header))),
              "\t" = lengths(regmatches(header, gregexpr("\t", header))))
  sep <- names(which.max(counts))
  d <- read.csv(path, sep = sep, stringsAsFactors = FALSE, fileEncoding = enc)
  names(d) <- sub("^X\\.U\\.FEFF\\.|^ï»¿|^﻿", "", names(d))
  if (ncol(d) < 2) stop("Could not read ", path, " (encoding ", enc, ", separator '", sep, "').", call. = FALSE)
  message(file, ": ", nrow(d), " rows, ", ncol(d), " columns (", enc, ", sep '", sep, "')")
  d
}

# Converts text to numbers
to_num <- function(x) suppressWarnings(as.numeric(as.character(x)))

# Recodes Likert scale
recode_likert7 <- function(x) {
  case_when(
    x == "Lehne voll und ganz ab"  ~ 1,
    x == "Lehne ab"                ~ 2,
    x == "Lehne eher ab"           ~ 3,
    x == "Teils / teils"           ~ 4,
    x == "Stimme eher zu"          ~ 5,
    x == "Stimme zu"               ~ 6,
    x == "Stimme voll und ganz zu" ~ 7,
    TRUE                           ~ NA_real_
  )
}

# Mean of answered items; desktop and mobile versions are separate
# questions, each respondent answered only one version
combine_desktop_mobile <- function(desktop, mobile) {
  d <- rowMeans(as.matrix(desktop), na.rm = TRUE)
  m <- rowMeans(as.matrix(mobile),  na.rm = TRUE)
  d[is.nan(d)] <- NA
  m[is.nan(m)] <- NA
  coalesce(d, m)
}

# Trait and viability measures for one condition. `k` is the column stem of the
# condition (e.g. "mat_ch", "mat_work_cdu"); `fix` maps the standard column
# names to the few names that differ in the Qualtrics export.
#
# Item polarity (anchors left:right as shown in Qualtrics)
# Desktop matrix  _1 kalt:warm                            no recode
#                 _2 inkompetent:kompetent                no recode
#                 _3 sympathisch:unsympathisch            recoded 8 - x
#                 _4 nicht vertrauenswuerdig:vertrauensw. no recode

# Mobile sliders  _war/_wa, _ko, _sy, _tr: 7 = positive pole, no recode
# Warmth: mean of items 1, 3 and 4. 
# Competence: item 2 (single item, see Appendix C.7)
# Viability: mean of three 7-point items
# Issue competence: 0-100.

# 04_Polarity_Checks.R reports the item correlations by country and device.
condition_measures <- function(d, k, fix = character(0)) {
  col <- function(name) {
    name <- if (name %in% names(fix)) fix[[name]] else name
    if (!name %in% names(d)) stop("Column not found: ", name, call. = FALSE)
    d[[name]]
  }
  desk  <- lapply(1:4, function(i) to_num(col(paste0("war_", k, "_", i))))
  desk[[3]] <- 8 - desk[[3]]
  mob   <- lapply(c(war = "war", ko = "ko", sy = "sy", tr = "tr"),
                  function(s) to_num(col(paste0("mwar_", k, "_", s, "_1"))))
  viab  <- lapply(1:3, function(i) recode_likert7(col(paste0("viab_", k, "_", i))))
  mviab <- lapply(1:3, function(i) recode_likert7(col(paste0("mviab_", k, "_", i))))
  iss   <- lapply(1:6, function(i) coalesce(to_num(col(paste0("iss_", k, "_", i))),
                                            to_num(col(paste0("miss_", k, "_", i)))))
  tibble(
    warmth         = combine_desktop_mobile(cbind(desk[[1]], desk[[3]], desk[[4]]),
                                            cbind(mob$war, mob$sy, mob$tr)),
    competence     = coalesce(desk[[2]], mob$ko),
    warm           = coalesce(desk[[1]], mob$war),
    symp           = coalesce(desk[[3]], mob$sy),
    trust          = coalesce(desk[[4]], mob$tr),
    viability      = combine_desktop_mobile(do.call(cbind, viab), do.call(cbind, mviab)),
    qual           = coalesce(viab[[1]], mviab[[1]]),
    time           = coalesce(viab[[2]], mviab[[2]]),
    comm           = coalesce(viab[[3]], mviab[[3]]),
    iss_healthcare = iss[[1]],
    iss_childcare  = iss[[2]],
    iss_education  = iss[[3]],
    iss_social     = iss[[4]],
    iss_finance    = iss[[5]],
    iss_defense    = iss[[6]],
    mobile         = as.numeric(is.na(desk[[2]]) & !is.na(mob$ko))
  )
}

# Long format: background variables plus the measures of the
# condition the respondent saw
long_format <- function(d, conds, background, fix = character(0)) {
  bind_rows(lapply(conds, function(k) {
    rows <- d$condition == k
    bind_cols(d[rows, background, drop = FALSE],
              condition_measures(d, k, fix)[rows, ])
  }))
}

# Recoding gender and parenthood block (e1-e9), identical in both countries
family_variables <- function(d) {
  d %>% mutate(
    across(c(e1_1, e1_2, e1_3, e1_4), recode_likert7),
    e1_5 = 8 - recode_likert7(e1_5),              # agreement = less traditional
    gender_attitudes = rowMeans(cbind(e1_1, e1_2, e1_3, e1_4, e1_5), na.rm = TRUE),  # higher = more traditional
    has_children  = as.numeric(e2 == "Ja"),
    n_children    = to_num(e3),
    child_under18 = as.numeric(e4 == "Ja"),
    child_under6  = as.numeric(e5 == "Ja"),
    single_parent = as.numeric(e6 == "Ja"),
    employment_single = case_when(e7 == "Ja, Vollzeit" ~ "fulltime",
                                  e7 == "Ja, Teilzeit" ~ "parttime",
                                  e7 == "Nein"         ~ "not_employed",
                                  TRUE ~ NA_character_),
    work_division = case_when(
      e8 == "Mein/e Partner/in arbeitet, ich arbeite nicht" ~ 1,
      e8 == "Mein/e Partner/in arbeitet mehr als ich"       ~ 2,
      e8 == "Wir arbeiten ungefähr gleich viel"             ~ 3,
      e8 == "Ich arbeite mehr als mein/e Partner/in"        ~ 4,
      e8 == "Ich arbeite, mein/e Partner/in arbeitet nicht" ~ 5,
      e8 == "Keiner von uns ist erwerbstätig"               ~ 6,
      TRUE ~ NA_real_),
    childcare_fairness = case_when(
      e9 == "Sehr ungerecht" ~ 1, e9 == "Eher ungerecht" ~ 2, e9 == "Teils / teils" ~ 3,
      e9 == "Eher gerecht"   ~ 4, e9 == "Sehr gerecht"   ~ 5, TRUE ~ NA_real_)
  )
}

age_group <- function(birth_year) {
  case_when(birth_year >= 1992 & birth_year <= 2008 ~ "18-34",
            birth_year >= 1972 & birth_year <= 1991 ~ "35-54",
            birth_year <= 1971 ~ "55+",
            TRUE ~ NA_character_)
}

# Education: university entrance qualification (Matura, Abitur, Fachhochschulreife)
# or a higher degree.
edu_high <- "Matura/Abitur or higher"
edu_low  <- "Lower"

write_data <- function(d, file) {
  write.csv(d, file.path(data_dir, file), row.names = FALSE, fileEncoding = "UTF-8")
  message("Saved: ", file, " (", nrow(d), " rows)")
}


# Analysis data (scripts 07 to 09) ------------------------------------------------

cond_levels <- c("masc", "mat", "mat_work", "fem", "soft", "hard")
cond_labels <- c(mat      = "Maternal appeal (home)",
                 mat_work = "Maternal appeal (work)",
                 fem      = "Feminine image",
                 masc     = "Masculine image",
                 soft     = "Maternal (home) + soft issue",
                 hard     = "Maternal (home) + hard issue")

# Both countries get the same condition variable `cond` (reference: masculine
# image). In Germany, the SPD and CDU versions of each image are pooled
load_country <- function(country) {
  file <- file.path(data_dir, paste0(country, "_long.csv"))
  if (!file.exists(file)) stop("Run the cleaning scripts first (", file, " is missing).", call. = FALSE)
  d <- read.csv(file, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
  d$cond <- if (country == "CH") sub("_ch$", "", d$condition) else d$image_condition
  d$cond <- factor(d$cond, levels = cond_levels)
  d %>% mutate(age        = survey_year - as.numeric(birth_year),
               matura     = as.numeric(edu_group == edu_high),
               has_kids   = as.numeric(!is.na(has_children) & has_children == 1))
}

# The four image conditions without issue message
images_only <- function(d) d %>% filter(cond %in% c("masc", "mat", "mat_work", "fem")) %>% droplevels()

country_names <- c(CH = "Switzerland", DE = "Germany")
