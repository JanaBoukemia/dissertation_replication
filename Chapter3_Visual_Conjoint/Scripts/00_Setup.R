# Shared settings for all Chapter 3 scripts: packages, paths, number formats,
# table layout, cleaning helpers and the analysis data.
# Every script is run from the project folder (open Chapter3_Visual_Conjoint.Rproj).

if (!file.exists(file.path("Scripts", "00_Setup.R"))) {
  stop("Set the working directory to the project folder (Chapter3_Visual_Conjoint), ",
       "for example by opening Chapter3_Visual_Conjoint.Rproj.", call. = FALSE)
}

packages <- c("dplyr", "tidyr", "stringr", "readr", "purrr", "ggplot2", "scales",
              "flextable", "officer", "lubridate", "cregg", "cjoint", "estimatr")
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
  library(cregg)
})

input_dir   <- "Inputs"
data_dir    <- file.path("Outputs", "Data")
table_dir   <- file.path("Outputs", "Tables")
plot_dir    <- file.path("Outputs", "Plots")
results_dir <- file.path("Outputs", "Results")
for (d in c(data_dir, table_dir, plot_dir, results_dir)) dir.create(d, showWarnings = FALSE, recursive = TRUE)

source(file.path("Scripts", "dissertation_style.R"))


source(file.path("Scripts", "dissertation_tables.R"))   # number formats and Word tables


# Cleaning helpers (03_Clean_Survey1.R, 04_Clean_Survey2.R) --------------------

# Qualtrics names of the conjoint variables. Spaces in the raw names differ
# between survey versions and are removed before renaming.
task_columns <- c(
  att1_left_1 = "__js_1it_att1_L",
  att2_left_1 = "__js_1it_att2_L",
  gender_left_1 = "__js_1it_gender_L",
  att1_right_1 = "__js_1it_att1_R",
  att2_right_1 = "__js_1it_att2_R",
  gender_right_1 = "__js_1it_gender_R",
  att1_left_2 = "__js_2it_att1_L",
  att2_left_2 = "__js_2it_att2_L",
  gender_left_2 = "__js_2it_gender_L",
  att1_right_2 = "__js_2it_att1_R",
  att2_right_2 = "__js_2it_att2_R",
  gender_right_2 = "__js_2it_gender_R",
  trust_a_1 = "c1_desk_1it_17",
  trust_b_1 = "c1_desk_1it_19",
  trust_choice_1 = "c2_desk_1it",
  fobr_a_1 = "c3_desk_1it_4",
  fobr_b_1 = "c3_desk_1it_7",
  fobr_choice_1 = "c4_desk_1it",
  test_f_left_1 = "c5_desk_fem_le_1it",
  test_m_left_1 = "c5_desk_ma_le_1it",
  test_f_right_1 = "c5_desk_fem_rig_1it",
  test_m_right_1 = "c5_desk_ma_rig_1it",
  trust_a_2 = "c1_desk_2it_4",
  trust_b_2 = "c1_desk_2it_17",
  trust_choice_2 = "c2_desk_2it",
  fobr_a_2 = "c3_desk_2it_4",
  fobr_b_2 = "c3_desk_2it_7",
  fobr_choice_2 = "c4_desk_2it",
  test_f_left_2 = "c5_desk_fem_le_2it",
  test_m_left_2 = "c5_desk_ma_le_2it",
  test_f_right_2 = "c5_desk_fem_rig_2it",
  test_m_right_2 = "c5_desk_ma_rig_2it",
  mob_trust_a_1 = "c1_mob_1it_4",
  mob_trust_b_1 = "c1_mob_1it_17",
  mob_trust_choice_1 = "c2_mob_1it",
  mob_fobr_a_1 = "c3_mob_1it_4",
  mob_fobr_b_1 = "c3_mob_1it_7",
  mob_fobr_choice_1 = "c4_mob_1it",
  mob_test_f_left_1 = "c5_mob_fem_le_1it",
  mob_test_m_left_1 = "c5_mob_ma_le_1it",
  mob_test_f_right_1 = "c5_mob_fem_rig_1it",
  mob_test_m_right_1 = "c5_mob_ma_rig_1it",
  mob_trust_a_2 = "c1_mob_2it_4",
  mob_trust_b_2 = "c1_mob_2it_17",
  mob_trust_choice_2 = "c2_mob_2it",
  mob_fobr_a_2 = "c3_mob_2it_4",
  mob_fobr_b_2 = "c3_mob_2it_7",
  mob_fobr_choice_2 = "c4_mob_2it",
  mob_test_f_left_2 = "c5_mob_fem_le_2it",
  mob_test_m_left_2 = "c5_mob_ma_le_2it",
  mob_test_f_right_2 = "c5_mob_fem_rig_2it",
  mob_test_m_right_2 = "c5_mob_ma_rig_2it"
)

read_survey <- function(file) {
  d <- read_csv(file.path(input_dir, file), show_col_types = FALSE)
  names(d) <- str_remove_all(names(d), "\\s")
  stopifnot(!anyDuplicated(names(d)))
  d
}

# Answers to the attention check: desktop and mobile versions, women and men
# politicians are separate questions; at most one of them was shown.
combine_answers <- function(...) {
  x <- do.call(paste, c(lapply(list(...), as.character), sep = " "))
  x <- trimws(gsub("\\s+", " ", gsub("\\bNA\\b", "", x)))
  na_if(x, "")
}

first_answer <- function(desktop, mobile) {
  desktop <- as.character(desktop); mobile <- as.character(mobile)
  tolower(case_when(!is.na(desktop) & desktop != "" ~ desktop,
                    !is.na(mobile)  & mobile  != "" ~ mobile,
                    TRUE ~ NA_character_))
}

# Vignette number 1-18: men odd, women even
vignette_number <- function(gender, att1, att2) {
  a1 <- c("No appeal" = 1, "General topic" = 3, "Women topic" = 5)[as.character(att1)]
  a2 <- c("No appeal" = 0, "Depict men" = 6, "Depict women" = 12)[as.character(att2)]
  g  <- c("male" = 0, "female" = 1)[as.character(gender)]
  unname(a1 + a2 + g)
}

is_finished <- function(x) tolower(as.character(x)) %in% c("true", "1")

no_choice <- function(d) {
  is.na(d$trust_choice_1) & is.na(d$trust_choice_2) & is.na(d$fobr_choice_1) & is.na(d$fobr_choice_2) &
    is.na(d$mob_trust_choice_1) & is.na(d$mob_trust_choice_2) &
    is.na(d$mob_fobr_choice_1) & is.na(d$mob_fobr_choice_2)
}

clean_columns <- c("ResponseId", "survey", "startdate", "country", "gender_resp", "click", "lr", "mobile",
                   "att1_left_1",  "att2_left_1",  "gender_left_1",  "vig_left_1",  "test_left_1",
                   "att1_right_1", "att2_right_1", "gender_right_1", "vig_right_1", "test_right_1",
                   "fin_trust_choice_1", "fin_fobr_choice_1", "trust_a_1", "trust_b_1", "fobr_a_1", "fobr_b_1",
                   "att1_left_2",  "att2_left_2",  "gender_left_2",  "vig_left_2",  "test_left_2",
                   "att1_right_2", "att2_right_2", "gender_right_2", "vig_right_2", "test_right_2",
                   "fin_trust_choice_2", "fin_fobr_choice_2", "trust_a_2", "trust_b_2", "fobr_a_2", "fobr_b_2")

# Steps shared by both surveys after the survey-specific renaming and filtering
finish_cleaning <- function(d, survey_no) {
  for (s in c("left_1", "right_1", "left_2", "right_2")) {
    d[[paste0("test_", s)]] <- combine_answers(d[[paste0("test_f_", s)]], d[[paste0("test_m_", s)]],
                                               d[[paste0("mob_test_f_", s)]], d[[paste0("mob_test_m_", s)]])
    d[[paste0("vig_", s)]]  <- vignette_number(d[[paste0("gender_", s)]], d[[paste0("att1_", s)]],
                                               d[[paste0("att2_", s)]])
  }
  d$mobile <- as.integer(rowSums(!is.na(d[grep("^mob_test_", names(d))])) > 0)
  for (k in c("trust_choice_1", "trust_choice_2", "fobr_choice_1", "fobr_choice_2")) {
    d[[paste0("fin_", k)]] <- first_answer(d[[k]], d[[paste0("mob_", k)]])
  }
  # Left-right scale from 1 (left) to 11 (right); negative codes are missing
  lr <- suppressWarnings(as.numeric(d$lr))
  d$lr <- case_when(lr >= 1 & lr <= 5 ~ "left", lr == 6 ~ "centre", lr >= 7 & lr <= 11 ~ "right",
                    TRUE ~ NA_character_)
  d$survey <- survey_no
  d[clean_columns]
}


# Analysis data (scripts 06 to 13) ---------------------------------------------

is_female <- function(x) tolower(trimws(x)) %in% "female"

# First level = reference category. Levels get a prefix because cregg cannot
# handle the same level name ("No appeal") in two attributes.
prep_cj <- function(d) {
  d %>% mutate(
    gender = factor(gender, levels = c("male", "female"),
                    labels = c("gender_male", "gender_female")),
    att1   = factor(att1, levels = c("No appeal", "General topic", "Women topic"),
                    labels = c("att1_No appeal", "att1_General topic", "att1_Women topic")),
    att2   = factor(att2, levels = c("No appeal", "Depict men", "Depict women"),
                    labels = c("att2_No appeal", "att2_Depict men", "att2_Depict women"))
  )
}

# Women respondents who clicked the button to see both profiles and made both
# choices (exclusions in 05_Attention_Checks_Long_Format.R)
load_women <- function() {
  path <- file.path(data_dir, "Fullsample_long.csv")
  if (!file.exists(path)) stop("Run 05_Attention_Checks_Long_Format.R first.", call. = FALSE)
  women <- read_csv(path, show_col_types = FALSE) %>%
    filter(is_female(gender_resp)) %>%
    prep_cj()
  stopifnot(abs(mean(women$chosen_fobr,  na.rm = TRUE) - 0.5) < 1e-9,
            abs(mean(women$chosen_trust, na.rm = TRUE) - 0.5) < 1e-9)
  message("Women respondents: ", n_distinct(women$ResponseId))
  women
}

# Both outcomes at once: feeling represented (primary outcome) and trustworthiness
run_cj <- function(data, rhs, estimate = "amce", ...) {
  bind_rows(
    cj(data, as.formula(paste("chosen_fobr ~",  rhs)), id = ~ResponseId, estimate = estimate, ...),
    cj(data, as.formula(paste("chosen_trust ~", rhs)), id = ~ResponseId, estimate = estimate, ...)
  ) %>% tidy_cj()
}

# Estimates within each subgroup (column Group)
by_group <- function(data, rhs) {
  data %>% group_split(Group) %>%
    map_dfr(~ run_cj(.x, rhs) %>% mutate(Group = as.character(unique(.x$Group))))
}

# Difference between two AMCEs from one linear probability model, with
# respondent-clustered standard errors
amce_difference <- function(data, outcome, a, b) {
  fit <- estimatr::lm_robust(as.formula(paste(outcome, "~ att1 + att2")),
                             data = data, clusters = ResponseId)
  est <- unname(coef(fit)[a] - coef(fit)[b])
  V   <- vcov(fit)
  se  <- sqrt(V[a, a] + V[b, b] - 2 * V[a, b])
  tibble(Outcome = label_outcomes(outcome), estimate = est, std.error = se,
         lower = est - 1.96 * se, upper = est + 1.96 * se,
         p = 2 * pnorm(-abs(est / se)))
}

# Table note ending with the number of women respondents
note_with_n <- function(text, women) {
  as_paragraph(as_i("Note. "), paste0(text, " "), as_i("N"),
               paste0(" = ", fmt_int(n_distinct(women$ResponseId)), " women respondents."))
}

# Row orders in every figure (top to bottom) and axis labels
order_gender   <- c("Women MPs", "Men MPs")
order_issue    <- c("General topic", "Women's topic", "No appeal")
order_identity <- c("Depicts men", "Depicts women", "No appeal")
xlab_amce <- "AMCE (change in probability of being chosen)"
xlab_mm   <- "Marginal mean (probability of being chosen)"
