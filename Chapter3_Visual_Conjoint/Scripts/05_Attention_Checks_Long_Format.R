# Excludes respondents who never clicked the button, scores the attention
# checks and reshapes the data to one row per profile.
# Input:  Outputs/Data/2_Survey1_clean.csv, Outputs/Data/2_Survey2_clean.csv
# Output: Outputs/Data/Fullsample_long.csv, Table B.1, attention check results

source(file.path("Scripts", "00_Setup.R"))

both <- bind_rows(read_csv(file.path(data_dir, "2_Survey1_clean.csv"), show_col_types = FALSE),
                  read_csv(file.path(data_dir, "2_Survey2_clean.csv"), show_col_types = FALSE))

# Button click ------------------------------------------------------------------
# Both profiles could not be shown on one screen; respondents switched between
# them with a button. Respondents who never clicked it did not see both
# profiles and are excluded (not pre-registered).
both <- both %>% mutate(clicked = coalesce(tolower(trimws(click)) == "clicked", FALSE))

clicks <- both %>%
  filter(is_female(gender_resp)) %>%
  group_by(survey, country) %>%
  summarise(women = n(), no_click = sum(!clicked), .groups = "drop") %>%
  mutate(no_click_pct = round(100 * no_click / women, 1))
print(clicks)

both <- both %>% filter(clicked)

# Attention checks --------------------------------------------------------------
# Shown only for profiles with a speech: "What was she/he talking about?"
# Options: equal pay, affordable housing, access to higher education. Profiles
# without a speech have no check; an unanswered check counts as wrong.
std_answer <- function(x) {
  x <- tolower(trimws(x))
  case_when(str_detect(x, "wohnraum|housing")         ~ "housing",
            str_detect(x, "lohngleichheit|equal pay") ~ "equal_pay",
            str_detect(x, "bildung|education")        ~ "education",
            TRUE ~ NA_character_)
}
correct_topic <- function(att1) {
  case_when(att1 == "General topic" ~ "housing",
            att1 == "Women topic"   ~ "equal_pay",
            TRUE ~ NA_character_)
}
check_result <- function(answer, att1) {
  truth <- correct_topic(att1)
  if_else(is.na(truth), NA, coalesce(std_answer(answer) == truth, FALSE))
}

both <- both %>%
  mutate(ok_left_1  = check_result(test_left_1,  att1_left_1),
         ok_right_1 = check_result(test_right_1, att1_right_1),
         ok_left_2  = check_result(test_left_2,  att1_left_2),
         ok_right_2 = check_result(test_right_2, att1_right_2)) %>%
  mutate(n_checks_shown  = rowSums(!is.na(across(starts_with("ok_")))),
         n_checks_passed = rowSums(across(starts_with("ok_")), na.rm = TRUE),
         share_passed    = if_else(n_checks_shown > 0, n_checks_passed / n_checks_shown, NA_real_),
         # Respondents who saw no speech cannot fail a check and stay in every sample
         passed_all  = n_checks_passed == n_checks_shown,
         passed_half = n_checks_shown == 0 | share_passed >= 0.5,
         passed_one  = n_checks_shown == 0 | n_checks_passed >= 1)

# Respondents with a missing choice in either task
n_before_missing <- sum(is_female(both$gender_resp))
both <- both %>%
  filter(!is.na(gender_left_1), !is.na(gender_right_1), !is.na(gender_left_2), !is.na(gender_right_2),
         !is.na(fin_trust_choice_1), !is.na(fin_trust_choice_2),
         !is.na(fin_fobr_choice_1), !is.na(fin_fobr_choice_2))
n_missing_choice <- n_before_missing - sum(is_female(both$gender_resp))

# Attention check results (Appendix B.7): women respondents, one row per check shown
checks_long <- both %>%
  filter(is_female(gender_resp)) %>%
  select(ResponseId, matches("^(ok|test|att1)_(left|right)_[12]$")) %>%
  pivot_longer(-ResponseId, names_to = c(".value", "side", "task"),
               names_pattern = "^(ok|test|att1)_(left|right)_([12])$") %>%
  filter(!is.na(ok)) %>%
  mutate(answer = std_answer(test),
         answer_type = case_when(ok                    ~ "Correct",
                                 is.na(answer)         ~ "No answer",
                                 answer == "education" ~ "Wrong: higher education (not in the experiment)",
                                 TRUE                  ~ "Wrong: the other topic in the experiment"))

accuracy <- bind_rows(
  checks_long %>% summarise(checks = n(), correct_pct = round(100 * mean(ok), 1)) %>% mutate(group = "All checks"),
  checks_long %>% group_by(group = paste("Task", task)) %>% summarise(checks = n(), correct_pct = round(100 * mean(ok), 1)),
  checks_long %>% group_by(group = att1) %>% summarise(checks = n(), correct_pct = round(100 * mean(ok), 1))
)
wrong_answers <- checks_long %>%
  filter(!ok) %>%
  count(answer_type) %>%
  mutate(pct_of_wrong = round(100 * n / sum(n), 1))
pass_rates <- both %>%
  filter(is_female(gender_resp)) %>%
  summarise(respondents     = n(),
            passed_one_pct  = round(100 * mean(passed_one), 1),
            passed_half_pct = round(100 * mean(passed_half), 1),
            passed_all_pct  = round(100 * mean(passed_all), 1),
            no_check_pct    = round(100 * mean(n_checks_shown == 0), 1))
print(accuracy); print(wrong_answers); print(pass_rates)

write_csv(accuracy,      file.path(results_dir, "Attention_check_accuracy.csv"))
write_csv(wrong_answers, file.path(results_dir, "Attention_check_wrong_answers.csv"))
write_csv(pass_rates,    file.path(results_dir, "Attention_check_pass_rates.csv"))

# Long format: one row per profile ------------------------------------------------
reshape_side <- function(var) {
  both %>%
    select(ResponseId, matches(paste0("^", var, "_(left|right)_[12]$"))) %>%
    pivot_longer(-ResponseId, names_to = c("side", "task"),
                 names_pattern = paste0("^", var, "_(left|right)_([12])$"), values_to = var) %>%
    mutate(iteration = paste0(task, "_", side)) %>%
    select(-side, -task)
}

choices <- both %>%
  select(ResponseId, matches("^fin_(trust|fobr)_choice_[12]$")) %>%
  pivot_longer(-ResponseId, names_to = c("variable", "task"),
               names_pattern = "^fin_(trust|fobr)_choice_([12])$", values_to = "choice") %>%
  pivot_wider(names_from = variable, values_from = choice, names_glue = "fin_{variable}_choice")
choices <- bind_rows(mutate(choices, iteration = paste0(task, "_left")),
                     mutate(choices, iteration = paste0(task, "_right"))) %>%
  select(-task)

std_choice <- function(x) case_when(x %in% c("profil a", "profile a") ~ "profile_a",
                                    x %in% c("profil b", "profile b") ~ "profile_b",
                                    TRUE ~ NA_character_)

# Outcome: 1 if this profile was chosen, 0 if the other profile in the same
# task was chosen. Left = Profile A, right = Profile B.
both_long <- reduce(map(c("gender", "vig", "test", "att1", "att2"), reshape_side),
                    full_join, by = c("ResponseId", "iteration")) %>%
  full_join(choices, by = c("ResponseId", "iteration")) %>%
  left_join(both %>% select(ResponseId, survey, country, gender_resp, lr, mobile,
                            passed_all, passed_half, passed_one, n_checks_shown),
            by = "ResponseId") %>%
  mutate(fin_trust_choice = std_choice(fin_trust_choice),
         fin_fobr_choice  = std_choice(fin_fobr_choice),
         side = if_else(str_detect(iteration, "_left$"), "left", "right"),
         chosen_trust = case_when(is.na(fin_trust_choice) ~ NA_real_,
                                  (side == "left"  & fin_trust_choice == "profile_a") |
                                  (side == "right" & fin_trust_choice == "profile_b") ~ 1,
                                  TRUE ~ 0),
         chosen_fobr  = case_when(is.na(fin_fobr_choice) ~ NA_real_,
                                  (side == "left"  & fin_fobr_choice == "profile_a") |
                                  (side == "right" & fin_fobr_choice == "profile_b") ~ 1,
                                  TRUE ~ 0)) %>%
  relocate(ResponseId, iteration)

# Every task must have exactly one chosen profile per outcome
task_sums <- both_long %>%
  mutate(task = str_sub(iteration, 1, 1)) %>%
  group_by(ResponseId, task) %>%
  summarise(s_trust = sum(chosen_trust), s_fobr = sum(chosen_fobr), .groups = "drop")
stopifnot(all(task_sums$s_trust == 1), all(task_sums$s_fobr == 1))

write_csv(both_long, file.path(data_dir, "Fullsample_long.csv"))

# Table B.1: women respondents per survey and country ---------------------------
country_names <- c(ch = "Switzerland", de = "Germany", uk = "United Kingdom")
n_women <- both_long %>%
  filter(is_female(gender_resp)) %>%
  distinct(ResponseId, survey, country) %>%
  count(country, survey) %>%
  mutate(Country = factor(country_names[tolower(country)], levels = country_names))

table_B.1 <- n_women %>%
  select(Country, survey, n) %>%
  pivot_wider(names_from = survey, values_from = n, names_prefix = "Survey_") %>%
  arrange(Country) %>%
  mutate(Total = Survey_1 + Survey_2)
table_B.1 <- bind_rows(mutate(table_B.1, Country = as.character(Country)),
                       summarise(table_B.1, Country = "Total", across(c(Survey_1, Survey_2, Total), sum)))
print(table_B.1)
write_csv(table_B.1, file.path(results_dir, "Table_B.1_Women_per_survey_country.csv"))

n_women_before <- sum(clicks$women)
n_no_click     <- sum(clicks$no_click)
write_tables("Table_B.1_Women_per_Survey_Country.docx",
             make_table(mutate(table_B.1, across(-Country, fmt_int)),
                        caption = "Number of Women Respondents per Survey and Country",
                        labels  = list(Survey_1 = "Survey 1", Survey_2 = "Survey 2"),
                        note    = paste0("Women respondents in the analysis sample. Of ", fmt_int(n_women_before),
                                         " women respondents, ", fmt_int(n_no_click), " (",
                                         formatC(100 * n_no_click / n_women_before, format = "f", digits = 1),
                                         "%) never clicked the button to view both profiles, and ",
                                         fmt_int(n_missing_choice), " had a missing choice in at least one ",
                                         "task. Both groups are excluded (Appendix B.7).")) %>%
               bold(i = nrow(table_B.1), part = "body"))
