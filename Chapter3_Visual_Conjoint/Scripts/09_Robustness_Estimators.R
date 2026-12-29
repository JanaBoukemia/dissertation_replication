# The main AMCEs with three estimators (cregg, cjoint, OLS with clustered
# standard errors); all three should give the same estimates.

source(file.path("Scripts", "00_Setup.R"))
women <- load_women()

d     <- women %>% filter(!is.na(chosen_fobr), !is.na(chosen_trust))
d_men <- d %>% filter(gender == "gender_male") %>% droplevels()

compare_methods <- function(data, rhs, outcome) {
  f <- as.formula(paste(outcome, "~", rhs))
  out_cregg <- cregg::cj(data, f, id = ~ResponseId) %>%
    filter(estimate != 0) %>%
    transmute(term = paste0(feature, level), cregg = estimate)
  cj_fit <- cjoint::amce(f, data = as.data.frame(data), respondent.id = "ResponseId", cluster = TRUE)
  out_cjoint <- summary(cj_fit)$amce %>%
    transmute(term = paste0(Attribute, Level), cjoint = Estimate)
  out_ols <- estimatr::tidy(estimatr::lm_robust(f, data = data, clusters = ResponseId)) %>%
    filter(term != "(Intercept)") %>%
    transmute(term, ols = estimate)
  out_cregg %>%
    left_join(out_cjoint, by = "term") %>%
    left_join(out_ols, by = "term") %>%
    mutate(outcome = label_outcomes(outcome), .before = 1)
}

methods_table <- bind_rows(compare_methods(d,     "gender",      "chosen_fobr"),
                           compare_methods(d,     "gender",      "chosen_trust"),
                           compare_methods(d_men, "att1 + att2", "chosen_fobr"),
                           compare_methods(d_men, "att1 + att2", "chosen_trust"))
print(as_tibble(methods_table), n = Inf)
cat("Largest difference to cregg: cjoint", max(abs(methods_table$cjoint - methods_table$cregg)),
    "| OLS", max(abs(methods_table$ols - methods_table$cregg)), "\n")
write_csv(methods_table, file.path(results_dir, "AMCE_methods.csv"))
