# Checks the item polarity after recoding (see condition_measures() in
# 00_Setup.R). Items that measure related traits should correlate positively,
# separately for the desktop (matrix) and the mobile (slider) version of the
# questions.
# - Outputs/Results/Polarity_checks.csv

source(file.path("Scripts", "00_Setup.R"))

cronbach_alpha <- function(items) {
  items <- na.omit(items)
  k <- ncol(items)
  k / (k - 1) * (1 - sum(apply(items, 2, var)) / var(rowSums(items)))
}

checks <- bind_rows(load_country("CH") %>% mutate(country = "Switzerland"),
                    load_country("DE") %>% mutate(country = "Germany")) %>%
  mutate(device = if_else(mobile == 1, "Mobile", "Desktop")) %>%
  group_by(country, device) %>%
  summarise(n                 = n(),
            r_warm_likeable   = cor(warm, symp, use = "pair"),
            r_warm_trust      = cor(warm, trust, use = "pair"),
            r_likeable_trust  = cor(symp, trust, use = "pair"),
            r_competence_qual = cor(competence, qual, use = "pair"),
            alpha_warmth      = cronbach_alpha(cbind(warm, symp, trust)),
            .groups = "drop") %>%
  mutate(across(where(is.double), ~ round(.x, 2)))

print(as.data.frame(checks))
if (any(select(checks, starts_with("r_")) < 0, na.rm = TRUE)) {
  warning("At least one item correlation is negative: check the recoding in 00_Setup.R.")
}
write.csv(checks, file.path(results_dir, "Polarity_checks.csv"), row.names = FALSE)
