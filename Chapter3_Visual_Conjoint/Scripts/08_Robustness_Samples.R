# AMCEs in samples filtered by the attention checks
# Figures B.2-B.4

source(file.path("Scripts", "00_Setup.R"))
women <- load_women()

samples <- list("All women respondents" = women,
                "At least one correct"  = women %>% filter(passed_one),
                "At least half correct" = women %>% filter(passed_half),
                "All checks correct"    = women %>% filter(passed_all))
n_resp <- map_int(samples, ~ n_distinct(.x$ResponseId))
print(n_resp)

gender_res <- imap_dfr(samples, ~ run_cj(.x, "gender") %>% mutate(Sample = .y))
att_res    <- imap_dfr(samples, ~ run_cj(filter(.x, gender == "gender_male"), "att1 + att2") %>%
                         mutate(Sample = .y))
print(gender_res %>% filter(label == "Women MPs") %>% select(Sample, Outcome, estimate, std.error, p))

fig_B.2 <- plot_effects(gender_res, color = "Sample", palette = sample_cols, facet = "Outcome",
                        order = order_gender, xlab = xlab_amce, xlim = c(-0.05, 0.20)) +
  ggtitle("AMCE of MP gender: different samples")
save_fig(fig_B.2, file.path(plot_dir, "Figure_B.2_AMCE_Gender_Samples.png"), height = 6)

fig_B.3 <- plot_effects(filter(att_res, feature == "att1"), color = "Sample", palette = sample_cols,
                        facet = "Outcome", order = order_issue, xlab = xlab_amce, xlim = c(-0.05, 0.30)) +
  ggtitle("AMCE of issue-based appeals by men MPs: different samples")
save_fig(fig_B.3, file.path(plot_dir, "Figure_B.3_AMCE_Issue_Men_MPs_Samples.png"), height = 7)

fig_B.4 <- plot_effects(filter(att_res, feature == "att2"), color = "Sample", palette = sample_cols,
                        facet = "Outcome", order = order_identity, xlab = xlab_amce, xlim = c(-0.05, 0.30)) +
  ggtitle("AMCE of identity-based appeals by men MPs: different samples")
save_fig(fig_B.4, file.path(plot_dir, "Figure_B.4_AMCE_Identity_Men_MPs_Samples.png"), height = 7)

write_csv(bind_rows(gender_res, att_res), file.path(results_dir, "AMCE_samples.csv"))
write_csv(tibble(Sample = names(n_resp), respondents = n_resp), file.path(results_dir, "Sample_sizes_filtered.csv"))
