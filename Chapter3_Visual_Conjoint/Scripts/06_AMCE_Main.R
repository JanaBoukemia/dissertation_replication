# Main conjoint analysis (Section 3.4)
# Figures 3.5-3.9; Table B.5 (differences in appeal effects between women and
# men MPs); Table B.6 (test of H1 and H2, pre-registered as H3 and H4)

source(file.path("Scripts", "00_Setup.R"))
women <- load_women()

women_profiles <- women %>% filter(gender == "gender_female")
men_profiles   <- women %>% filter(gender == "gender_male")

amce_gender <- run_cj(women, "gender")
amce_women  <- run_cj(women_profiles, "att1 + att2")
amce_men    <- run_cj(men_profiles,   "att1 + att2")
print(amce_gender %>% select(Outcome, label, estimate, std.error, p, lower, upper))
print(amce_women  %>% select(Outcome, feature, label, estimate, std.error, p, lower, upper))
print(amce_men    %>% select(Outcome, feature, label, estimate, std.error, p, lower, upper))

# Test of H1 and H2: for men MPs, speaking about equal pay versus being shown
# with women. Each AMCE is measured against its own placebo (the placebos
# differ: parliament image vs. bench).
h12 <- map_dfr(c("chosen_fobr", "chosen_trust"), ~
  amce_difference(men_profiles, .x, "att1att1_Women topic", "att2att2_Depict women"))
print(h12)

# Contrasts within each MP gender (Section 3.4)
contrasts <- map_dfr(c("chosen_fobr", "chosen_trust"), ~ bind_rows(
  amce_difference(women_profiles, .x, "att1att1_Women topic",  "att1att1_General topic") %>%
    mutate(MP = "Women MPs", comparison = "Women's topic vs. general topic"),
  amce_difference(men_profiles,   .x, "att1att1_Women topic",  "att1att1_General topic") %>%
    mutate(MP = "Men MPs",   comparison = "Women's topic vs. general topic"),
  amce_difference(women_profiles, .x, "att2att2_Depict women", "att2att2_Depict men") %>%
    mutate(MP = "Women MPs", comparison = "Depicts women vs. depicts men"),
  amce_difference(men_profiles,   .x, "att2att2_Depict women", "att2att2_Depict men") %>%
    mutate(MP = "Men MPs",   comparison = "Depicts women vs. depicts men")))
print(contrasts)

# Do appeal effects differ between women and men MPs? (exploratory)
interaction_test <- map_dfr(c("chosen_fobr", "chosen_trust"), function(o) {
  fit <- estimatr::lm_robust(as.formula(paste(o, "~ gender * (att1 + att2)")),
                             data = women, clusters = ResponseId)
  estimatr::tidy(fit) %>% filter(str_detect(term, ":")) %>% mutate(Outcome = label_outcomes(o))
})
print(interaction_test %>% select(Outcome, term, estimate, std.error, p.value))

# Table B.5 --------------------------------------------------------------------
term_labels <- c("gendergender_female:att1att1_General topic" = "Affordable housing",
                 "gendergender_female:att1att1_Women topic"   = "Equal pay",
                 "gendergender_female:att2att2_Depict men"    = "Depicts men",
                 "gendergender_female:att2att2_Depict women"  = "Depicts women")
stopifnot(all(interaction_test$term %in% names(term_labels)))

table_B.5 <- interaction_test %>%
  mutate(Appeal = unname(term_labels[term]),
         Type   = if_else(str_detect(term, "att1"), "Issue-based", "Identity-based"),
         out    = if_else(Outcome == label_outcomes("chosen_fobr"), "fobr", "trust"),
         Diff   = fmt_pp(estimate),
         SE     = fmt_pp(std.error),
         p      = fmt_p(p.value)) %>%
  select(Type, Appeal, out, Diff, SE, p) %>%
  pivot_wider(names_from = out, values_from = c(Diff, SE, p)) %>%
  arrange(match(Appeal, term_labels)) %>%
  select(Type, Appeal, Diff_fobr, SE_fobr, p_fobr, Diff_trust, SE_trust, p_trust) %>%
  mutate(Type = if_else(duplicated(Type), "", Type))
print(table_B.5)

ft_B.5 <- make_table(table_B.5,
                     caption = "Differences in Appeal Effects between Women and Men MPs",
                     labels  = list(Type = "Appeal type", Appeal = "Appeal",
                                    Diff_fobr = "Diff.", SE_fobr = "SE", p_fobr = "p",
                                    Diff_trust = "Diff.", SE_trust = "SE", p_trust = "p"),
                     note    = note_with_n(paste(
                       "Differences between the AMCE of each appeal for women MPs and for men MPs, in",
                       "percentage points (interaction terms from a linear probability model of the choice",
                       "on MP gender, both appeal attributes, and their interactions). Positive values: the",
                       "appeal raises evaluations of women MPs more. Standard errors clustered by respondent.",
                       "Exploratory analysis, not pre-registered."), women)) %>%
  add_header_row(values = c("", "Feeling represented", "Trustworthiness"), colwidths = c(2, 3, 3)) %>%
  fontsize(size = 10, part = "header") %>%
  align(i = 1, align = "center", part = "header") %>%
  hline_top(border = fp_border(width = 1), part = "header") %>%
  hline(i = 1, j = 3:5, border = fp_border(width = 0.75), part = "header") %>%
  hline(i = 1, j = 6:8, border = fp_border(width = 0.75), part = "header") %>%
  italic(i = 2, j = c("SE_fobr", "p_fobr", "SE_trust", "p_trust"), part = "header") %>%
  hline(i = 2, border = fp_border(color = "grey60", width = 0.5), part = "body")
write_tables("Table_B.5_Interaction_Gender_Appeal.docx", ft_B.5)

# Table B.6 --------------------------------------------------------------------
table_B.6 <- h12 %>%
  transmute(Hypothesis = c("H1", "H2"), Outcome,
            Diff = fmt_pp(estimate), SE = fmt_pp(std.error),
            CI = fmt_ci(100 * lower, 100 * upper, f = fmt_num, digits = 1),
            p = fmt_p(p))
print(table_B.6)

write_tables("Table_B.6_H1_H2_Test.docx",
             make_table(table_B.6,
                        caption = "Test of H1 and H2: Equal Pay versus Depicting Women for Men MPs",
                        labels  = list(Diff = "Diff.", CI = "95% CI"),
                        note    = note_with_n(paste(
                          "Difference between the AMCE of speaking about equal pay and the AMCE of being",
                          "shown with women voters, for men MPs only, in percentage points. Each AMCE is",
                          "measured against its own placebo. Both AMCEs come from one linear probability",
                          "model; standard errors clustered by respondent. Pre-registered as H3 and H4."), women)) %>%
               italic(j = c("SE", "p"), part = "header"))



# Does the topic (equal pay vs. affordable housing) matter more for women MPs? ----------------------------------------

topic_by_gender <- map_dfr(c("chosen_fobr", "chosen_trust"), function(o) {
  fit <- estimatr::lm_robust(as.formula(paste(o, "~ gender * (att1 + att2)")),
                             data = women, clusters = ResponseId)
  a <- "gendergender_female:att1att1_Women topic"
  b <- "gendergender_female:att1att1_General topic"
  V   <- vcov(fit)
  est <- unname(coef(fit)[a] - coef(fit)[b])
  se  <- sqrt(V[a, a] + V[b, b] - 2 * V[a, b])
  tibble(Outcome = label_outcomes(o),
         diff_pp = 100 * est, se_pp = 100 * se,
         lower = 100 * (est - 1.96 * se), upper = 100 * (est + 1.96 * se),
         p = 2 * pnorm(-abs(est / se)))
})

print(topic_by_gender)

# Figures ----------------------------------------------------------------------
fig_3.5 <- plot_effects(amce_gender, facet = "Outcome", order = order_gender,
                        xlab = xlab_amce, xlim = c(-0.02, 0.15)) + ggtitle("AMCE of MP gender")
save_fig(fig_3.5, file.path(plot_dir, "Figure_3.5_AMCE_Gender.png"), height = 5)

fig_3.6 <- plot_effects(filter(amce_women, feature == "att1"), facet = "Outcome", order = order_issue,
                        xlab = xlab_amce, xlim = c(-0.02, 0.25)) +
  ggtitle("AMCE of issue-based appeals by women MPs")
save_fig(fig_3.6, file.path(plot_dir, "Figure_3.6_AMCE_Issue_Women_MPs.png"), height = 5.5)

fig_3.7 <- plot_effects(filter(amce_men, feature == "att1"), facet = "Outcome", order = order_issue,
                        xlab = xlab_amce, xlim = c(-0.02, 0.25)) +
  ggtitle("AMCE of issue-based appeals by men MPs")
save_fig(fig_3.7, file.path(plot_dir, "Figure_3.7_AMCE_Issue_Men_MPs.png"), height = 5.5)

fig_3.8 <- plot_effects(filter(amce_women, feature == "att2"), facet = "Outcome", order = order_identity,
                        xlab = xlab_amce, xlim = c(-0.02, 0.25)) +
  ggtitle("AMCE of identity-based appeals by women MPs")
save_fig(fig_3.8, file.path(plot_dir, "Figure_3.8_AMCE_Identity_Women_MPs.png"), height = 5.5)

fig_3.9 <- plot_effects(filter(amce_men, feature == "att2"), facet = "Outcome", order = order_identity,
                        xlab = xlab_amce, xlim = c(-0.02, 0.25)) +
  ggtitle("AMCE of identity-based appeals by men MPs")
save_fig(fig_3.9, file.path(plot_dir, "Figure_3.9_AMCE_Identity_Men_MPs.png"), height = 5.5)

# Results for the text -----------------------------------------------------------
write_csv(bind_rows(amce_gender, amce_men), file.path(results_dir, "AMCE_main.csv"))
write_csv(amce_women,       file.path(results_dir, "AMCE_women_profiles.csv"))
write_csv(h12,              file.path(results_dir, "H1_H2_test.csv"))
write_csv(contrasts,        file.path(results_dir, "Contrasts_within_gender.csv"))
write_csv(interaction_test, file.path(results_dir, "Interaction_gender_appeal.csv"))
