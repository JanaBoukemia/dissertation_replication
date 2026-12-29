# AMCEs by respondent ideology: left (1-5) vs. right (7-11); the centre (6) is excluded
# Figures B.13-B.17

source(file.path("Scripts", "00_Setup.R"))
women <- load_women()

ideo <- women %>%
  filter(lr %in% c("left", "right")) %>%
  mutate(Group = factor(str_to_title(lr), levels = c("Left", "Right")))
print(ideo %>% distinct(ResponseId, Group) %>% count(Group))

gender_ideo    <- by_group(ideo, "gender")
att_women_ideo <- by_group(filter(ideo, gender == "gender_female"), "att1 + att2")
att_men_ideo   <- by_group(filter(ideo, gender == "gender_male"),   "att1 + att2")

# Differences in marginal means (Leeper et al. 2020): right minus left
diff_gender    <- run_cj(ideo, "gender", estimate = "mm_diff", by = ~Group)
diff_att_women <- run_cj(filter(ideo, gender == "gender_female"), "att1 + att2",
                         estimate = "mm_diff", by = ~Group) %>% mutate(MP = "Women MPs")
diff_att_men   <- run_cj(filter(ideo, gender == "gender_male"), "att1 + att2",
                         estimate = "mm_diff", by = ~Group) %>% mutate(MP = "Men MPs")
print(bind_rows(diff_gender, diff_att_women, diff_att_men) %>%
        select(Outcome, MP, feature, label, estimate, std.error, p))

plot_group <- function(df, order, xlim, title) {
  plot_effects(df, color = "Group", palette = subgroup_cols, facet = "Outcome",
               order = order, xlab = xlab_amce, xlim = xlim) + ggtitle(title)
}

save_fig(plot_group(gender_ideo, order_gender, c(-0.02, 0.25), "AMCE of MP gender by ideology"),
         file.path(plot_dir, "Figure_B.13_AMCE_Gender_Ideology.png"), height = 5.5)
save_fig(plot_group(filter(att_women_ideo, feature == "att1"), order_issue, c(-0.02, 0.35),
                    "AMCE of issue-based appeals by women MPs by ideology"),
         file.path(plot_dir, "Figure_B.14_AMCE_Issue_Women_MPs_Ideology.png"), height = 6)
save_fig(plot_group(filter(att_men_ideo, feature == "att1"), order_issue, c(-0.02, 0.35),
                    "AMCE of issue-based appeals by men MPs by ideology"),
         file.path(plot_dir, "Figure_B.15_AMCE_Issue_Men_MPs_Ideology.png"), height = 6)
save_fig(plot_group(filter(att_women_ideo, feature == "att2"), order_identity, c(-0.02, 0.35),
                    "AMCE of identity-based appeals by women MPs by ideology"),
         file.path(plot_dir, "Figure_B.16_AMCE_Identity_Women_MPs_Ideology.png"), height = 6)
save_fig(plot_group(filter(att_men_ideo, feature == "att2"), order_identity, c(-0.02, 0.35),
                    "AMCE of identity-based appeals by men MPs by ideology"),
         file.path(plot_dir, "Figure_B.17_AMCE_Identity_Men_MPs_Ideology.png"), height = 6)

write_csv(bind_rows(gender_ideo, mutate(att_women_ideo, MP = "Women MPs"), mutate(att_men_ideo, MP = "Men MPs")),
          file.path(results_dir, "AMCE_ideology.csv"))
write_csv(bind_rows(diff_gender, diff_att_women, diff_att_men), file.path(results_dir, "MM_diff_ideology.csv"))
