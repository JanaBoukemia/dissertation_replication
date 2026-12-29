# AMCEs by country (Switzerland, Germany, United Kingdom)
# Figures B.8-B.12

source(file.path("Scripts", "00_Setup.R"))
women <- load_women()

ctry <- women %>%
  mutate(Group = factor(recode(tolower(country), ch = "Switzerland", de = "Germany", uk = "United Kingdom"),
                        levels = c("Switzerland", "Germany", "United Kingdom"))) %>%
  filter(!is.na(Group))
print(ctry %>% distinct(ResponseId, Group) %>% count(Group))

gender_ctry    <- by_group(ctry, "gender")
att_women_ctry <- by_group(filter(ctry, gender == "gender_female"), "att1 + att2")
att_men_ctry   <- by_group(filter(ctry, gender == "gender_male"),   "att1 + att2")

# Differences in marginal means (Leeper et al. 2020): Germany and the United
# Kingdom, each minus Switzerland
diff_gender    <- run_cj(ctry, "gender", estimate = "mm_diff", by = ~Group)
diff_att_women <- run_cj(filter(ctry, gender == "gender_female"), "att1 + att2",
                         estimate = "mm_diff", by = ~Group) %>% mutate(MP = "Women MPs")
diff_att_men   <- run_cj(filter(ctry, gender == "gender_male"), "att1 + att2",
                         estimate = "mm_diff", by = ~Group) %>% mutate(MP = "Men MPs")
print(bind_rows(diff_gender, diff_att_women, diff_att_men) %>%
        select(any_of(c("Outcome", "MP", "feature", "label", "BY", "estimate", "std.error", "p"))))

plot_group <- function(df, order, xlim, title) {
  plot_effects(df, color = "Group", palette = country_cols, facet = "Outcome",
               order = order, xlab = xlab_amce, xlim = xlim) + ggtitle(title)
}

save_fig(plot_group(gender_ctry, order_gender, c(-0.02, 0.25), "AMCE of MP gender by country"),
         file.path(plot_dir, "Figure_B.8_AMCE_Gender_Country.png"), height = 5.5)
save_fig(plot_group(filter(att_women_ctry, feature == "att1"), order_issue, c(-0.02, 0.35),
                    "AMCE of issue-based appeals by women MPs by country"),
         file.path(plot_dir, "Figure_B.9_AMCE_Issue_Women_MPs_Country.png"), height = 6)
save_fig(plot_group(filter(att_men_ctry, feature == "att1"), order_issue, c(-0.02, 0.35),
                    "AMCE of issue-based appeals by men MPs by country"),
         file.path(plot_dir, "Figure_B.10_AMCE_Issue_Men_MPs_Country.png"), height = 6)
save_fig(plot_group(filter(att_women_ctry, feature == "att2"), order_identity, c(-0.02, 0.35),
                    "AMCE of identity-based appeals by women MPs by country"),
         file.path(plot_dir, "Figure_B.11_AMCE_Identity_Women_MPs_Country.png"), height = 6)
save_fig(plot_group(filter(att_men_ctry, feature == "att2"), order_identity, c(-0.02, 0.35),
                    "AMCE of identity-based appeals by men MPs by country"),
         file.path(plot_dir, "Figure_B.12_AMCE_Identity_Men_MPs_Country.png"), height = 6)

write_csv(bind_rows(gender_ctry, mutate(att_women_ctry, MP = "Women MPs"), mutate(att_men_ctry, MP = "Men MPs")),
          file.path(results_dir, "AMCE_country.csv"))
write_csv(bind_rows(diff_gender, diff_att_women, diff_att_men), file.path(results_dir, "MM_diff_country.csv"))
