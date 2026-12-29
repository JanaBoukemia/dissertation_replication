# AMCEs by device (desktop vs. mobile)
# Figures B.18-B.20

source(file.path("Scripts", "00_Setup.R"))
women <- load_women()

dev <- women %>%
  filter(!is.na(mobile)) %>%
  mutate(Group = factor(if_else(mobile == 1, "Mobile", "Desktop"), levels = c("Desktop", "Mobile")))
print(dev %>% distinct(ResponseId, Group) %>% count(Group))

gender_dev <- by_group(dev, "gender")
att_dev    <- by_group(filter(dev, gender == "gender_male"), "att1 + att2")

# Differences in marginal means (Leeper et al. 2020): mobile minus desktop
diff_gender <- run_cj(dev, "gender", estimate = "mm_diff", by = ~Group)
diff_att    <- run_cj(filter(dev, gender == "gender_male"), "att1 + att2", estimate = "mm_diff", by = ~Group)
print(bind_rows(diff_gender, diff_att) %>% select(Outcome, feature, label, estimate, std.error, p))

plot_group <- function(df, order, xlim, title) {
  plot_effects(df, color = "Group", palette = subgroup_cols, facet = "Outcome",
               order = order, xlab = xlab_amce, xlim = xlim) + ggtitle(title)
}

save_fig(plot_group(gender_dev, order_gender, c(-0.05, 0.20), "AMCE of MP gender by device"),
         file.path(plot_dir, "Figure_B.18_AMCE_Gender_Device.png"), height = 5.5)
save_fig(plot_group(filter(att_dev, feature == "att1"), order_issue, c(-0.05, 0.30),
                    "AMCE of issue-based appeals by men MPs by device"),
         file.path(plot_dir, "Figure_B.19_AMCE_Issue_Men_MPs_Device.png"), height = 6)
save_fig(plot_group(filter(att_dev, feature == "att2"), order_identity, c(-0.05, 0.30),
                    "AMCE of identity-based appeals by men MPs by device"),
         file.path(plot_dir, "Figure_B.20_AMCE_Identity_Men_MPs_Device.png"), height = 6)

write_csv(bind_rows(gender_dev, att_dev), file.path(results_dir, "AMCE_device.csv"))
write_csv(bind_rows(diff_gender, diff_att), file.path(results_dir, "MM_diff_device.csv"))
