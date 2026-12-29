# Marginal means
# Table 3.3; Figures B.5-B.7

source(file.path("Scripts", "00_Setup.R"))
women <- load_women()
men_profiles <- women %>% filter(gender == "gender_male")

mm_gender <- run_cj(women, "gender", estimate = "mm", h0 = 0.5)
mm_men    <- run_cj(men_profiles, "att1 + att2", estimate = "mm", h0 = 0.5)
print(mm_gender %>% select(Outcome, label, estimate, std.error, lower, upper))
print(mm_men    %>% select(Outcome, feature, label, estimate, std.error, lower, upper))
stopifnot(all(abs(tapply(mm_gender$estimate, mm_gender$Outcome, sum) - 1) < 1e-9))

fig_B.5 <- plot_effects(mm_gender, facet = "Outcome", order = order_gender, ref_line = 0.5,
                        xlab = xlab_mm, xlim = c(0.35, 0.65), x_step = 0.05) +
  ggtitle("Marginal means of MP gender")
save_fig(fig_B.5, file.path(plot_dir, "Figure_B.5_MM_Gender.png"), height = 5)

fig_B.6 <- plot_effects(filter(mm_men, feature == "att1"), facet = "Outcome", order = order_issue,
                        ref_line = 0.5, xlab = xlab_mm, xlim = c(0.2, 0.7), x_step = 0.1) +
  ggtitle("Marginal means of issue-based appeals by men MPs")
save_fig(fig_B.6, file.path(plot_dir, "Figure_B.6_MM_Issue_Men_MPs.png"), height = 5.5)

fig_B.7 <- plot_effects(filter(mm_men, feature == "att2"), facet = "Outcome", order = order_identity,
                        ref_line = 0.5, xlab = xlab_mm, xlim = c(0.2, 0.7), x_step = 0.1) +
  ggtitle("Marginal means of identity-based appeals by men MPs")
save_fig(fig_B.7, file.path(plot_dir, "Figure_B.7_MM_Identity_Men_MPs.png"), height = 5.5)

write_csv(bind_rows(mm_gender, mm_men), file.path(results_dir, "MM_main.csv"))

# Table 3.3: share of profiles chosen (%) for each combination of MP gender and appeal
appeal_labels <- c("att1_No appeal"     = "No appeal (placebo)",
                   "att1_General topic" = "Affordable housing",
                   "att1_Women topic"   = "Equal pay",
                   "att2_No appeal"     = "No appeal (placebo)",
                   "att2_Depict men"    = "Depicts men",
                   "att2_Depict women"  = "Depicts women")

cell_mm <- function(feature) {
  women %>%
    pivot_longer(c(chosen_fobr, chosen_trust), names_to = "outcome", values_to = "chosen") %>%
    group_by(outcome, gender, level = as.character(.data[[feature]])) %>%
    summarise(mm = 100 * mean(chosen, na.rm = TRUE), .groups = "drop")
}

table_3.3 <- bind_rows(cell_mm("att1"), cell_mm("att2")) %>%
  mutate(Type = if_else(str_starts(level, "att1"), "Issue-based", "Identity-based"),
         Appeal = unname(appeal_labels[level]),
         col = paste(outcome, gender, sep = "_")) %>%
  select(Type, Appeal, level, col, mm) %>%
  pivot_wider(names_from = col, values_from = mm) %>%
  arrange(match(level, names(appeal_labels)))
print(table_3.3)
write_csv(table_3.3, file.path(results_dir, "Table_3.3_MM_gender_appeal.csv"))

# The Word table shows feeling represented (primary outcome); the note gives the
# largest difference to trustworthiness
max_diff <- max(abs(c(table_3.3$chosen_fobr_gender_male   - table_3.3$chosen_trust_gender_male,
                      table_3.3$chosen_fobr_gender_female - table_3.3$chosen_trust_gender_female)))

table_3.3_word <- table_3.3 %>%
  transmute(Type = if_else(duplicated(Type), "", Type), Appeal,
            Men   = fmt_num(chosen_fobr_gender_male, 1),
            Women = fmt_num(chosen_fobr_gender_female, 1))

write_tables("Table_3.3_MM_Gender_Appeal.docx",
             make_table(table_3.3_word,
                        caption = "Marginal Means by MP Gender and Visual Appeal",
                        labels  = list(Type = "Appeal type", Men = "Men MPs", Women = "Women MPs"),
                        note    = note_with_n(paste0(
                          "Share of profiles chosen (%) as the one respondents feel better represented by, ",
                          "for each combination of MP gender and appeal. 50% = chosen as often as not. The ",
                          "difference between a row and the “No appeal” row of the same block ",
                          "approximately corresponds to the AMCE in Figures 3.6–3.9. Results for ",
                          "trustworthiness differ by at most ", fmt_num(max_diff, 1), " percentage points."), women)) %>%
               hline(i = 3, border = fp_border(color = "grey60", width = 0.5), part = "body"))
