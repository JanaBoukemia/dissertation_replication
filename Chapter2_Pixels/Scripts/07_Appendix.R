# Appendix tables of Chapter 2.

# - Tables/Table_A.1_DeepFace_Accuracy.docx
# - Tables/Table_A.2_Share_Bias.docx
# - Tables/Table_A.3_Own_Face_Misclassified.docx
# - Tables/Table_A.4_Dictionary_Validation.docx
# - Tables/Table_A.6_Age.docx
# - Tables/Table_A.7_Adoption_Gender_Age.docx
# - Tables/Table_A.8_Adoption_Party_Age.docx
# - Tables/Table_A.9_Gap_Tests.docx (Panels A and B)
# - Tables/Table_A.10_Sample_Restrictions.docx
# - Tables/Table_A.11_Party_Correlations.docx
# - Tables/Table_A.12_Interaction_Models.docx

# Result files (Outputs/Results)
# - R_DeepFace_share_bias.csv
# - R_Table_A.9_PanelB.csv

source(file.path("Scripts", "00_Setup.R"))
library(lubridate)
library(broom)

UK <- read.csv2(file.path(input_dir, "UK_Final_Fair.csv")) %>%
  mutate(gender_pol = std_gender(gender_pol))

# Congruence sample (as in 05_Build_Congruence_Sample.R)
UK_scatter <- UK %>%
  filter(!is.na(num_total_faces_without_pol), num_total_faces_without_pol > 0, total_pqs > 0) %>%
  mutate(prop_female_visual = num_female_faces_without_pol / num_total_faces_without_pol,
         prop_women_pq      = women_pqs / total_pqs,
         party_grouped      = group_party(party),
         party_commitment   = assign_party_commitment(party))

# MPs shown with at least one other person (as in Figures 2.5 and 2.8)
UK_visual <- UK %>%
  filter(!is.na(num_total_faces_without_pol), num_total_faces_without_pol > 0) %>%
  mutate(party_commitment = assign_party_commitment(party),
         share = num_female_faces_without_pol / num_total_faces_without_pol)

# All MPs with a known birth date (account adoption and posting)
UK_adopt <- UK %>%
  mutate(gender_pol       = tolower(gender_pol),
         age              = as.numeric(difftime(win_start, dmy(birthDate_pol), units = "days")) / 365.25,
         has_account      = !is.na(folder_files) & folder_files > 0,
         party_grouped    = group_party(party),
         gender_label     = factor(ifelse(gender_pol == "f", "Women MPs", "Men MPs"),
                                   levels = c("Women MPs", "Men MPs")),
         party_commitment = factor(assign_party_commitment(party),
                                   levels = c("High commitment", "Low commitment"))) %>%
  filter(!is.na(gender_pol), !is.na(age))


# Table A.1: DeepFace classifier ------------------------------------------------------------

prepare_validation <- function(file) {
  read.csv2(file.path(input_dir, file)) %>%
    mutate(across(c(num_female_faces, num_male_faces, num_total_faces_gender,
                    manual_num_female_faces, manual_num_male_faces, manual_total_faces),
                  ~ as.numeric(gsub(",", ".", .x))),
           ethnicity_binary = as.character(ethnicity_binary),
           gender_pol       = tolower(as.character(gender_pol)),
           is_image_macro   = grepl("image_macro", tolower(validation_notes)))
}
validation_deepface <- prepare_validation("Validation_Deepface.csv")
validation_fairface <- prepare_validation("Validation_Fairface.csv")

validation_groups <- function(data) {
  list("White women MPs"     = filter(data, ethnicity_binary == "white",     gender_pol == "f"),
       "Non-white women MPs" = filter(data, ethnicity_binary == "non-white", gender_pol == "f"),
       "White men MPs"       = filter(data, ethnicity_binary == "white",     gender_pol == "m"),
       "Non-white men MPs"   = filter(data, ethnicity_binary == "non-white", gender_pol == "m"),
       "Overall"             = data)
}

face_cols <- list("Women's faces" = c("num_female_faces",       "manual_num_female_faces"),
                  "Men's faces"   = c("num_male_faces",         "manual_num_male_faces"),
                  "Total faces"   = c("num_total_faces_gender", "manual_total_faces"))

accuracy_deepface <- imap_dfr(validation_groups(validation_deepface), function(data, g) {
  imap_dfr(face_cols, function(cols, ft) {
    ok <- complete.cases(data[[cols[1]]], data[[cols[2]]])
    pred <- data[[cols[1]]][ok]; manual <- data[[cols[2]]][ok]
    tibble(Group = g, Face_Type = ft, N = length(pred), MAE = mean(abs(pred - manual)),
           Bias = mean(pred - manual), r = cor(pred, manual))
  })
})
print(accuracy_deepface)

write_tables("Table_A.1_DeepFace_Accuracy.docx",
             accuracy_table(accuracy_deepface,
                            caption = "Validation Results of the DeepFace Classifier, Including Image Macros",
                            note = as_paragraph(as_i("Note. "), as_i("N"),
                                                " = validation images with a manual count. MAE = mean absolute error; ",
                                                "bias = mean difference between algorithmic and manual counts ",
                                                "(negative values indicate undercounting); ", as_i("r"),
                                                " = Pearson correlation.")))


# Table A.2: bias in the share of women per image (FairFace) ---------------------------------------

shares_fairface <- validation_fairface %>%
  mutate(hybrid_female = as.numeric(hybrid_female), hybrid_total = as.numeric(hybrid_total)) %>%
  filter(!is.na(hybrid_total), hybrid_total > 0, !is.na(manual_total_faces), manual_total_faces > 0) %>%
  mutate(bias = hybrid_female / hybrid_total - manual_num_female_faces / manual_total_faces)

share_row <- function(data, label) {
  tibble(Group = label, N = nrow(data), Mean_Bias = mean(data$bias), MAE = mean(abs(data$bias)))
}
table_A.2 <- bind_rows(
  imap_dfr(validation_groups(shares_fairface)[1:4], ~ share_row(.x, .y)),
  share_row(filter(shares_fairface, gender_pol == "f"), "Women MPs (overall)"),
  share_row(filter(shares_fairface, gender_pol == "m"), "Men MPs (overall)"))
print(table_A.2)

write_tables("Table_A.2_Share_Bias.docx",
             make_table(mutate(table_A.2, N = fmt_int(N), Mean_Bias = fmt_nz(Mean_Bias), MAE = fmt_nz(MAE)),
                        caption = "Validation of Gender Classification: Bias in the Share of Women Detected per Image (FairFace)",
                        labels  = list(Group = "MP group", Mean_Bias = "Mean bias (share)", MAE = "MAE (share)"),
                        note    = paste0("Mean bias = mean difference between the share of women detected by ",
                                         "FairFace and the manually coded share per image (negative values indicate ",
                                         "undercounting of women). MAE = mean absolute error. Excludes images in which ",
                                         "FairFace detected no face or no face was coded manually, since the share is ",
                                         "undefined there.")) %>%
               hline(i = 4, border = fp_border(color = "grey60", width = 0.5)))

# Same share bias with DeepFace (cited in the text of the appendix)
deepface_share_bias <- validation_deepface %>%
  filter(!is.na(num_total_faces_gender), num_total_faces_gender > 0,
         !is.na(manual_total_faces), manual_total_faces > 0) %>%
  mutate(bias = num_female_faces / num_total_faces_gender - manual_num_female_faces / manual_total_faces) %>%
  group_by(gender_pol) %>%
  summarise(N = n(), mean_bias_points = round(100 * mean(bias), 1), .groups = "drop")
print(deepface_share_bias)
write.csv2(deepface_share_bias, file.path(results_dir, "R_DeepFace_share_bias.csv"), row.names = FALSE)


# Table A.3: MPs whose own face was classified as the other gender -------------------------------------
# Same image selection and thresholds as 04_Build_MP_Dataset.R

own_face <- read.csv2(file.path(input_dir, "Images_Classified.csv")) %>%
  filter(User.Name != "imran_hussainofficial", image_exists == "True") %>%
  select(-any_of(c("gender_pol", "visible_minority"))) %>%
  mutate(f   = suppressWarnings(as.numeric(rf_female)),
         m   = suppressWarnings(as.numeric(rf_male)),
         tot = suppressWarnings(as.numeric(rf_total)),
         verification_distance = suppressWarnings(as.numeric(gsub(",", ".", verification_distance)))) %>%
  inner_join(UK %>% select(instagram_id_updated, gender_pol, visible_minority, firstName_pol, lastName_pol),
             by = c("User.Name" = "instagram_id_updated")) %>%
  add_thresholds() %>%
  filter(politician_verified_adjusted == TRUE, !is.na(tot)) %>%
  mutate(mislabelled = (gender_pol == "F" & f == 0 & m >= 1) | (gender_pol == "M" & m == 0 & f >= 1)) %>%
  group_by(User.Name, firstName_pol, lastName_pol, gender_pol) %>%
  summarise(recognized = n(), mislabelled = sum(mislabelled, na.rm = TRUE), .groups = "drop") %>%
  filter(mislabelled > 0) %>%
  arrange(desc(mislabelled))

cat("MPs affected:", nrow(own_face), "(women:", sum(own_face$gender_pol == "F"), ") | images:",
    sum(own_face$mislabelled), "\n")

listed <- own_face %>% filter(mislabelled >= 3)
small  <- own_face %>% filter(mislabelled < 3)

write_tables("Table_A.3_Own_Face_Misclassified.docx",
             make_table(transmute(listed, MP = paste(firstName_pol, lastName_pol),
                                  Recognized = fmt_int(recognized), Misclassified = fmt_int(mislabelled),
                                  Share = fmt_pct(100 * mislabelled / recognized)),
                        caption = "MPs Whose Own Face Was Classified as the Other Gender",
                        labels  = list(Recognized = "Times recognized",
                                       Misclassified = "Own face classified as other gender",
                                       Share = "Share of recognized images"),
                        note    = sprintf(paste0(
                          "Images in which face verification identified the MP but FairFace detected no face ",
                          "of the MP's gender and at least one face of the other gender. The table lists MPs ",
                          "with at least three such images. A further %d MPs have one or two such images ",
                          "(%d images in total). Counts are a lower bound."),
                          nrow(small), sum(small$mislabelled))))


# Table A.4: validation of the seeded dictionary -------------------------------------------------------

dict_val <- read.csv2(file.path(results_dir, "R_dictionary_validation.csv"))
table_A.4 <- tibble(
  Period    = c("Full period (10 May 2022 to 30 May 2024)", "2022-23 session", "2023-24 session"),
  Flagged   = fmt_int(dict_val$n_flagged),
  Unflagged = fmt_int(dict_val$n_unflagged),
  Precision = paste(fmt_nz(dict_val$precision), fmt_ci(dict_val$precision_lo, dict_val$precision_hi)),
  Recall    = paste(fmt_nz(dict_val$recall), fmt_ci(dict_val$recall_lo, dict_val$recall_hi)))
print(table_A.4)

write_tables("Table_A.4_Dictionary_Validation.docx",
             make_table(table_A.4,
                        caption = "Validation of the Seeded Dictionary on an Independent Random Sample",
                        labels  = list(Flagged = "Flagged (n)", Unflagged = "Not flagged (n)",
                                       Recall = "Estimated recall"),
                        note    = paste0(
                          "Random sample of 400 written parliamentary questions from the full period, stratified ",
                          "into questions the dictionary flagged as women-specific and questions it did not flag, ",
                          "and coded by hand without knowledge of the dictionary's decision. None of these questions ",
                          "was used to develop the dictionary. Precision is the share of flagged questions coded as ",
                          "women-specific. Estimated recall weights both strata by their size in the corpus. 95% ",
                          "Wilson confidence intervals in brackets.")))


# Table A.6: age by MP gender and party commitment ------------------------------------------------------

age_row <- function(data, group_var, label) {
  data <- filter(data, !is.na(.data[[group_var]]))
  tt   <- t.test(as.formula(paste("age ~", group_var)), data = data)
  agg  <- data %>% group_by(.data[[group_var]]) %>% summarise(n = n(), mean_age = mean(age), .groups = "drop")
  m    <- round(agg$mean_age, 1)
  tibble(Comparison = label,
         Group1     = sprintf("%s (%d)", fmt_num(m[1], 1), agg$n[1]),
         Group2     = sprintf("%s (%d)", fmt_num(m[2], 1), agg$n[2]),
         Difference = fmt_num(m[1] - m[2], 1),
         t          = fmt_num(unname(tt$statistic), 2),
         p          = fmt_p(tt$p.value))
}

table_A.6 <- bind_rows(age_row(UK_adopt, "gender_label",     "Women vs. men MPs"),
                       age_row(UK_adopt, "party_commitment", "High- vs. low-commitment parties"))
print(table_A.6)

write_tables("Table_A.6_Age.docx",
             make_table(table_A.6,
                        caption = "Average Age of MPs by Gender and Party Commitment",
                        labels  = list(Comparison = "", Group1 = "Group 1", Group2 = "Group 2",
                                       Difference = "Diff."),
                        note    = paste0(
                          "Mean age in years on 10 May 2022, number of MPs in parentheses. Group 1 is the ",
                          "first-named group (women MPs; high-commitment parties). Welch two-sample t-tests. ",
                          "Sample: all MPs who sat for the full observation window with a known birth date. ",
                          "Party commitment excludes Independents, Sinn Féin, and the Speaker.")) %>%
               italic(j = c("t", "p"), part = "header"))


# Regression tables (Tables A.7, A.8, A.12) ---------------------------------------------------------------

coef_column <- function(model, name) {
  tidy(model) %>%
    transmute(term, !!name := paste0(fmt_num(estimate), stars(p.value), "\n(", fmt_num(std.error), ")"))
}
fit_column <- function(model) {
  if (inherits(model, "glm")) {
    c(fmt_int(nobs(model)), fmt_nz(1 - model$deviance / model$null.deviance), "")
  } else {
    s <- summary(model)
    c(fmt_int(nobs(model)), fmt_nz(s$r.squared), fmt_nz(s$adj.r.squared))
  }
}
regression_table <- function(models, term_labels, fit_labels = c("N", "R²", "Adjusted R²")) {
  coefs <- reduce(imap(models, coef_column), full_join, by = "term") %>%
    mutate(term = recode(term, !!!term_labels))
  fits  <- as_tibble(c(list(term = fit_labels), map(models, fit_column)))
  list(table = bind_rows(coefs, fits) %>% mutate(across(everything(), ~ replace_na(.x, ""))) %>%
         rename(Term = term),
       n_coef = nrow(coefs))
}
regression_ft <- function(reg, caption, note) {
  make_table(reg$table, caption, note) %>%
    hline(i = reg$n_coef, border = fp_border(color = "grey60", width = 0.5))
}


# Table A.7: account adoption and posting by gender and age ---------------------------------------------

models_A.7 <- list("Model 1: Adoption"          = glm(has_account ~ gender_pol + age, data = UK_adopt, family = binomial),
                   "Model 2: Posting frequency" = lm(posts_per_week ~ gender_pol + age, data = filter(UK_adopt, has_account)))
walk(models_A.7, ~ print(summary(.x)))

reg_A.7 <- regression_table(models_A.7, c("gender_polm" = "MP gender (man)", "age" = "Age"),
                            c("N", "R² / Pseudo R²", "Adjusted R²"))
write_tables("Table_A.7_Adoption_Gender_Age.docx",
             regression_ft(reg_A.7, "Account Adoption and Posting Frequency by Gender and Age",
                           paste("Model 1 is a logistic regression (DV: has an accessible Instagram account);",
                                 "the reported statistic is McFadden's pseudo R². Model 2 is an OLS regression",
                                 "(DV: posts per week), estimated among MPs with accessible accounts. Standard errors",
                                 "in parentheses. Reference category: women MPs.", stars_note)))


# Table A.8: account adoption and posting by party and age ----------------------------------------------

models_A.8 <- list("Model 1: Adoption"          = glm(has_account ~ party_grouped + age, data = UK_adopt, family = binomial),
                   "Model 2: Posting frequency" = lm(posts_per_week ~ party_grouped + age, data = filter(UK_adopt, has_account)))
walk(models_A.8, ~ print(summary(.x)))

other_parties <- UK_adopt %>% filter(party_grouped == "Other") %>% count(party, sort = TRUE)
party_terms   <- c("party_groupedConservative" = "Conservative", "party_groupedLib Dem" = "Lib Dem",
                   "party_groupedSNP" = "SNP", "party_groupedOther" = "Other", "age" = "Age")

reg_A.8 <- regression_table(models_A.8, party_terms, c("N", "R² / Pseudo R²", "Adjusted R²"))
write_tables("Table_A.8_Adoption_Party_Age.docx",
             regression_ft(reg_A.8, "Account Adoption and Posting Frequency by Party and Age",
                           paste0("Model 1 is a logistic regression (DV: has an accessible Instagram account); ",
                                  "the reported statistic is McFadden's pseudo R². Model 2 is an OLS regression ",
                                  "(DV: posts per week), estimated among MPs with accessible accounts. Standard errors ",
                                  "in parentheses. Reference category: Labour MPs. Other: ",
                                  paste(other_parties$party, collapse = ", "), ". ", stars_note)))


# Table A.9: gender and party gaps ----------------------------------------------------------------------

# Panel A: MP means, Welch t-tests
gap_data <- list(
  vis_gender = UK_visual %>% filter(!is.na(gender_pol)) %>% mutate(grp = factor(gender_pol, levels = c("F", "M"))),
  vis_party  = UK_visual %>% filter(!is.na(party_commitment)) %>% mutate(grp = factor(party_commitment)),
  pq_gender  = UK %>% filter(total_pqs > 0, !is.na(gender_pol)) %>%
    mutate(share = women_pqs / total_pqs, grp = factor(gender_pol, levels = c("F", "M"))),
  pq_party   = UK %>% filter(total_pqs > 0) %>%
    mutate(party_commitment = assign_party_commitment(party), share = women_pqs / total_pqs) %>%
    filter(!is.na(party_commitment)) %>% mutate(grp = factor(party_commitment)))

welch_row <- function(data, label) {
  tt <- t.test(share ~ grp, data = data)
  m  <- round(100 * unname(tt$estimate), 1)
  tibble(Comparison = label, Group1 = fmt_pct(m[1]), Group2 = fmt_pct(m[2]),
         Gap = fmt_num(m[1] - m[2], 1), t = fmt_num(unname(tt$statistic), 2), p = fmt_p(tt$p.value),
         CI = fmt_ci(100 * tt$conf.int[1], 100 * tt$conf.int[2], fmt_num, 1))
}

panel_A <- bind_rows(
  tibble(Comparison = "Share of women shown"),
  welch_row(gap_data$vis_gender, "Women vs. men MPs"),
  welch_row(gap_data$vis_party,  "High- vs. low-commitment parties"),
  tibble(Comparison = "Women-specific PQ share"),
  welch_row(gap_data$pq_gender,  "Women vs. men MPs"),
  welch_row(gap_data$pq_party,   "High- vs. low-commitment parties")) %>%
  mutate(across(everything(), ~ replace_na(.x, "")))
print(panel_A)

ft_A.9a <- make_table(panel_A,
                      caption = paste("Significance Tests for Gender and Party Gaps in Visual and Substantive",
                                      "Representation of Women. Panel A: MP-Level Comparisons (Welch t-Tests)"),
                      labels  = list(Comparison = "", Group1 = "Group 1", Group2 = "Group 2", CI = "95% CI"),
                      note    = sprintf(paste0(
                        "Means of each MP's share. Gap in percentage points. Visual rows: MPs who appear with at ",
                        "least one other person in their images (n = %d; party comparison n = %d). PQ rows: MPs who ",
                        "submitted at least one PQ (n = %d; party comparison n = %d). Party comparisons exclude ",
                        "Independents, Sinn Féin, and the Speaker."),
                        nrow(gap_data$vis_gender), nrow(gap_data$vis_party),
                        nrow(gap_data$pq_gender), nrow(gap_data$pq_party))) %>%
  italic(i = c(1, 4), j = "Comparison") %>%
  italic(j = c("t", "p"), part = "header")

# Panel B: party gaps controlling for MP gender (OLS, each MP counts once)
m_vis <- lm(share ~ gender_pol + party_commitment, data = gap_data$vis_party)
m_pq  <- lm(share ~ gender_pol + party_commitment, data = gap_data$pq_party)

panel_B_column <- function(m) {
  cf <- summary(m)$coefficients
  list(b = c(paste0(fmt_num(cf[, "Estimate"]), " (", fmt_num(cf[, "Std. Error"]), ")"),
             fmt_int(nobs(m)), fmt_nz(summary(m)$r.squared)),
       p = c(fmt_p(cf[, "Pr(>|t|)"]), "", ""))
}
col_vis <- panel_B_column(m_vis); col_pq <- panel_B_column(m_pq)
panel_B <- tibble(Term  = c("Constant", "Men MPs (ref.: women MPs)", "Low-commitment party (ref.: high)",
                            "N", "R²"),
                  vis_b = col_vis$b, vis_p = col_vis$p, pq_b = col_pq$b, pq_p = col_pq$p)
print(panel_B)
write.csv2(panel_B, file.path(results_dir, "R_Table_A.9_PanelB.csv"), row.names = FALSE)

ft_A.9b <- make_table(panel_B,
                      caption = "Panel B: Party Gaps Controlling for MP Gender (OLS)",
                      labels  = list(Term = "", vis_b = "b (SE)", vis_p = "p", pq_b = "b (SE)", pq_p = "p"),
                      note    = sprintf(paste0(
                        "OLS regressions of each MP's share on MP gender and party commitment; each MP counts once. ",
                        "Shares range from 0 to 1. Visual model: MPs who appear with at least one other person in ",
                        "their images (n = %d). PQ model: MPs who submitted at least one PQ (n = %d). Both exclude ",
                        "Independents, Sinn Féin, and the Speaker."), nobs(m_vis), nobs(m_pq))) %>%
  add_header_row(values = c("", "Share of women shown", "Women-specific PQ share"), colwidths = c(1, 2, 2)) %>%
  align(align = "center", part = "header") %>%
  hline(i = 3, border = fp_border(color = "grey60", width = 0.5))

write_tables("Table_A.9_Gap_Tests.docx", ft_A.9a, ft_A.9b)


# Table A.10: congruence correlation under three sample restrictions -------------------------------------

robustness_row <- function(data, label) {
  ct <- cor.test(data$prop_female_visual, data$prop_women_pq)
  tibble(Sample = label, N = fmt_int(nrow(data)), r = fmt_nz(unname(ct$estimate)),
         CI = fmt_ci(ct$conf.int[1], ct$conf.int[2]), p = fmt_p(ct$p.value))
}
table_A.10 <- bind_rows(robustness_row(UK_scatter,                         "Full sample"),
                        robustness_row(filter(UK_scatter, total_pqs >= 10), "MPs with at least 10 PQs"),
                        robustness_row(filter(UK_scatter, total_pqs >= 30), "MPs with at least 30 PQs"))
print(table_A.10)

write_tables("Table_A.10_Sample_Restrictions.docx",
             make_table(table_A.10,
                        caption = "Congruence Correlations Across Three Sample Restrictions",
                        labels  = list(Sample = "Sample restriction", CI = "95% CI"),
                        note    = paste0("Pearson correlations between the proportion of women shown in an MP's ",
                                         "Instagram images and the proportion of women-specific PQs the MP submitted, ",
                                         "with 95% confidence intervals and two-sided p-values.")) %>%
               italic(j = c("N", "r", "p"), part = "header"))


# Table A.11: correlations within parties --------------------------------------------------------------

table_A.11 <- UK_scatter %>%
  group_by(Party = party_grouped) %>%
  group_modify(~ {
    if (nrow(.x) < 4) return(tibble(n = nrow(.x), r = "", CI = "", p = ""))
    ct <- cor.test(.x$prop_female_visual, .x$prop_women_pq)
    tibble(n = nrow(.x), r = fmt_nz(unname(ct$estimate)), CI = fmt_ci(ct$conf.int[1], ct$conf.int[2]),
           p = fmt_p(ct$p.value))
  }) %>%
  ungroup() %>%
  mutate(Party = as.character(Party), n = fmt_int(n))
print(table_A.11)

write_tables("Table_A.11_Party_Correlations.docx",
             make_table(table_A.11,
                        caption = "Party-Level Correlations Between Visual and Substantive Representation",
                        labels  = list(CI = "95% CI"),
                        note    = paste0("Pearson correlations within parties. Other: all parties except Labour, ",
                                         "Conservatives, Liberal Democrats, and SNP, including Independents.")) %>%
               italic(j = c("n", "r", "p"), part = "header"))


# Table A.12: nested models with interactions ------------------------------------------------------------

UK_models <- UK_scatter %>% mutate(gender_pol = tolower(gender_pol))
models_A.12 <- list(
  "Model 1" = lm(prop_women_pq ~ prop_female_visual,                              data = UK_models),
  "Model 2" = lm(prop_women_pq ~ prop_female_visual + gender_pol,                 data = UK_models),
  "Model 3" = lm(prop_women_pq ~ prop_female_visual + gender_pol + party_grouped, data = UK_models),
  "Model 4" = lm(prop_women_pq ~ prop_female_visual * party_grouped + gender_pol, data = UK_models),
  "Model 5" = lm(prop_women_pq ~ prop_female_visual * party_grouped * gender_pol, data = UK_models))
walk(models_A.12, ~ print(summary(.x)))

interaction_terms <- c(
  "prop_female_visual" = "Prop. women in images", "gender_polm" = "MP gender (man)",
  "party_groupedConservative" = "Conservative", "party_groupedLib Dem" = "Lib Dem",
  "party_groupedSNP" = "SNP", "party_groupedOther" = "Other",
  "prop_female_visual:party_groupedConservative" = "Visual × Conservative",
  "prop_female_visual:party_groupedLib Dem" = "Visual × Lib Dem",
  "prop_female_visual:party_groupedSNP" = "Visual × SNP",
  "prop_female_visual:party_groupedOther" = "Visual × Other",
  "prop_female_visual:gender_polm" = "Visual × Man",
  "party_groupedConservative:gender_polm" = "Conservative × Man",
  "party_groupedLib Dem:gender_polm" = "Lib Dem × Man",
  "party_groupedSNP:gender_polm" = "SNP × Man",
  "party_groupedOther:gender_polm" = "Other × Man",
  "prop_female_visual:party_groupedConservative:gender_polm" = "Visual × Conservative × Man",
  "prop_female_visual:party_groupedLib Dem:gender_polm" = "Visual × Lib Dem × Man",
  "prop_female_visual:party_groupedSNP:gender_polm" = "Visual × SNP × Man",
  "prop_female_visual:party_groupedOther:gender_polm" = "Visual × Other × Man")

write_tables("Table_A.12_Interaction_Models.docx",
             regression_ft(regression_table(models_A.12, interaction_terms),
                           "Nested OLS Models of Visual Representation, Party, and MP Gender",
                           paste("Standard errors in parentheses. Reference categories: Labour, women MPs.",
                                 "Other: all parties except Labour, Conservatives, Liberal Democrats, and SNP,",
                                 "including Independents.", stars_note)))
