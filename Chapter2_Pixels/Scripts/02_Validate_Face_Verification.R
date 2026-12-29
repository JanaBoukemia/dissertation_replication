# Validation of face verification and gender classification on 1,000
# hand-coded images; sets the verification thresholds.
# - Results/R_thresholds.csv
# - Tables/Table_2.2_Verification.docx
# - Tables/Table_2.3_Gender_Accuracy.docx
# - Plots/Figure_2.2_Validation_Outcome_by_Group.png

source(file.path("Scripts", "00_Setup.R"))

count_cols <- c("hybrid_female", "hybrid_male", "hybrid_total",
                "manual_num_female_faces", "manual_num_male_faces", "manual_total_faces")

validation <- read.csv2(file.path(input_dir, "Validation_Fairface.csv")) %>%
  mutate(verification_distance = as.numeric(gsub(",", ".", verification_distance)),
         manual_mp_present     = as.character(manual_mp_present),
         across(all_of(count_cols), ~ as.numeric(gsub(",", ".", .x))))

stopifnot(with(validation, all(is.na(manual_total_faces) |
                                 manual_num_female_faces + manual_num_male_faces == manual_total_faces)))

# Images without a manual count
validation %>%
  filter(is.na(manual_total_faces)) %>%
  count(validation_notes, sort = TRUE) %>%
  print()

# Thresholds for face verification -------------------------------------------------
# highest precision among thresholds that reach a recall of at least .80 (ties: higher recall).

calculate_metrics <- function(data, threshold) {
  data <- data %>%
    filter(!is.na(manual_mp_present), trimws(manual_mp_present) != "",
           !is.na(verification_distance)) %>%
    mutate(predicted = verification_distance <= threshold,
           present   = tolower(manual_mp_present) %in% c("true", "yes", "1"))
  tp <- sum(data$predicted & data$present)
  fp <- sum(data$predicted & !data$present)
  tn <- sum(!data$predicted & !data$present)
  fn <- sum(!data$predicted & data$present)
  precision <- if (tp + fp > 0) tp / (tp + fp) else 0
  recall    <- if (tp + fn > 0) tp / (tp + fn) else 0
  f1        <- if (precision + recall > 0) 2 * precision * recall / (precision + recall) else 0
  list(precision = precision, recall = recall, f1 = f1, tp = tp, fp = fp, tn = tn, fn = fn)
}

best_threshold <- function(data, min_recall = 0.80) {
  best <- list(threshold = 0, precision = 0, recall = 0)
  for (thresh in seq(0, 1, by = 0.01)) {
    m <- calculate_metrics(data, thresh)
    if (m$recall >= min_recall &&
        (m$precision > best$precision ||
         (m$precision == best$precision && m$recall > best$recall))) {
      best <- list(threshold = thresh, precision = m$precision, recall = m$recall)
    }
  }
  if (best$threshold == 0) stop("No threshold reaches a recall of ", min_recall)
  best$threshold
}

mp_groups <- list(
  "White women MPs"     = validation %>% filter(ethnicity_binary == "white",     tolower(gender_pol) == "f"),
  "White men MPs"       = validation %>% filter(ethnicity_binary == "white",     tolower(gender_pol) == "m"),
  "Non-white women MPs" = validation %>% filter(ethnicity_binary == "non-white", tolower(gender_pol) == "f"),
  "Non-white men MPs"   = validation %>% filter(ethnicity_binary == "non-white", tolower(gender_pol) == "m")
)

thresholds <- map_dbl(mp_groups, best_threshold)
metrics    <- map2(mp_groups, thresholds, calculate_metrics)
print(thresholds)

write.csv2(tibble(visible_minority = c("no", "no", "yes", "yes"),
                  gender_pol       = c("f", "m", "f", "m"),
                  threshold        = unname(thresholds)),
           file.path(results_dir, "R_thresholds.csv"), row.names = FALSE)


# Table 2.2 ----------------------------------------------------------------------

table_2.2 <- tibble(
  Group     = names(metrics),
  Precision = fmt_nz(map_dbl(metrics, "precision")),
  Recall    = fmt_nz(map_dbl(metrics, "recall")),
  F1        = fmt_nz(map_dbl(metrics, "f1")),
  Threshold = fmt_num(thresholds, 2),
  TP        = fmt_int(map_dbl(metrics, "tp")),
  FP        = fmt_int(map_dbl(metrics, "fp"))
)
print(table_2.2)

write_tables("Table_2.2_Verification.docx",
             make_table(table_2.2,
                        caption = "Validation of Face Verification: Performance Metrics by MP Group",
                        labels  = list(Group = "MP group", TP = "True positives",
                                       FP = "False positives")))

# Figure 2.2 -----------------------------------------------------------------------

perf_long <- imap_dfr(metrics, ~ tibble(group = .y, tp = .x$tp, fp = .x$fp, tn = .x$tn, fn = .x$fn)) %>%
  mutate(total = tp + fp + tn + fn,
         across(c(tp, fp, tn, fn), ~ .x / total * 100)) %>%
  select(-total) %>%
  pivot_longer(c(tp, tn, fn, fp), names_to = "outcome", values_to = "pct") %>%
  mutate(
    outcome = recode(outcome,
                     tp = "Correctly identified the MP",
                     tn = "Correctly skipped (MP not in photo)",
                     fn = "Missed the MP",
                     fp = "Mistook someone else for the MP"),
    outcome = factor(outcome, levels = c("Mistook someone else for the MP",
                                         "Correctly skipped (MP not in photo)",
                                         "Missed the MP",
                                         "Correctly identified the MP")),
    group = factor(group, levels = c("Non-white men MPs", "Non-white women MPs",
                                     "White men MPs", "White women MPs"))
  )

missed_labels  <- perf_long %>% filter(outcome == "Missed the MP") %>%
  mutate(txt = paste0("Missed: ", sprintf("%.1f", pct), "%"))
mistook_labels <- perf_long %>% filter(outcome == "Mistook someone else for the MP") %>%
  mutate(txt = paste0("Mistook: ", sprintf("%.1f", pct), "%"))

outcome_palette <- c("Correctly identified the MP"         = color_women,
                     "Correctly skipped (MP not in photo)" = color_men,
                     "Missed the MP"                       = "#D67676",
                     "Mistook someone else for the MP"     = "#8B2331")

figure_2.2 <- ggplot(perf_long, aes(x = group, y = pct, fill = outcome)) +
  geom_col(width = bar_width) +
  geom_text(aes(label = ifelse(outcome %in% c("Correctly identified the MP",
                                              "Correctly skipped (MP not in photo)"),
                               paste0(round(pct, 1), "%"), "")),
            position = position_stack(vjust = 0.5),
            color = "white", fontface = "bold", size = size_pct) +
  geom_text(data = missed_labels, aes(x = group, y = 103, label = txt),
            color = color_text, size = size_pct * 0.8, hjust = 0, inherit.aes = FALSE) +
  geom_text(data = mistook_labels, aes(x = group, y = 125, label = txt),
            color = color_text, size = size_pct * 0.8, hjust = 0, inherit.aes = FALSE) +
  scale_fill_manual(values = outcome_palette) +
  scale_y_continuous(expand = c(0, 0), breaks = seq(0, 100, 25),
                     labels = function(x) paste0(x, "%"), limits = c(0, 150)) +
  coord_flip() +
  labs(x = NULL, y = "Share of validation images", fill = NULL) +
  theme_pixels() +
  theme(legend.direction   = "vertical",
        panel.grid.major.x = element_line(color = "grey92"),
        panel.grid.major.y = element_blank(),
        axis.title.x       = element_text(size = size_axis_t, face = "plain", color = color_text,
                                          margin = margin(t = 8), hjust = 0.5 * (100 / 150))) +
  guides(fill = guide_legend(ncol = 2, byrow = TRUE, reverse = TRUE))

ggsave(file.path(plot_dir, "Figure_2.2_Validation_Outcome_by_Group.png"), figure_2.2,
       width = 12, height = 5.5, dpi = 600, bg = "white")


# Table 2.3 ----------------------------------------------------------------------

calc_accuracy <- function(data, pred_col, manual_col) {
  ok <- complete.cases(data[[pred_col]], data[[manual_col]])
  pred <- data[[pred_col]][ok]; manual <- data[[manual_col]][ok]
  tibble(N = length(pred), MAE = mean(abs(pred - manual)),
         Bias = mean(pred - manual), r = cor(pred, manual))
}

face_types <- list("Women's faces" = c("hybrid_female", "manual_num_female_faces"),
                   "Men's faces"   = c("hybrid_male",   "manual_num_male_faces"),
                   "Total faces"   = c("hybrid_total",  "manual_total_faces"))

accuracy_groups <- c(mp_groups[c("White women MPs", "Non-white women MPs",
                                 "White men MPs", "Non-white men MPs")],
                     list("Overall" = validation))

accuracy <- imap_dfr(accuracy_groups, function(data, g) {
  imap_dfr(face_types, function(cols, ft) {
    bind_cols(tibble(Group = g, Face_Type = ft), calc_accuracy(data, cols[1], cols[2]))
  })
})
print(accuracy)

note_2.3 <- as_paragraph(
  as_i("Note. "), as_i("N"),
  " = validation images with a manual count. Of the 1,000 validation images, 138 were ",
  "excluded: 70 showed no real person (e.g., graphics or posters), 54 were image macros, ",
  "and in 14 the faces could not be coded reliably (e.g., too blurred or too far away). ",
  "MAE = mean absolute error; bias = mean difference between algorithmic and manual counts ",
  "(negative values indicate undercounting); ", as_i("r"), " = Pearson correlation.")

write_tables("Table_2.3_Gender_Accuracy.docx",
             accuracy_table(accuracy,
                            caption = "Accuracy of Gender Classification (FairFace) by MP Group and Face Type",
                            note    = note_2.3))
