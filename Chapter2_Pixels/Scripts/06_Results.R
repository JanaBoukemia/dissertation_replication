# Results of Chapter 2: sample, descriptives, gaps, congruence.
# - Tables/Table_2.4_Sample_Description.docx
# - Tables/Table_2.5_Congruence_Groups.docx
# - Tables/Table_2.6_Profiles.docx
#
# - Figure/Figure_2.3_Instagram_Adoption_Gender.png
# - Figure/Figure_2.4_Instagram_Adoption_Party.png
# - Figure/Figure_2.5_Women_Shown_Gender.png
# - Figure/Figure_2.6_PQ_Submission_Gender.png
# - Figure/Figure_2.7_PQ_WomenSpecific_Gender.png
# - Figure/Figure_2.8_Women_Shown_Party.png
# - Figure/Figure_2.9_PQ_Submission_Party.png
# - Figure/Figure_2.10_PQ_WomenSpecific_Party.png
# - Figure/Figure_2.11_PQ_Scatter.png
# - Figure/Figure_2.12_PQ_Scatter_Gender.png
# - Figure/Figure_2.13_PQ_Scatter_Commitment.png
# - Figure/Figure_2.14_Congruence_Group_Composition.png
#
# - Results/R_correlations.csv, R_correlation_differences.csv, R_H1_models.csv,
# - Results/R_gap_tests_MP_level.csv, R_party_gap_models.csv, R_pooled_shares.csv,
# - Results/R_PQ_shares.csv, R_descriptives.csv, R_Table_2.4.csv, R_Table_2.5.csv,
# - Results/R_groups_by_gender.csv, R_named_MPs.csv, R_profile_candidates.csv

source(file.path("Scripts", "00_Setup.R"))
library(gridExtra)
library(grid)
library(cowplot)

UK <- read.csv2(file.path(input_dir, "UK_Final_Fair.csv")) %>%
  mutate(instagram_id_updated = na_if(trimws(instagram_id_updated), ""),
         gender_pol           = std_gender(gender_pol),
         party_commitment     = factor(assign_party_commitment(party, c("High", "Low")),
                                       levels = c("High", "Low")))

cat("Parties without a commitment code:\n")
print(count(filter(UK, is.na(party_commitment)), party))

n_weeks <- as.numeric(difftime(win_end, win_start, units = "weeks"))

color_high_commitment <- "#2C6E6A"
color_low_commitment  <- "#A8CEC9"
commitment_fill  <- c("High" = color_high_commitment, "Low" = color_low_commitment)
label_col_gender    <- c("Women" = "white", "Men" = "white")
label_col_gender_mp <- c("Women MPs" = "white", "Men MPs" = "white")
label_col_commit    <- c("High" = "white", "Low" = "white")
point_stroke     <- 0.3
size_title_panel <- 13

# Table 2.4 -----------------------------------------------------------------------------
# The rows on Instagram are mutually exclusive: account = accessible posts +
# no posts + deleted or private without images.

UK <- UK %>%
  mutate(has_profile = !is.na(instagram_id_updated) | !is.na(na_if(trimws(instagram_id_old), "")),
         deleted     = id_changed_after_election %in% c("deleted", "private"),
         has_images  = !is.na(folder_files) & folder_files > 0,
         posts_per_week = csv_rows / n_weeks)

accessible_posts  <- UK %>% filter(has_profile, has_images)
no_posts          <- UK %>% filter(has_profile, !deleted, !has_images)
deleted_no_images <- UK %>% filter(has_profile, deleted, !has_images)
with_faces        <- accessible_posts %>% filter(!is.na(num_total_faces_gender), num_total_faces_gender > 0)
with_pq           <- UK %>% filter(total_pqs > 0)
both_measures     <- accessible_posts %>%
  filter(!is.na(num_total_faces_without_pol), num_total_faces_without_pol > 0, total_pqs > 0)

stopifnot(sum(UK$has_profile) == nrow(accessible_posts) + nrow(no_posts) + nrow(deleted_no_images),
          sum(!UK$has_profile & UK$has_images) == 0)

gender_split <- function(df, label) {
  total <- nrow(df)
  women <- sum(df$gender_pol == "F", na.rm = TRUE)
  men   <- sum(df$gender_pol == "M", na.rm = TRUE)
  tibble(Sample = label, Total = fmt_int(total),
         Women  = sprintf("%s (%s)", fmt_int(women), fmt_pct(100 * women / total)),
         Men    = sprintf("%s (%s)", fmt_int(men),   fmt_pct(100 * men / total)))
}

posts_by_gender <- accessible_posts %>% group_by(gender_pol) %>% summarise(posts = sum(csv_rows, na.rm = TRUE))
posts_w <- posts_by_gender$posts[posts_by_gender$gender_pol == "F"]
posts_m <- posts_by_gender$posts[posts_by_gender$gender_pol == "M"]
posts_all <- posts_w + posts_m

table_2.4 <- bind_rows(
  gender_split(UK,                "MPs in Parliament (full period)"),
  gender_split(filter(UK, has_profile), "MPs with an Instagram account"),
  gender_split(accessible_posts,  "– with accessible posts"),
  gender_split(no_posts,          "– no posts in the analyzed period"),
  gender_split(deleted_no_images, "– deleted or set to private, no images collected"),
  gender_split(with_faces,        "MPs recognized in at least one of their images"),
  tibble(Sample = "Total posts", Total = fmt_int(posts_all),
         Women  = sprintf("%s (%s)", fmt_int(posts_w), fmt_pct(100 * posts_w / posts_all)),
         Men    = sprintf("%s (%s)", fmt_int(posts_m), fmt_pct(100 * posts_m / posts_all))),
  gender_split(with_pq,           "MPs who submitted at least one PQ"),
  gender_split(both_measures,     "MPs with both measures available")
)
print(table_2.4)

# MPs recognized only when alone in their images (named in the note to Table 2.4)
print(accessible_posts %>%
        filter(num_total_faces_gender > 0,
               is.na(num_total_faces_without_pol) | num_total_faces_without_pol == 0) %>%
        select(firstName_pol, lastName_pol))

write_tables("Table_2.4_Sample_Description.docx",
             make_table(table_2.4,
                        caption = "Sample Description: Parliament, Visual, and Substantive Representation",
                        labels  = list(Women = "Women MPs", Men = "Men MPs")))


# Figure 2.3: Instagram use by MP gender ---------------------------------------------------

posting_stats <- accessible_posts %>%
  group_by(gender_pol) %>%
  summarise(avg_posts_per_mp   = mean(csv_rows, na.rm = TRUE),
            avg_posts_per_week = mean(csv_rows / n_weeks, na.rm = TRUE), .groups = "drop")
print(posting_stats)

adoption_stats <- UK %>%
  group_by(gender_pol) %>%
  summarise(pct_with_accessible = 100 * mean(has_images), .groups = "drop")
print(adoption_stats)

pct_women_parliament <- 100 * mean(UK$gender_pol == "F", na.rm = TRUE)
pct_women_posts      <- 100 * posts_w / posts_all

gender_value <- function(df, col) c(df[[col]][df$gender_pol == "F"], df[[col]][df$gender_pol == "M"])

bar_panel <- function(data, x, y, fill, fill_values, label_fmt, y_max, y_breaks, title, y_title,
                      label_colors) {
  ggplot(data, aes(x = {{ x }}, y = {{ y }}, fill = {{ fill }})) +
    geom_bar(stat = "identity", width = bar_width) +
    geom_text(aes(label = sprintf(label_fmt, {{ y }}), color = {{ fill }}),
              position = position_stack(vjust = 0.5), size = size_pct, fontface = "bold") +
    scale_fill_manual(values = fill_values, guide = "none") +
    scale_color_manual(values = label_colors, guide = "none") +
    scale_y_continuous(limits = c(0, y_max), breaks = y_breaks) +
    labs(title = title, x = NULL, y = y_title) +
    theme_pixels() +
    theme(plot.title = element_text(size = size_title_panel))
}

representation_data <- tibble(
  Type       = factor(rep(c("MPs in Parliament", "Posts on Instagram"), each = 2),
                      levels = c("MPs in Parliament", "Posts on Instagram")),
  Gender     = factor(rep(c("Women", "Men"), 2), levels = c("Men", "Women")),
  Percentage = c(pct_women_parliament, 100 - pct_women_parliament,
                 pct_women_posts, 100 - pct_women_posts))

p1 <- bar_panel(representation_data, Type, Percentage, Gender, gender_fill_short, "%.1f%%",
                100, seq(0, 100, 25), "Representation: Parliament vs Instagram", "Percentage (%)",
                label_col_gender)
gender_levels <- factor(c("Women", "Men"), levels = c("Women", "Men"))
p2 <- bar_panel(tibble(Gender = gender_levels, Percentage = gender_value(adoption_stats, "pct_with_accessible")),
                Gender, Percentage, Gender, gender_fill_short, "%.1f%%", 100, seq(0, 100, 25),
                "Accessible Posts among All MPs", "% with Accessible Posts", label_col_gender)
p3 <- bar_panel(tibble(Gender = gender_levels, Avg_Posts = gender_value(posting_stats, "avg_posts_per_mp")),
                Gender, Avg_Posts, Gender, gender_fill_short, "%.1f", 250, seq(0, 250, 50),
                "Average Posts among MPs with Accessible Posts", "Total Posts per MP", label_col_gender)
p4 <- bar_panel(tibble(Gender = gender_levels, Per_Week = gender_value(posting_stats, "avg_posts_per_week")),
                Gender, Per_Week, Gender, gender_fill_short, "%.1f", 3, seq(0, 3, 1),
                "Average Weekly Posts among MPs with Accessible Posts", "Posts per Week", label_col_gender)

shared_legend <- get_legend(
  ggplot(tibble(Gender = gender_levels), aes(x = Gender, fill = Gender)) + geom_bar() +
    scale_fill_manual(name = "Gender", values = gender_fill_short) + theme_pixels())

figure_2.3 <- arrangeGrob(
  textGrob("Instagram Adoption and Posting Behavior by MP Gender",
           gp = gpar(fontface = "bold", fontsize = size_title)),
  arrangeGrob(p1, p2, p3, p4, ncol = 2),
  shared_legend, ncol = 1, heights = c(0.07, 0.85, 0.08))
ggsave(file.path(plot_dir, "Figure_2.3_Instagram_Adoption_Gender.png"), figure_2.3,
       width = 12, height = 10, dpi = 300)


# Figure 2.4: Instagram use by party commitment ------------------------------------------------

UK_party <- UK %>% filter(!is.na(party_commitment))
cat("Figure 2.4 sample:", nrow(UK_party), "MPs\n")

commit_value <- function(df, col) c(df[[col]][df$party_commitment == "High"], df[[col]][df$party_commitment == "Low"])

posts_high <- sum(UK_party$csv_rows[UK_party$party_commitment == "High" & UK_party$has_images], na.rm = TRUE)
posts_low  <- sum(UK_party$csv_rows[UK_party$party_commitment == "Low"  & UK_party$has_images], na.rm = TRUE)
pct_high_parliament <- 100 * mean(UK_party$party_commitment == "High")
pct_high_posts      <- 100 * posts_high / (posts_high + posts_low)

adoption_party <- UK_party %>% group_by(party_commitment) %>%
  summarise(pct_with_accessible = 100 * mean(has_images), .groups = "drop")
posting_party  <- UK_party %>% filter(has_images) %>% group_by(party_commitment) %>%
  summarise(avg_posts_per_mp = mean(csv_rows, na.rm = TRUE),
            avg_posts_per_week = mean(posts_per_week, na.rm = TRUE), .groups = "drop")
print(adoption_party); print(posting_party)

commit_levels <- factor(c("High", "Low"), levels = c("High", "Low"))
representation_party <- tibble(
  Type       = factor(rep(c("MPs in Parliament", "Posts on Instagram"), each = 2),
                      levels = c("MPs in Parliament", "Posts on Instagram")),
  Commitment = factor(rep(c("High", "Low"), 2), levels = c("Low", "High")),
  Percentage = c(pct_high_parliament, 100 - pct_high_parliament,
                 pct_high_posts, 100 - pct_high_posts))

p1_party <- bar_panel(representation_party, Type, Percentage, Commitment, commitment_fill, "%.1f%%",
                      100, seq(0, 100, 25), "Representation: Parliament vs Instagram", "Percentage (%)",
                      label_col_commit)
p2_party <- bar_panel(tibble(Commitment = commit_levels, Percentage = commit_value(adoption_party, "pct_with_accessible")),
                      Commitment, Percentage, Commitment, commitment_fill, "%.1f%%", 100, seq(0, 100, 25),
                      "Accessible Posts among All MPs", "% with Accessible Posts", label_col_commit)
p3_party <- bar_panel(tibble(Commitment = commit_levels, Avg_Posts = commit_value(posting_party, "avg_posts_per_mp")),
                      Commitment, Avg_Posts, Commitment, commitment_fill, "%.1f", 250, seq(0, 250, 50),
                      "Average Posts among MPs with Accessible Posts", "Total Posts per MP", label_col_commit)
p4_party <- bar_panel(tibble(Commitment = commit_levels, Per_Week = commit_value(posting_party, "avg_posts_per_week")),
                      Commitment, Per_Week, Commitment, commitment_fill, "%.1f", 3, seq(0, 3, 1),
                      "Average Weekly Posts among MPs with Accessible Posts", "Posts per Week", label_col_commit)

shared_legend_party <- get_legend(
  ggplot(tibble(Commitment = commit_levels), aes(x = Commitment, fill = Commitment)) + geom_bar() +
    scale_fill_manual(name = "Commitment", values = commitment_fill,
                      labels = c("High-commitment parties", "Low-commitment parties")) +
    theme_pixels())

figure_2.4 <- arrangeGrob(
  textGrob("Instagram Adoption and Posting Behavior by Party Commitment to Gender Equality",
           gp = gpar(fontface = "bold", fontsize = size_title)),
  arrangeGrob(p1_party, p2_party, p3_party, p4_party, ncol = 2),
  shared_legend_party, ncol = 1, heights = c(0.07, 0.85, 0.08))
ggsave(file.path(plot_dir, "Figure_2.4_Instagram_Adoption_Party.png"), figure_2.4,
       width = 12, height = 10, dpi = 300)


# Figures 2.5 and 2.8: share of women shown (MP means) ------------------------------------------

visual_mp <- accessible_posts %>%
  filter(!is.na(num_total_faces_without_pol), num_total_faces_without_pol > 0) %>%
  mutate(prop_female_visual = num_female_faces_without_pol / num_total_faces_without_pol)
visual_mp_party <- visual_mp %>% filter(!is.na(party_commitment))
cat("Figure 2.5 sample:", nrow(visual_mp), "MPs | Figure 2.8 sample:", nrow(visual_mp_party), "MPs\n")

faces_shown <- function(data, by) {
  data %>%
    group_by({{ by }}) %>%
    summarise(n_mps              = n(),
              pct_female_faces   = 100 * mean(prop_female_visual),
              total_female_faces = sum(num_female_faces_without_pol),
              total_faces        = sum(num_total_faces_without_pol),
              .groups = "drop") %>%
    mutate(pooled_pct = 100 * total_female_faces / total_faces)
}
faces_gender <- faces_shown(visual_mp, gender_pol)
faces_party  <- faces_shown(visual_mp_party, party_commitment)
print(faces_gender); print(faces_party)

faces_figure <- function(groups, women_pct, title) {
  plot_data <- tibble(Group      = factor(rep(groups, each = 2), levels = groups),
                      Face_Type  = factor(rep(c("Women's Faces", "Men's Faces"), 2),
                                          levels = c("Men's Faces", "Women's Faces")),
                      Percentage = as.vector(rbind(women_pct, 100 - women_pct)))
  ggplot(plot_data, aes(x = Group, y = Percentage, fill = Face_Type)) +
    geom_bar(stat = "identity", position = "stack", width = bar_width) +
    geom_text(aes(label = sprintf("%.1f%%", Percentage)), position = position_stack(vjust = 0.5),
              size = size_pct, color = "white", fontface = "bold") +
    scale_fill_manual(name = "Face Type", values = face_fill, breaks = c("Men's Faces", "Women's Faces")) +
    scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25)) +
    labs(title = title, x = NULL, y = "Percentage (%)") +
    theme_pixels()
}

ggsave(file.path(plot_dir, "Figure_2.5_Women_Shown_Gender.png"),
       faces_figure(c("Women MPs", "Men MPs"), gender_value(faces_gender, "pct_female_faces"),
                    "Proportion of Women Shown in Instagram Images by MP Gender"),
       width = 10, height = 8, dpi = 300)
ggsave(file.path(plot_dir, "Figure_2.8_Women_Shown_Party.png"),
       faces_figure(c("High", "Low"), commit_value(faces_party, "pct_female_faces"),
                    "Proportion of Women Shown in Instagram Images by Party Commitment"),
       width = 10, height = 8, dpi = 300)


# Figures 2.6 and 2.9: share of MPs who submitted at least one PQ ------------------------------------

participation <- function(data, by) {
  data %>% group_by({{ by }}) %>%
    summarise(n_mps = n(), n_with_pqs = sum(total_pqs > 0), .groups = "drop") %>%
    mutate(pct_with_pqs = 100 * n_with_pqs / n_mps)
}
pq_part_gender <- participation(filter(UK, !is.na(gender_pol)), gender_pol)
pq_part_party  <- participation(UK_party, party_commitment)
print(pq_part_gender); print(prop.test(pq_part_gender$n_with_pqs, pq_part_gender$n_mps))
print(pq_part_party);  print(prop.test(pq_part_party$n_with_pqs, pq_part_party$n_mps))

participation_figure <- function(groups, pct, fill_values, label_colors, title) {
  ggplot(tibble(Group = factor(groups, levels = groups), pct = pct),
         aes(x = Group, y = pct, fill = Group)) +
    geom_bar(stat = "identity", width = bar_width) +
    geom_text(aes(label = sprintf("%.1f%%", pct), color = Group),
              position = position_stack(vjust = 0.5), size = size_pct, fontface = "bold") +
    scale_fill_manual(values = fill_values, guide = "none") +
    scale_color_manual(values = label_colors, guide = "none") +
    scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
    labs(title = title, x = NULL, y = "Percentage (%)") +
    theme_pixels()
}

ggsave(file.path(plot_dir, "Figure_2.6_PQ_Submission_Gender.png"),
       participation_figure(c("Women MPs", "Men MPs"), gender_value(pq_part_gender, "pct_with_pqs"),
                            gender_fill_mp, label_col_gender_mp,
                            "Submission of at Least One Parliamentary Question by MP Gender"),
       width = 10, height = 8, dpi = 300)
ggsave(file.path(plot_dir, "Figure_2.9_PQ_Submission_Party.png"),
       participation_figure(c("High", "Low"), commit_value(pq_part_party, "pct_with_pqs"),
                            commitment_fill, label_col_commit,
                            "Submission of at Least One Parliamentary Question by Party Commitment"),
       width = 10, height = 8, dpi = 300)


# Figures 2.7 and 2.10: share of women-specific PQs (MP means) -----------------------------------------

UK_pq       <- UK %>% filter(total_pqs > 0) %>% mutate(prop_women_pq = women_pqs / total_pqs)
UK_pq_party <- UK_pq %>% filter(!is.na(party_commitment))

pq_share <- function(data, by) {
  data %>% group_by({{ by }}) %>%
    summarise(n_mps = n(), pct_women_pqs = 100 * mean(prop_women_pq),
              pooled_pct = 100 * sum(women_pqs) / sum(total_pqs), .groups = "drop")
}
pq_share_gender <- pq_share(UK_pq, gender_pol)
pq_share_party  <- pq_share(UK_pq_party, party_commitment)
print(pq_share_gender); print(pq_share_party)

pq_figure <- function(groups, women_pct, title) {
  plot_data <- tibble(Group      = factor(rep(groups, 2), levels = groups),
                      category   = factor(rep(c("Women-Specific", "Other PQs"), each = 2),
                                          levels = c("Other PQs", "Women-Specific")),
                      percentage = c(women_pct, 100 - women_pct))
  ggplot(plot_data, aes(x = Group, y = percentage, fill = category)) +
    geom_bar(stat = "identity", width = bar_width) +
    geom_text(aes(label = sprintf("%.1f%%", percentage)), position = position_stack(vjust = 0.5),
              size = size_pct, fontface = "bold", color = "white") +
    scale_fill_manual(values = pq_fill) +
    scale_y_continuous(limits = c(0, 100)) +
    labs(title = title, x = NULL, y = "Percentage (%)", fill = "PQ Type") +
    theme_pixels()
}

ggsave(file.path(plot_dir, "Figure_2.7_PQ_WomenSpecific_Gender.png"),
       pq_figure(c("Women MPs", "Men MPs"), gender_value(pq_share_gender, "pct_women_pqs"),
                 "Submitted Women-Specific PQs by MP Gender"),
       width = 10, height = 8, dpi = 300)
ggsave(file.path(plot_dir, "Figure_2.10_PQ_WomenSpecific_Party.png"),
       pq_figure(c("High", "Low"), commit_value(pq_share_party, "pct_women_pqs"),
                 "Submitted Women-Specific PQs by Party Commitment"),
       width = 10, height = 8, dpi = 300)


# Gap tests (H2a, H3a), each MP counts once ------------------------------------------------------------

tt_vis_gender <- t.test(prop_female_visual ~ gender_pol, data = visual_mp)
tt_vis_party  <- t.test(prop_female_visual ~ party_commitment, data = visual_mp_party)
tt_pq_gender  <- t.test(prop_women_pq ~ gender_pol, data = UK_pq)
tt_pq_party   <- t.test(prop_women_pq ~ party_commitment, data = UK_pq_party)

gap_tests <- tibble(
  Comparison = c("Visual: women vs. men MPs", "Visual: high vs. low commitment",
                 "Substantive: women vs. men MPs", "Substantive: high vs. low commitment"),
  mean_1 = 100 * c(tt_vis_gender$estimate[1], tt_vis_party$estimate[1],
                   tt_pq_gender$estimate[1],  tt_pq_party$estimate[1]),
  mean_2 = 100 * c(tt_vis_gender$estimate[2], tt_vis_party$estimate[2],
                   tt_pq_gender$estimate[2],  tt_pq_party$estimate[2]),
  n_1 = c(sum(visual_mp$gender_pol == "F"), sum(visual_mp_party$party_commitment == "High"),
          sum(UK_pq$gender_pol == "F"),     sum(UK_pq_party$party_commitment == "High")),
  n_2 = c(sum(visual_mp$gender_pol == "M"), sum(visual_mp_party$party_commitment == "Low"),
          sum(UK_pq$gender_pol == "M"),     sum(UK_pq_party$party_commitment == "Low")),
  t  = c(tt_vis_gender$statistic, tt_vis_party$statistic, tt_pq_gender$statistic, tt_pq_party$statistic),
  df = c(tt_vis_gender$parameter, tt_vis_party$parameter, tt_pq_gender$parameter, tt_pq_party$parameter),
  p  = c(tt_vis_gender$p.value, tt_vis_party$p.value, tt_pq_gender$p.value, tt_pq_party$p.value))
print(gap_tests)

# Party gaps controlling for MP gender (Section 2.4.3)
m_vis_party <- lm(prop_female_visual ~ gender_pol + party_commitment, data = visual_mp_party)
m_pq_party  <- lm(prop_women_pq ~ gender_pol + party_commitment, data = UK_pq_party)
party_gap_models <- bind_rows(
  broom::tidy(m_vis_party) %>% mutate(model = "Visual share ~ gender + party commitment", n = nobs(m_vis_party)),
  broom::tidy(m_pq_party)  %>% mutate(model = "Women-specific PQ share ~ gender + party commitment", n = nobs(m_pq_party)))
print(party_gap_models)


# Congruence sample (H1, H2b, H3b) -----------------------------------------------------------------------

UK_scatter <- UK %>%
  filter(!is.na(num_total_faces_without_pol), num_total_faces_without_pol > 0, total_pqs > 0) %>%
  mutate(prop_female_visual = num_female_faces_without_pol / num_total_faces_without_pol,
         prop_women_pq      = women_pqs / total_pqs,
         gender_label       = factor(ifelse(gender_pol == "F", "Women MPs", "Men MPs"),
                                     levels = c("Women MPs", "Men MPs")),
         group              = congruence_groups(prop_female_visual, prop_women_pq))

n_scatter     <- nrow(UK_scatter)
visual_median <- median(UK_scatter$prop_female_visual)
pq_median     <- median(UK_scatter$prop_women_pq)

cor_row <- function(data, label) {
  ct <- cor.test(data$prop_female_visual, data$prop_women_pq)
  tibble(Sample = label, n = nrow(data), r = unname(ct$estimate),
         ci_low = ct$conf.int[1], ci_high = ct$conf.int[2], p = ct$p.value)
}
cor_table <- bind_rows(
  cor_row(UK_scatter,                                     "All MPs"),
  cor_row(filter(UK_scatter, gender_pol == "F"),          "Women MPs"),
  cor_row(filter(UK_scatter, gender_pol == "M"),          "Men MPs"),
  cor_row(filter(UK_scatter, party_commitment == "High"), "High-commitment parties"),
  cor_row(filter(UK_scatter, party_commitment == "Low"),  "Low-commitment parties"),
  cor_row(filter(UK_scatter, total_pqs >= 10),            "MPs with at least 10 PQs"),
  cor_row(filter(UK_scatter, total_pqs >= 30),            "MPs with at least 30 PQs"))
print(cor_table)

# Difference between two correlations (Fisher's z)
fisher_p <- function(r1, n1, r2, n2) 2 * pnorm(-abs((atanh(r1) - atanh(r2)) / sqrt(1 / (n1 - 3) + 1 / (n2 - 3))))
cor_differences <- tibble(
  Comparison = c("H2b: women vs. men MPs", "H3b: high vs. low commitment"),
  p = c(fisher_p(cor_table$r[2], cor_table$n[2], cor_table$r[3], cor_table$n[3]),
        fisher_p(cor_table$r[4], cor_table$n[4], cor_table$r[5], cor_table$n[5])))
print(cor_differences)

# H1 controlling for MP gender and party commitment
m_h1_gender    <- lm(prop_women_pq ~ prop_female_visual + gender_pol, data = UK_scatter)
m_h1_gender_30 <- lm(prop_women_pq ~ prop_female_visual + gender_pol, data = filter(UK_scatter, total_pqs >= 30))
m_h1_party     <- lm(prop_women_pq ~ prop_female_visual + gender_pol + party_commitment,
                     data = filter(UK_scatter, !is.na(party_commitment)))
h1_models <- bind_rows(
  broom::tidy(m_h1_gender)    %>% mutate(model = "Full sample, + gender"),
  broom::tidy(m_h1_gender_30) %>% mutate(model = ">= 30 PQs, + gender"),
  broom::tidy(m_h1_party)     %>% mutate(model = "Full sample, + gender + party commitment"))
print(h1_models)

descriptives <- tibble(
  Measure = c("Visual share: mean", "Visual share: median", "Visual share: 90th percentile",
              "PQ share: mean", "PQ share: median", "PQ share: 75th percentile",
              "MPs with zero women-specific PQs (%)", "MPs at or above both medians (%)"),
  Value = c(100 * mean(UK_scatter$prop_female_visual), 100 * visual_median,
            100 * quantile(UK_scatter$prop_female_visual, 0.90),
            100 * mean(UK_scatter$prop_women_pq), 100 * pq_median,
            100 * quantile(UK_scatter$prop_women_pq, 0.75),
            100 * mean(UK_scatter$prop_women_pq == 0),
            100 * mean(UK_scatter$group == group_levels[2])))
print(descriptives)


# Figures 2.11-2.13: scatter plots -------------------------------------------------------------------------

scatter_base <- function(data, fill_var, fill_values) {
  ggplot(data, aes(x = prop_female_visual, y = prop_women_pq)) +
    geom_point(aes(fill = {{ fill_var }}), shape = 21, color = "white", stroke = point_stroke,
               alpha = point_alpha, size = point_size) +
    scale_x_continuous(labels = pct_axis(), limits = c(0, 1)) +
    scale_y_continuous(labels = pct_axis(), limits = c(0, 1)) +
    labs(x = "Proportion of Women Shown in Instagram Images",
         y = "Proportion of Women-Specific PQs Submitted") +
    theme_pixels()
}

figure_2.11 <- scatter_base(UK_scatter, gender_label, gender_fill_mp) +
  scale_fill_manual(values = gender_fill_mp, name = NULL) +
  geom_smooth(method = "lm", se = FALSE, linewidth = line_width, color = color_line) +
  labs(title    = "Relationship between Visual and Substantive Representation of Women",
       subtitle = sprintf("r = %s, %s", fmt_nz(cor_table$r[1]), fmt_p_eq(cor_table$p[1])))
ggsave(file.path(plot_dir, "Figure_2.11_PQ_Scatter.png"), figure_2.11, width = 9, height = 8, dpi = 300)

gender_facets <- cor_table[2:3, ] %>%
  transmute(gender_label = factor(c("Women MPs", "Men MPs"), levels = c("Women MPs", "Men MPs")),
            facet = sprintf("%s (r = %s, n = %d)", as.character(gender_label), fmt_nz(r), n))
figure_2.12 <- UK_scatter %>%
  left_join(gender_facets, by = "gender_label") %>%
  mutate(facet = factor(facet, levels = gender_facets$facet)) %>%
  scatter_base(gender_label, gender_fill_mp) +
  scale_fill_manual(values = gender_fill_mp, guide = "none") +
  geom_smooth(method = "lm", se = TRUE, linewidth = line_width, color = color_line, fill = color_ci) +
  facet_wrap(~ facet, ncol = 1) +
  labs(title = "Visual and Substantive Representation of Women, by MP Gender") +
  theme(legend.position = "none")
ggsave(file.path(plot_dir, "Figure_2.12_PQ_Scatter_Gender.png"), figure_2.12, width = 9, height = 8, dpi = 300)

party_facets <- cor_table[4:5, ] %>%
  transmute(party_commitment = factor(c("High", "Low"), levels = c("High", "Low")),
            facet = sprintf("%s-commitment parties (r = %s, n = %d)", as.character(party_commitment), fmt_nz(r), n))
figure_2.13 <- UK_scatter %>%
  filter(!is.na(party_commitment)) %>%
  left_join(party_facets, by = "party_commitment") %>%
  mutate(facet = factor(facet, levels = party_facets$facet)) %>%
  scatter_base(party_commitment, commitment_fill) +
  scale_fill_manual(values = commitment_fill, guide = "none") +
  geom_smooth(method = "lm", se = TRUE, linewidth = line_width, color = color_line, fill = color_ci) +
  facet_wrap(~ facet, ncol = 1) +
  labs(title = "Visual and Substantive Representation of Women, by Party Commitment") +
  theme(legend.position = "none")
ggsave(file.path(plot_dir, "Figure_2.13_PQ_Scatter_Commitment.png"), figure_2.13, width = 9, height = 8, dpi = 300)


# Table 2.5 ----------------------------------------------------------------------------------------------

group_gender <- UK_scatter %>% count(group, gender_label) %>%
  pivot_wider(names_from = gender_label, values_from = n, values_fill = 0)
group_party_counts <- UK_scatter %>% filter(!is.na(party_commitment)) %>%
  count(group, party_commitment) %>%
  pivot_wider(names_from = party_commitment, values_from = n, values_fill = 0)

table_2.5 <- group_gender %>%
  left_join(group_party_counts, by = "group") %>%
  mutate(Total = `Women MPs` + `Men MPs`) %>%
  arrange(group)
print(table_2.5)

n_party_scatter <- sum(!is.na(UK_scatter$party_commitment))
write_tables("Table_2.5_Congruence_Groups.docx",
             make_table(mutate(table_2.5, group = as.character(group), across(-group, fmt_int)),
                        caption = "Visual and Substantive Representation Congruence: 2x2 Classification of MPs",
                        labels  = list(group = "Group", High = "High-commitment", Low = "Low-commitment"),
                        note    = sprintf(paste0("N = %d MPs with both measures available. The party ",
                                                 "columns exclude the %d Independent MPs (n = %d)."),
                                          n_scatter, n_scatter - n_party_scatter, n_party_scatter)))


# Figure 2.14 and chi-square tests (Section 2.4.5) ------------------------------------------------------

short_group <- function(g) str_remove(as.character(g), "^Group \\d: ")
wrap_group  <- function(x) str_wrap(x, width = 10)
short_levels <- short_group(group_levels)

composition_long <- function(counts, cols, name, labels) {
  counts %>%
    pivot_longer(all_of(cols), names_to = name, values_to = "n") %>%
    group_by(.data[[name]]) %>% mutate(pct = 100 * n / sum(n)) %>% ungroup() %>%
    mutate(!!name := factor(recode(.data[[name]], !!!labels), levels = unname(labels)),
           group_wrap = factor(wrap_group(short_group(group)), levels = wrap_group(short_levels)))
}
gender_long <- composition_long(group_gender, c("Women MPs", "Men MPs"), "Gender",
                                c("Women MPs" = "Women MPs", "Men MPs" = "Men MPs"))
party_long  <- composition_long(group_party_counts, c("High", "Low"), "Commitment",
                                c("High" = "High-commitment party", "Low" = "Low-commitment party"))

composition_panel <- function(data, fill_var, fill_values, title) {
  ggplot(data, aes(x = group_wrap, y = pct, fill = {{ fill_var }})) +
    geom_col(position = position_dodge(width = 0.75), width = bar_width) +
    geom_text(aes(label = sprintf("%.0f%%", pct)), position = position_dodge(width = 0.75),
              vjust = -0.5, size = size_pct, color = color_text) +
    scale_fill_manual(values = fill_values, name = NULL) +
    scale_y_continuous(limits = c(0, 60), breaks = seq(0, 60, 20), labels = function(x) paste0(x, "%"),
                       expand = expansion(mult = c(0, 0.1))) +
    labs(title = title, x = NULL, y = "Share of MPs") +
    theme_pixels() +
    theme(axis.text.x = element_text(lineheight = 0.9))
}

figure_2.14 <- arrangeGrob(
  textGrob("Distribution across Congruence Groups, by MP Gender and Party Commitment",
           gp = gpar(fontface = "bold", fontsize = size_title)),
  arrangeGrob(
    composition_panel(gender_long, Gender, gender_fill_mp, "A. Share of women and men MPs in each group"),
    composition_panel(party_long, Commitment,
                      c("High-commitment party" = color_high_commitment,
                        "Low-commitment party"  = color_low_commitment),
                      "B. Share of MPs from high- and low-commitment parties in each group"),
    ncol = 1),
  ncol = 1, heights = c(0.06, 0.94))
ggsave(file.path(plot_dir, "Figure_2.14_Congruence_Group_Composition.png"), figure_2.14,
       width = fig_width_full + 2, height = 10, dpi = 300)

row_order  <- c("Critical Actors", "Working for Women", "Non-Actors", "Showing Women")
tab_gender <- table(short_group(UK_scatter$group), UK_scatter$gender_pol)[row_order, c("F", "M")]
d_pc       <- UK_scatter %>% filter(!is.na(party_commitment))
tab_party  <- table(short_group(d_pc$group), d_pc$party_commitment)[row_order, c("High", "Low")]
chi_gender <- chisq.test(tab_gender)
chi_party  <- chisq.test(tab_party)
print(chi_gender); print(chi_party)

pct_col <- function(tab, j) sprintf("%s (%d)", fmt_pct(100 * tab[, j] / sum(tab[, j])), tab[, j])
groups_by_gender <- rbind(
  tibble(Group = row_order, `Women MPs` = pct_col(tab_gender, "F"), `Men MPs` = pct_col(tab_gender, "M")),
  tibble(Group = "N", `Women MPs` = as.character(sum(tab_gender[, "F"])),
         `Men MPs` = as.character(sum(tab_gender[, "M"]))))
cat(sprintf("Gender: chi2(%d) = %s, %s | Party (n = %d): chi2(%d) = %s, %s\n",
            chi_gender$parameter, fmt_num(chi_gender$statistic, 2), fmt_p_eq(chi_gender$p.value),
            nrow(d_pc), chi_party$parameter, fmt_num(chi_party$statistic, 2), fmt_p_eq(chi_party$p.value)))


# Table 2.6: profiled MPs (Section 2.4.7) -----------------------------------------------------------------

profiles <- tibble(display      = c("Sir Edward Leigh", "Stella Creasy", "Liam Byrne", "Emily Thornberry"),
                   firstName_pol = c("Edward", "Stella", "Liam", "Emily"),
                   lastName_pol  = c("Leigh", "Creasy", "Byrne", "Thornberry"))

table_2.6 <- profiles %>%
  inner_join(UK_scatter, by = c("firstName_pol", "lastName_pol")) %>%
  transmute(Group     = short_group(group),
            MP        = sprintf("%s (%s)", display, party),
            Posts     = fmt_int(csv_rows),
            With_MP   = fmt_int(times_recognized),
            People    = fmt_int(num_total_faces_without_pol),
            Women     = fmt_pct(100 * prop_female_visual),
            PQs       = fmt_int(total_pqs),
            WS_n      = fmt_int(women_pqs),
            WS_pct    = fmt_pct(100 * prop_women_pq))
stopifnot(nrow(table_2.6) == 4)
print(table_2.6)

note_2.6 <- sprintf(paste0(
  "Posts: all Instagram posts in the analyzed period. With MP: images in which face verification ",
  "recognized the MP; only these images enter the visual measure. People: all other people in ",
  "these images. Women: share of women among these people. Women-specific: number and share of the ",
  "MP's PQs coded as women-specific by the seeded dictionary. Medians across the %d MPs in the ",
  "congruence sample: women shown %s; women-specific PQs %s."),
  n_scatter, fmt_pct(100 * visual_median), fmt_pct(100 * pq_median))

ft_2.6 <- make_table(table_2.6, caption = "Visual and Substantive Representation of Women, Selected MPs",
                     labels = list(Group = "Group", MP = "MP", Posts = "Posts", With_MP = "With MP",
                                   People = "People", Women = "Women", PQs = "Total",
                                   WS_n = "Women-specific", WS_pct = "%")) %>%
  add_header_row(values = c("", "Instagram images", "Written PQs"), colwidths = c(2, 4, 3)) %>%
  fontsize(size = 10, part = "header") %>%
  align(i = 1, align = "center", part = "header") %>%
  hline_top(border = fp_border(width = 1), part = "header") %>%
  hline(i = 1, j = 3:6, border = fp_border(width = 0.75), part = "header") %>%
  hline(i = 1, j = 7:9, border = fp_border(width = 0.75), part = "header")
write_tables("Table_2.6_Profiles.docx", ft_2.6)

# Candidates for the profiles: MPs shown with at least 150 other people, the
# six furthest from both medians in each group
profile_candidates <- UK_scatter %>%
  filter(num_total_faces_without_pol >= 150) %>%
  mutate(MP = paste(firstName_pol, lastName_pol),
         dist = abs(prop_female_visual - visual_median) + abs(prop_women_pq - pq_median)) %>%
  group_by(group) %>% slice_max(dist, n = 6) %>% ungroup() %>%
  transmute(group, MP, gender_pol, party, people_shown = num_total_faces_without_pol,
            pct_women = round(100 * prop_female_visual, 1), total_pqs,
            pct_ws_pqs = round(100 * prop_women_pq, 1))

# Other MPs named in the text (Sections 2.1 and 2.6)
named_mps <- UK_scatter %>%
  filter(lastName_pol %in% c("Duncan Smith", "Duncan-Smith", "Phillipson", "Kinnock")) %>%
  transmute(MP = paste(firstName_pol, lastName_pol), party, group,
            women_faces = num_female_faces_without_pol, men_faces = num_male_faces_without_pol,
            pct_women = round(100 * prop_female_visual, 1), total_pqs, women_pqs,
            pct_ws_pqs = round(100 * prop_women_pq, 1), posts = csv_rows)
print(named_mps)


# Result files --------------------------------------------------------------------------------------------

pooled_shares <- bind_rows(
  transmute(faces_gender, Group = paste("MP gender", gender_pol), women = total_female_faces,
            total = total_faces, pct_women = pooled_pct, mp_mean_pct = pct_female_faces),
  transmute(faces_party, Group = paste("Commitment", party_commitment), women = total_female_faces,
            total = total_faces, pct_women = pooled_pct, mp_mean_pct = pct_female_faces))

result_files <- list(R_correlations             = cor_table,
                     R_correlation_differences  = cor_differences,
                     R_H1_models                = h1_models,
                     R_gap_tests_MP_level       = gap_tests,
                     R_party_gap_models         = party_gap_models,
                     R_pooled_shares            = pooled_shares,
                     R_PQ_shares                = bind_rows(mutate(pq_share_gender, Group = paste("MP gender", gender_pol)),
                                                            mutate(pq_share_party, Group = paste("Commitment", party_commitment))) %>%
                                                  select(Group, n_mps, mp_mean_pct = pct_women_pqs, pooled_pct),
                     R_descriptives             = descriptives,
                     R_Table_2.4                = table_2.4,
                     R_Table_2.5                = table_2.5,
                     R_groups_by_gender         = groups_by_gender,
                     R_named_MPs                = named_mps,
                     R_profile_candidates       = profile_candidates)
iwalk(result_files, ~ write.csv2(.x, file.path(results_dir, paste0(.y, ".csv")), row.names = FALSE))
