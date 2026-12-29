# Robustness check: visual measure based on all images instead of only the
# images in which face verification recognized the MP.

# - Table_A.13_All_Images_Robustness
# - Results/R_robustness_all_images.csv

source(file.path("Scripts", "00_Setup.R"))

sc <- read.csv2(file.path(input_dir, "UK_Scatter.csv"))
uk <- read.csv2(file.path(input_dir, "UK_Final_Fair.csv")) %>%
  select(instagram_id_updated, gender_pol, visible_minority)

# Same image selection, thresholds and own-face correction as 04_Build_MP_Dataset.R
images <- read.csv2(file.path(input_dir, "Images_Classified.csv")) %>%
  filter(User.Name != "imran_hussainofficial", image_exists == "True") %>%
  select(-any_of(c("gender_pol", "visible_minority"))) %>%
  mutate(f   = suppressWarnings(as.numeric(rf_female)),
         m   = suppressWarnings(as.numeric(rf_male)),
         tot = suppressWarnings(as.numeric(rf_total)),
         verification_distance = suppressWarnings(as.numeric(gsub(",", ".", verification_distance)))) %>%
  filter(!is.na(tot)) %>%
  inner_join(uk, by = c("User.Name" = "instagram_id_updated")) %>%
  add_thresholds() %>%
  mutate(g        = tolower(std_gender(gender_pol)),
         verified = politician_verified_adjusted %in% TRUE,
         mis      = verified & ((g == "f" & f == 0 & m >= 1) | (g == "m" & m == 0 & f >= 1)),
         f_wo     = case_when(verified & g == "f" & f >= 1 ~ f - 1,
                              verified & g == "m" & mis    ~ f - 1,
                              TRUE                         ~ f),
         m_wo     = case_when(verified & g == "m" & m >= 1 ~ m - 1,
                              verified & g == "f" & mis    ~ m - 1,
                              TRUE                         ~ m))

agg <- images %>%
  group_by(User.Name) %>%
  summarise(women_all               = sum(f_wo, na.rm = TRUE),
            people_all              = sum(f_wo + m_wo, na.rm = TRUE),
            women_ver               = sum(f_wo[verified], na.rm = TRUE),
            people_ver              = sum((f_wo + m_wo)[verified], na.rm = TRUE),
            images_verified         = sum(verified),
            images_unverified_faces = sum(!verified & tot > 0),
            .groups = "drop")

d <- sc %>%
  left_join(agg, by = c("instagram_id_updated" = "User.Name")) %>%
  mutate(vis_all = women_all / people_all,
         vis_ver = women_ver / people_ver)

# The verified-only version must reproduce the main measure
stopifnot(max(abs(d$vis_ver - d$prop_female_visual)) < 1e-9)

cat("Images with faces, verified vs. not verified:",
    sum(d$images_verified), "vs.", sum(d$images_unverified_faces), "\n")
cat("Correlation main vs. all-images measure:", round(cor(d$vis_ver, d$vis_all), 3), "\n")

d <- d %>% mutate(group_all = congruence_groups(vis_all, prop_women_pq))
n_change <- sum(as.character(d$group) != as.character(d$group_all))
print(table(main = substr(d$group, 1, 7), all_images = substr(d$group_all, 1, 7)))

write.csv2(d %>% select(parl_id, firstName_pol, lastName_pol, gender_pol, party, vis_ver, vis_all,
                        images_verified, images_unverified_faces, prop_women_pq, group, group_all),
           file.path(results_dir, "R_robustness_all_images.csv"), row.names = FALSE)


# Table A.13 ------------------------------------------------------------------------------

d_pc <- filter(d, !is.na(party_commitment))

column <- function(v) {
  x  <- d[[v]]
  tg <- t.test(x ~ d$gender_pol)
  tp <- t.test(d_pc[[v]] ~ d_pc$party_commitment)
  h1 <- cor.test(x, d$prop_women_pq)
  b  <- summary(lm(d$prop_women_pq ~ x + d$gender_pol))$coefficients["x", ]
  r_in <- function(dat, sel) {
    ct <- cor.test(dat[[v]][sel], dat$prop_women_pq[sel])
    sprintf("%s (%s)", fmt_nz(unname(ct$estimate)), fmt_p_eq(ct$p.value))
  }
  c(fmt_pct(100 * mean(x)),
    sprintf("%s vs. %s (%s)", fmt_pct(100 * mean(x[d$gender_pol == "F"])),
            fmt_pct(100 * mean(x[d$gender_pol == "M"])), fmt_p_eq(tg$p.value)),
    sprintf("%s vs. %s (%s)", fmt_pct(100 * mean(d_pc[[v]][d_pc$party_commitment == "High commitment"])),
            fmt_pct(100 * mean(d_pc[[v]][d_pc$party_commitment == "Low commitment"])), fmt_p_eq(tp$p.value)),
    sprintf("%s (%s)", fmt_nz(unname(h1$estimate)), fmt_p_eq(h1$p.value)),
    sprintf("%s (%s)", fmt_num(b["Estimate"]), fmt_p_eq(b["Pr(>|t|)"])),
    r_in(d, d$gender_pol == "F"),
    r_in(d, d$gender_pol == "M"),
    r_in(d_pc, d_pc$party_commitment == "High commitment"),
    r_in(d_pc, d_pc$party_commitment == "Low commitment"))
}

table_A.13 <- tibble(
  ` ` = c("Mean share of women shown", "Women MPs vs. men MPs", "High- vs. low-commitment parties",
          "Correlation with women-specific PQ share (H1)", "Coefficient, controlling for MP gender",
          "Correlation among women MPs", "Correlation among men MPs",
          "Correlation, high-commitment parties", "Correlation, low-commitment parties",
          "MPs who change congruence group"),
  `Images with the MP (main)` = c(column("vis_ver"), "—"),
  `All images`                = c(column("vis_all"),
                                  sprintf("%d of %d (%.0f%%)", n_change, nrow(d), 100 * n_change / nrow(d))))
print(table_A.13)

write_tables("Table_A.13_All_Images_Robustness.docx",
             make_table(table_A.13,
                        caption = "Main Results under the Main Visual Measure and a Measure Based on All Images",
                        note    = sprintf(paste0(
                          "N = %d MPs with both measures available. Main measure: share of women among the people ",
                          "shown in images in which face verification recognized the MP, with the MP's own face ",
                          "removed. All images: share of women among the people shown in all images with at least ",
                          "one detected face; the MP's own face is removed where the MP was recognized. The two ",
                          "measures correlate at r = %s. Shares are means across MPs; p-values from Welch t-tests, ",
                          "Pearson correlations, and OLS. Party comparisons exclude the %d Independent MPs (n = %d)."),
                          nrow(d), fmt_nz(cor(d$vis_ver, d$vis_all)), nrow(d) - nrow(d_pc), nrow(d_pc))))
