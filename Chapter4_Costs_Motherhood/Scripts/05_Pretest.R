# Image pretest on Prolific (Appendix C.5): mean ratings of every image and
# paired Cohen's d between the selected stimuli
# Outputs: Table C.3 
# - Outputs/Results/Pretest_cohens_d.csv
# - Outputs/Results/Pretest_ratings.csv
# - Outputs/Tables/Table_C.3_Pretest_Ratings.docx"

source(file.path("Scripts", "00_Setup.R"))
library(effectsize)
select <- dplyr::select

pretest_day <- as.Date("2025-12-22")   # earlier responses are test runs

# Keep correct date and finished responses
data <- read_qualtrics("1_Pretest.csv")
start_day <- coalesce(as.Date(data$StartDate, "%d.%m.%Y"), as.Date(data$StartDate, "%Y-%m-%d"))
data <- data[!is.na(start_day) & start_day == pretest_day & data$Progress == "100", ]
names(data) <- gsub("\\.", "", names(data))
cat("Pretest respondents:", nrow(data), "\n")

# Long format: One row per respondent, image and rating
dims <- c(fem = "Femininity", prof = "Professionalism", symp = "Likeability")
long <- data %>%
  dplyr::select(ResponseId, matches("(_fem_1|_prof_1|_symp_1)$")) %>%
  pivot_longer(-ResponseId, names_to = "variable", values_to = "value") %>%
  mutate(value = to_num(value),
         type  = str_match(variable, "_(fem|prof|symp)_1$")[, 2],
         image = str_remove(variable, "_(fem|prof|symp)_1$")) %>%
  filter(!is.na(value))

# Table C.3: mean ratings, sorted by femininity ------------------------------------

ratings <- long %>%
  group_by(image, type) %>%
  summarise(mean = mean(value), n = n(), .groups = "drop") %>%
  pivot_wider(id_cols = image, names_from = type, values_from = c(mean, n)) %>%
  arrange(desc(mean_fem))

print(as.data.frame(ratings))

cat("Correlation across images, femininity and professionalism:",
    round(cor(ratings$mean_fem, ratings$mean_prof), 2), "\n")

cat("Correlation across images, femininity and likeability:",
    round(cor(ratings$mean_fem, ratings$mean_symp), 2), "\n")

write.csv(ratings, file.path(results_dir, "Pretest_ratings.csv"), row.names = FALSE)

table_C.3 <- ratings %>%
  transmute(Image = image, Femininity = fmt_num(mean_fem), Professionalism = fmt_num(mean_prof),
            Likeability = fmt_num(mean_symp))

write_tables("Table_C.3_Pretest_Ratings.docx",
             make_table(table_C.3, "Pretest ratings of stimulus material",
                        note = paste0("Mean ratings on 1–7 scales, sorted by femininity. N = ",
                                      fmt_int(n_distinct(long$ResponseId)),
                                      " respondents living in Germany (Prolific). Image codes as in ",
                                      "the survey; the images are inserted in the dissertation.")))


# Paired Cohen's d against the masculine image ------------------------------------

paired_d <- function(img_a, img_b, dim) {
  w <- long %>%
    filter(type == dim, image %in% c(img_a, img_b)) %>%
    select(ResponseId, image, value) %>%
    pivot_wider(names_from = image, values_from = value) %>%
    drop_na()
  es <- cohens_d(w[[img_a]], w[[img_b]], paired = TRUE)
  tibble(image = img_a, compared_with = img_b, rating = dims[[dim]], n = nrow(w),
         d = es$Cohens_d, ci_low = es$CI_low, ci_high = es$CI_high)
}

masculine <- "mprof_ser_su"

stimuli   <- c("Feminine image"         = "fprof_teeth_pi",
               "Maternal appeal (home)" = "b_teeth_pi",
               "Maternal appeal (work)" = "bprof_teeth_pi")

d_stimuli <- expand_grid(image = stimuli, dim = names(dims)) %>%
  pmap_dfr(function(image, dim) paired_d(image, masculine, dim)) %>%
  mutate(stimulus = names(stimuli)[match(image, stimuli)], .before = 1)
print(as.data.frame(d_stimuli %>% mutate(across(c(d, ci_low, ci_high), ~ round(.x, 2)))))

# Professionalism of the feminine image compared with every other image
d_feminine <- setdiff(unique(long$image), stimuli[["Feminine image"]]) %>%
  map_dfr(~ paired_d(stimuli[["Feminine image"]], .x, "prof"))
print(as.data.frame(d_feminine %>% mutate(across(c(d, ci_low, ci_high), ~ round(.x, 2)))))

write.csv(bind_rows(d_stimuli, d_feminine), file.path(results_dir, "Pretest_cohens_d.csv"),
          row.names = FALSE)
