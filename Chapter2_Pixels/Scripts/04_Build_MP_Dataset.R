# Builds the MP-level dataset:Instagram posts, faces shown in images in which
# the MP was recognized, and women-specific PQs
# - Inputs/UK_Final.csv
# - Inputs/UK_Final_Fair.csv
# - Inputs/Images_Classified.csv
# - Dictionary/Classified_PQs.csv,
# - Outputs/Results/R_thresholds.csv

source(file.path("Scripts", "00_Setup.R"))
library(lubridate)

UK <- read.csv2(file.path(input_dir, "UK_Final.csv")) %>%
  mutate(party = if_else(parl_id == 4532, "Lab", party))

# Images ---------------------------------------------------------------------------
# rf_* = RetinaFace detection with FairFace gender classification (Table 2.3).
# Imran Hussain's account is excluded (Indian politicians). Images flagged as not existing
# could not be downloaded.
images <- read.csv2(file.path(input_dir, "Images_Classified.csv")) %>%
  filter(User.Name != "imran_hussainofficial", image_exists == "True") %>%
  select(-any_of(c("gender_pol", "visible_minority"))) %>%
  mutate(num_female_faces       = suppressWarnings(as.numeric(rf_female)),
         num_male_faces         = suppressWarnings(as.numeric(rf_male)),
         num_total_faces_gender = suppressWarnings(as.numeric(rf_total)),
         verification_distance  = suppressWarnings(as.numeric(gsub(",", ".", verification_distance))))

cat("Images without a FairFace count:", sum(is.na(images$num_total_faces_gender)), "\n")
cat("Images without a verification distance (no face found):",
    sum(is.na(images$verification_distance)), "of", nrow(images), "\n")


# MPs who sat for the whole observation window ---------------------------------------

parse_d <- function(x) as.Date(parse_date_time(x, orders = c("dmy", "ymd", "dmY HMS", "Ymd HMS"), quiet = TRUE))

UK <- UK %>%
  mutate(start_d = parse_d(start_date),
         end_d   = parse_d(end_date),
         # Michael Gove's start_date in UK_Final.csv is not the start of his seat
         start_d = if_else(firstName_pol == "Michael" & lastName_pol == "Gove",
                           as.Date("2005-05-05"), start_d),
         full_window = !is.na(start_d) & start_d <= win_start & (is.na(end_d) | end_d >= win_end)) %>%
  filter(full_window) %>%
  select(-start_d, -end_d)

cat("MPs who sat for the whole window:", nrow(UK), "\n")

# Face verification -------------------------------------------------------------------

images <- images %>%
  left_join(UK %>% select(instagram_id_updated, gender_pol, visible_minority),
            by = c("User.Name" = "instagram_id_updated")) %>%
  add_thresholds()

no_threshold <- images %>% filter(!is.na(gender_pol), is.na(threshold)) %>% distinct(User.Name)
if (nrow(no_threshold) > 0) { print(no_threshold); stop("MPs without a verification threshold") }

# Posts per MP -------------------------------------------------------------------------

n_weeks <- as.numeric(difftime(win_end, win_start, units = "weeks"))

UK <- UK %>%
  select(-folder_files) %>%
  left_join(count(images, User.Name, name = "folder_files"),
            by = c("instagram_id_updated" = "User.Name")) %>%
  select(parl_id, pers_id, instagram_id_old, instagram_id_updated, id_changed_after_election,
         image_url, gender_pol, birthDate_pol, visible_minority, firstName_pol, lastName_pol,
         party, country, csv_rows, folder_files, counts_match, difference, folder_exists,
         start_date, end_date, full_window) %>%
  mutate(posts_per_week = csv_rows / n_weeks)

# People shown, without the MP's own face ------------------------------------------------
# Only images in which face verification recognized the MP. In each image, one
# face of the MP's gender is removed. If FairFace detected no face of that
# gender but at least one of the other gender, the MP's own face was classified
# as the other gender, so one face of the other gender is removed instead.

per_image <- images %>%
  filter(politician_verified_adjusted == TRUE, !is.na(num_total_faces_gender)) %>%
  mutate(g = tolower(std_gender(gender_pol)),
         own_mislabelled = (g == "f" & num_female_faces == 0 & num_male_faces >= 1) |
                           (g == "m" & num_male_faces == 0 & num_female_faces >= 1),
         own_undetected  = num_total_faces_gender == 0,
         female_wo = case_when(g == "f" & num_female_faces >= 1 ~ num_female_faces - 1,
                               g == "m" & own_mislabelled       ~ num_female_faces - 1,
                               TRUE                             ~ num_female_faces),
         male_wo   = case_when(g == "m" & num_male_faces >= 1   ~ num_male_faces - 1,
                               g == "f" & own_mislabelled       ~ num_male_faces - 1,
                               TRUE                             ~ num_male_faces))

faces <- per_image %>%
  group_by(User.Name) %>%
  summarise(times_recognized             = n(),
            own_face_mislabelled         = sum(own_mislabelled, na.rm = TRUE),
            own_face_undetected          = sum(own_undetected, na.rm = TRUE),
            num_female_faces             = sum(num_female_faces, na.rm = TRUE),
            num_male_faces               = sum(num_male_faces, na.rm = TRUE),
            num_total_faces_gender       = sum(num_total_faces_gender, na.rm = TRUE),
            num_female_faces_without_pol = sum(female_wo, na.rm = TRUE),
            num_male_faces_without_pol   = sum(male_wo, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(num_total_faces_without_pol = num_female_faces_without_pol + num_male_faces_without_pol)

cat("MPs whose own face was classified as the other gender:", sum(faces$own_face_mislabelled > 0),
    "| images:", sum(faces$own_face_mislabelled), "\n")

UK <- UK %>% left_join(faces, by = c("instagram_id_updated" = "User.Name"))

# Women-specific PQs -----------------------------------------------------------------------

pq_summary <- read.csv2(file.path(dict_dir, "Classified_PQs.csv")) %>%
  mutate(ws_dict = as.logical(ws_dict), dateTabled = as.Date(dateTabled)) %>%
  filter(dateTabled >= win_start, dateTabled <= win_end) %>%
  group_by(askingMemberId) %>%
  summarise(total_pqs      = n(),
            women_pqs      = sum(ws_dict, na.rm = TRUE),
            non_women_pqs  = sum(!ws_dict, na.rm = TRUE),
            prop_women_pqs = mean(ws_dict, na.rm = TRUE),
            .groups = "drop")

UK <- UK %>%
  left_join(pq_summary, by = c("parl_id" = "askingMemberId")) %>%
  mutate(across(c(total_pqs, women_pqs, non_women_pqs, prop_women_pqs), ~ replace_na(.x, 0))) %>%
  arrange(parl_id)

cat("MPs:", nrow(UK), "| with posts:", sum(UK$csv_rows > 0, na.rm = TRUE),
    "| with PQs:", sum(UK$total_pqs > 0), "\n")

stopifnot(all(UK$num_female_faces_without_pol >= 0, na.rm = TRUE),
          all(UK$num_male_faces_without_pol >= 0, na.rm = TRUE),
          all(UK$prop_women_pqs >= 0 & UK$prop_women_pqs <= 1))

write.csv2(UK, file.path(input_dir, "UK_Final_Fair.csv"), row.names = FALSE)
