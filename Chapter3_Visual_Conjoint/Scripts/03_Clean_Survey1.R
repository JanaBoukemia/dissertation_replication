# Cleans survey 1 (Switzerland, Germany and the United Kingdom in one file)
# Input:  Inputs/1_Survey1.csv
# Output: Outputs/Data/2_Survey1_clean.csv

source(file.path("Scripts", "00_Setup.R"))

data1 <- read_survey("1_Survey1.csv") %>%
  rename(startdate = StartDate, finished = Finished, lr = d6_1, click = `__js_click`,
         gender_de = gender_quota_de, gender_ch = gender_quota_ch, gender_uk = gender_quota_uk,
         all_of(task_columns))

# Screened out by the quota: no choice in either task
data1 <- data1 %>% filter(!no_choice(data1))

# Respondent gender; one gender question per country
recode_gender <- function(x) recode(x, "Männlich" = "male", "Weiblich" = "female",
                                    "Male" = "male", "Female" = "female")
data1 <- data1 %>%
  mutate(across(c(gender_ch, gender_de, gender_uk), recode_gender)) %>%
  filter(!gender_ch %in% c("Non-binär", "Non-binary"),
         !gender_de %in% c("Non-binär", "Non-binary"),
         !gender_uk %in% c("Non-binär", "Non-binary")) %>%
  mutate(country = case_when(!is.na(gender_ch) ~ "ch",
                             !is.na(gender_de) ~ "de",
                             !is.na(gender_uk) ~ "uk"),
         gender_resp = coalesce(gender_de, gender_ch, gender_uk)) %>%
  filter(is_finished(finished))

print(table(data1$country, data1$gender_resp))

data1 <- finish_cleaning(data1, survey_no = 1)
write_csv(data1, file.path(data_dir, "2_Survey1_clean.csv"))
