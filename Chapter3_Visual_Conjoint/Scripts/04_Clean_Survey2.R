# Cleans survey 2 (one file per country)
# Input:  Inputs/1_Survey2_CH.csv, Inputs/1_Survey2_DE.csv, Inputs/1_Survey2_UK.csv
# Output: Outputs/Data/2_Survey2_clean.csv

source(file.path("Scripts", "00_Setup.R"))

read_country <- function(country) {
  read_survey(paste0("1_Survey2_", toupper(country), ".csv")) %>%
    rename(startdate = StartDate, finished = Finished, lr = d10_1, click = `__js_click`,
           gender = gender_quota, all_of(task_columns)) %>%
    select(ResponseId, startdate, finished, lr, click, gender, all_of(names(task_columns))) %>%
    mutate(across(everything(), as.character), country = country)
}

# Read as text and convert once after binding, so that a column that is empty
# in one country does not get a different type there
data2 <- map_dfr(c("ch", "de", "uk"), read_country) %>%
  type_convert(col_types = cols()) %>%
  mutate(gender = recode(gender, "Männlich" = "male", "Weiblich" = "female",
                         "Male" = "male", "Female" = "female")) %>%
  filter(!gender %in% c("Non-binär", "Non-binary")) %>%
  mutate(gender_resp = tolower(gender))

# Screened out by the quota: no choice in either task
data2 <- data2 %>% filter(!no_choice(data2), is_finished(finished))

print(table(data2$country, data2$gender_resp))

data2 <- finish_cleaning(data2, survey_no = 2)
write_csv(data2, file.path(data_dir, "2_Survey2_clean.csv"))
