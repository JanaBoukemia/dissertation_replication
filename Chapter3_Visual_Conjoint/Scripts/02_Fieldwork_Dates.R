# First and last start and end dates of each survey (fieldwork periods)

source(file.path("Scripts", "00_Setup.R"))

to_time <- function(x) lubridate::ymd_hms(as.character(x), truncated = 3, quiet = TRUE)

fieldwork <- map_dfr(c("Survey1", "Survey2_CH", "Survey2_DE", "Survey2_UK"), function(s) {
  d <- read_csv(file.path(input_dir, paste0("1_", s, ".csv")), show_col_types = FALSE)
  tibble(Survey      = s,
         first_start = min(to_time(d$StartDate), na.rm = TRUE),
         last_start  = max(to_time(d$StartDate), na.rm = TRUE),
         first_end   = min(to_time(d$EndDate),   na.rm = TRUE),
         last_end    = max(to_time(d$EndDate),   na.rm = TRUE))
})
print(fieldwork)
write_csv(fieldwork, file.path(results_dir, "Fieldwork_dates.csv"))
