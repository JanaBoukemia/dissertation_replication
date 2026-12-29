# Removes timers and identifying Qualtrics fields from the raw survey exports
# and saves the time spent on the two conjoint task pages separately.
# Input:  Inputs/0_Survey1_raw.csv, Inputs/0_Survey2_CH_raw.csv,
#         Inputs/0_Survey2_DE_raw.csv, Inputs/0_Survey2_UK_raw.csv (not shared)
# Output: Inputs/1_Survey1.csv, Inputs/1_Survey2_CH.csv, Inputs/1_Survey2_DE.csv,
#         Inputs/1_Survey2_UK.csv, Inputs/1_Task_timers.csv

source(file.path("Scripts", "00_Setup.R"))

surveys <- c("Survey1", "Survey2_CH", "Survey2_DE", "Survey2_UK")

identifying <- c("IPAddress", "LocationLatitude", "LocationLongitude", "RecipientLastName",
                 "RecipientFirstName", "RecipientEmail", "ExternalReference")

# Timer of a task page ("Page Submit"): it covers both profiles, both outcome
# questions and the attention checks. Names differ between files in spaces and
# a "time_" prefix; "^" excludes the intro page timer "c0_desk_1it_time".
task_timer <- function(d, device, task) {
  clean <- str_remove_all(names(d), "\\s")
  col <- names(d)[str_detect(clean, paste0("^(time_)?c_", device, "_", task, "it.*PageSubmit$"))]
  stopifnot(length(col) <= 1)
  if (length(col) == 0) return(rep(NA_real_, nrow(d)))
  suppressWarnings(as.numeric(d[[col]]))
}

timers <- list()
for (s in surveys) {
  d <- read_csv(file.path(input_dir, paste0("0_", s, "_raw.csv")),
                col_types = cols(.default = col_character()), show_col_types = FALSE)
  d <- d[-c(1, 2), ]   # Qualtrics question text and import IDs

  timers[[s]] <- tibble(ResponseId = d$ResponseId,
                        task_1 = coalesce(task_timer(d, "desk", 1), task_timer(d, "mob", 1)),
                        task_2 = coalesce(task_timer(d, "desk", 2), task_timer(d, "mob", 2)))

  d <- d[, !grepl("First\\s*Click|Last\\s*Click|Page\\s*Submit|Click\\s*Count", names(d))]
  d <- d[, setdiff(names(d), identifying)]
  write_csv(d, file.path(input_dir, paste0("1_", s, ".csv")), na = "")

  # Check before sharing: no other column may identify respondents
  flagged <- grep("id$|email|name|address|lat|lon|panel|pid|rid", names(d), ignore.case = TRUE, value = TRUE)
  message(s, ": check these columns before sharing: ", paste(setdiff(flagged, "ResponseId"), collapse = ", "))
}

bind_rows(timers) %>%
  distinct(ResponseId, .keep_all = TRUE) %>%
  pivot_longer(c(task_1, task_2), names_to = "task", names_prefix = "task_", values_to = "seconds") %>%
  mutate(task = as.integer(task)) %>%
  write_csv(file.path(input_dir, "1_Task_timers.csv"))
