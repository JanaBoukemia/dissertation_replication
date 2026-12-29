# Time spent on the two conjoint task pages (Appendix B.7, "Duration")
# Input: Inputs/1_Task_timers.csv (from 01_Prepare_Raw_Data.R)

source(file.path("Scripts", "00_Setup.R"))
women <- load_women()

durations <- read_csv(file.path(input_dir, "1_Task_timers.csv"), show_col_types = FALSE)

# One row per woman respondent and task, with the number of speeches shown
task_times <- women %>%
  mutate(task = as.integer(str_sub(iteration, 1, 1))) %>%
  group_by(ResponseId, task, mobile) %>%
  summarise(speeches = sum(att1 != "att1_No appeal"), .groups = "drop") %>%
  left_join(durations, by = c("ResponseId", "task"))

summarise_times <- function(d) {
  d %>% filter(!is.na(seconds)) %>%
    summarise(n = n(), median = median(seconds), q25 = quantile(seconds, 0.25),
              q75 = quantile(seconds, 0.75), under_5s_pct = 100 * mean(seconds < 5), .groups = "drop")
}

missing_timer <- task_times %>% group_by(task) %>% summarise(missing_pct = 100 * mean(is.na(seconds)))
by_speeches   <- bind_rows(task_times %>% mutate(speeches = "All"),
                           task_times %>% mutate(speeches = as.character(speeches))) %>%
  group_by(task, speeches) %>% summarise_times()
by_device     <- task_times %>%
  mutate(device = if_else(mobile == 1, "Mobile", "Desktop")) %>%
  group_by(task, device) %>% summarise_times()
both_tasks    <- task_times %>%
  group_by(ResponseId) %>%
  filter(sum(!is.na(seconds)) == 2) %>%
  summarise(seconds = sum(seconds)) %>%
  summarise_times()

print(missing_timer); print(by_speeches); print(by_device); print(both_tasks)
write_csv(bind_rows(mutate(by_speeches, group = "By number of speeches"),
                    mutate(by_device, group = "By device"),
                    mutate(both_tasks, group = "Both tasks")),
          file.path(results_dir, "Task_durations.csv"))
