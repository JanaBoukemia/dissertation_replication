# Removes Qualtrics timers and personal data from raw Qualtrics data
# - Inputs//1_Survey.csv
# - Inputs/1_Pretest.csv

source(file.path("Scripts", "00_Setup.R"))

identifying <- c("IPAddress", "LocationLatitude", "LocationLongitude",
                 "RecipientLastName", "RecipientFirstName", "RecipientEmail", "ExternalReference")

prepare_export <- function(raw_file, out_file) {
  d <- read_qualtrics(raw_file)
  drop <- names(d) %in% identifying |
    grepl("First\\.Click|Last\\.Click|Page\\.Submit|Click\\.Count", names(d)) |
    grepl("prolific|^PID$", names(d), ignore.case = TRUE)
  cat(raw_file, ": removed", sum(drop), "of", ncol(d), "columns\n")
  write.csv(d[!drop], file.path(input_dir, out_file), row.names = FALSE, fileEncoding = "UTF-8")
}

prepare_export("Data_Raw.csv", "1_Survey.csv")
prepare_export("pretest_prolific.csv", "1_Pretest.csv")
