# Runs all Chapter 4 scripts in order

if (!file.exists(file.path("Scripts", "00_Setup.R"))) {
  stop("Set the working directory to the project folder (Chapter4_Costs_Motherhood).", call. = FALSE)
}

scripts <- c("01_Prepare_Raw_Data.R",
             "02_Clean_CH.R",
             "03_Clean_DE.R",
             "04_Polarity_Checks.R",
             "05_Pretest.R",
             "06_Instagram_Mothers.R",
             "07_Main_Results.R",
             "08_Figures.R",
             "09_Appendix.R")

raw_files <- file.path("Inputs", c("Data_Raw.csv", "pretest_prolific.csv"))
if (!all(file.exists(raw_files))) {
  message("Raw exports not found: 01_Prepare_Raw_Data.R is skipped.")
  scripts <- setdiff(scripts, "01_Prepare_Raw_Data.R")
}

if (!file.exists(file.path("Inputs", "1_Survey.csv"))) {
  message("Survey export not found: 02_Clean_CH.R and 03_Clean_DE.R are skipped.")
  scripts <- setdiff(scripts, c("02_Clean_CH.R", "03_Clean_DE.R"))
}

lock_files <- list.files(file.path("Outputs", "Tables"), pattern = "^~\\$", full.names = TRUE, all.files = TRUE)
suppressWarnings(file.remove(lock_files))
if (any(file.exists(lock_files))) stop("Close the tables that are open in Word, then run again.", call. = FALSE)

r_exe <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")

for (s in scripts) {
  cat("\n==== Running", s, "====\n")
  status <- system2(r_exe, c("--no-save", "--no-restore", shQuote(file.path("Scripts", s))))
  if (status != 0) stop(s, " failed. See the error message above.", call. = FALSE)
  cat("==== ", s, " done ====\n", sep = "")
}
