# Runs all Chapter 3 scripts in order. 

if (!file.exists(file.path("Scripts", "00_Setup.R"))) {
  stop("Set the working directory to the project folder (Chapter3_Visual_Conjoint).", call. = FALSE)
}

scripts <- c("01_Prepare_Raw_Data.R",
             "02_Fieldwork_Dates.R",
             "03_Clean_Survey1.R",
             "04_Clean_Survey2.R",
             "05_Attention_Checks_Long_Format.R",
             "06_AMCE_Main.R",
             "07_Marginal_Means.R",
             "08_Robustness_Samples.R",
             "09_Robustness_Estimators.R",
             "10_Subgroups_Country.R",
             "11_Subgroups_Ideology.R",
             "12_Subgroups_Device.R",
             "13_Task_Durations.R",
             "14_Instagram_Use_by_Country.R")

raw_files       <- file.path("Inputs", c("0_Survey1_raw.csv", "0_Survey2_CH_raw.csv",
                                         "0_Survey2_DE_raw.csv", "0_Survey2_UK_raw.csv"))
instagram_files <- file.path("Inputs", c("CH_Instagram.csv", "DE_Instagram.csv", "UK_Instagram.csv"))
if (!all(file.exists(raw_files))) {
  message("Raw exports not found: 01_Prepare_Raw_Data.R is skipped.")
  scripts <- setdiff(scripts, "01_Prepare_Raw_Data.R")
}
if (!all(file.exists(instagram_files))) {
  message("Instagram lists not found: 14_Instagram_Use_by_Country.R is skipped.")
  scripts <- setdiff(scripts, "14_Instagram_Use_by_Country.R")
}


# Word keeps a lock file ("~$...") next to every open document; open tables
# cannot be overwritten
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
