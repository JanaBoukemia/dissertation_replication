# Runs all Chapter 2 scripts in order.

if (!file.exists(file.path("Scripts", "00_Setup.R"))) {
  stop("Set the working directory to the project folder (Chapter2_Pixels).", call. = FALSE)
}

scripts <- c("02_Validate_Face_Verification.R",
             "03_Classify_PQs.R",
             "04_Build_MP_Dataset.R",
             "05_Build_Congruence_Sample.R",
             "06_Results.R",
             "07_Appendix.R",
             "08_Robustness_Strict_PQs.R",
             "09_Robustness_All_Images.R")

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