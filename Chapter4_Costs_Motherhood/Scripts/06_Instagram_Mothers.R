# Case selection (Section 4.3.1): how mother MPs present their children on Instagram
# - Tables/Table_4.1_Mothers_Instagram.docx"

source(file.path("Scripts", "00_Setup.R"))

# The two coding files use different separators; take the one in the header
read_mps <- function(file) {
  path <- file.path(input_dir, "Mothers_Instagram", file)
  header <- readLines(path, n = 1, warn = FALSE, encoding = "UTF-8")
  sep <- if (lengths(gregexpr(";", header)) >= lengths(gregexpr(",", header))) ";" else ","
  d <- read.csv(path, sep = sep, stringsAsFactors = FALSE, encoding = "UTF-8")
  stopifnot(all(c("Gender", "Mother", "Shows_Child") %in% names(d)))
  d
}

mother_shares <- function(d) {
  women   <- d %>% filter(tolower(trimws(Gender)) %in% c("f", "w"))
  mothers <- women %>% filter(Mother == 1)
  if (nrow(women) == 0) stop("No women MPs found: check the Gender coding.", call. = FALSE)
  cat("MPs:", nrow(d), " women:", nrow(women), " mothers:", nrow(mothers),
      " show children:", sum(mothers$Shows_Child == 1, na.rm = TRUE), "\n")
  c(women   = 100 * nrow(women) / nrow(d),
    mothers = 100 * nrow(mothers) / nrow(women),
    shows   = 100 * sum(mothers$Shows_Child == 1, na.rm = TRUE) / nrow(mothers))
}

ch <- mother_shares(read_mps("CH_2024.csv"))
de <- mother_shares(read_mps("DE_2025.csv"))

pct <- function(x, digits) paste0(formatC(x, format = "f", digits = digits), "%")
table_4.1 <- tibble(
  Metric      = c("Women as share of MPs",
                  "Share of women MPs who are mothers",
                  "Mother MPs who show children on Instagram at least once"),
  Switzerland = c(pct(ch["women"], 1), pct(ch["mothers"], 1), pct(ch["shows"], 0)),
  Germany     = c(pct(de["women"], 1), pct(de["mothers"], 1), pct(de["shows"], 0))
)
print(table_4.1)

write_tables("Table_4.1_Mothers_Instagram.docx",
             make_table(table_4.1, "Maternal self-presentation on Instagram, Swiss and German MPs",
                        labels = list(Metric = "")))
