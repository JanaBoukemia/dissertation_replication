# Collects all written questions tabled in the House of Commons between
# 10 May 2022 and 30 May 2024 from the UK Parliament Written Questions API.
# - Dictionary/Full_PQs_2022_2024.csv

# 00_Run_All.R does not run this script, because the output file is part of the replication data.

source(file.path("Scripts", "00_Setup.R"))
library(httr)
library(jsonlite)

api  <- "https://questions-statements-api.parliament.uk/api/writtenquestions/questions"
take <- 100

get_json <- function(url, query = list(), tries = 6) {
  for (i in seq_len(tries)) {
    r <- try(GET(url, query = query, timeout(120)), silent = TRUE)
    if (!inherits(r, "try-error") && status_code(r) == 200) {
      return(fromJSON(content(r, as = "text", encoding = "UTF-8"), simplifyVector = FALSE))
    }
    Sys.sleep(5 * i)
  }
  NULL
}

# 1. Collect day by day ----------------------------------------------------------
# Paging through the whole period fails for large offsets, so each day is
# requested separately and saved once complete. A rerun only fetches missing days.
day_dir <- file.path(dict_dir, "PQ_2022_24_days")
dir.create(day_dir, showWarnings = FALSE)
days <- seq(win_start, win_end, by = "day")

fetch_day <- function(d) {
  out  <- list()
  skip <- 0
  repeat {
    x <- get_json(api, list(tabledWhenFrom = as.character(d), tabledWhenTo = as.character(d),
                            house = "Commons", take = take, skip = skip))
    if (is.null(x)) return(NULL)
    out  <- c(out, x$results)
    skip <- skip + take
    if (skip >= x$totalResults) break
    Sys.sleep(0.3)
  }
  out
}

for (d in as.character(days)) {
  f <- file.path(day_dir, paste0(d, ".rds"))
  if (file.exists(f)) next
  res_d <- fetch_day(as.Date(d))
  if (is.null(res_d)) { message(d, ": failed"); next }
  saveRDS(res_d, f)
}

day_files <- file.path(day_dir, paste0(days, ".rds"))
if (!all(file.exists(day_files))) {
  print(days[!file.exists(day_files)])
  stop("Some days failed. Run the script again; finished days are skipped.")
}

res <- unlist(lapply(day_files, readRDS), recursive = FALSE)
n_total <- get_json(api, list(tabledWhenFrom = as.character(win_start),
                              tabledWhenTo = as.character(win_end),
                              house = "Commons", take = 1))$totalResults
cat("Collected:", length(res), "| API total:", n_total, "\n")

val <- function(x, f) { v <- x$value[[f]]; if (is.null(v)) NA else v }

pqs <- tibble(
  id                = sapply(res, val, "id"),
  uin               = sapply(res, val, "uin"),
  dateTabled        = substr(sapply(res, val, "dateTabled"), 1, 10),
  askingMemberId    = sapply(res, val, "askingMemberId"),
  answeringBodyName = sapply(res, val, "answeringBodyName"),
  heading           = sapply(res, val, "heading"),
  questionText      = sapply(res, val, "questionText"),
  isWithdrawn       = sapply(res, val, "isWithdrawn")
) %>%
  distinct(id, .keep_all = TRUE)

# 2. Complete shortened texts ------------------------------------------------------
# The list endpoint can cut long texts. Texts that end in an ellipsis, or that
# share an unusually frequent length (a cut at a fixed number of characters),
# are fetched again from the single-question endpoint. Where an earlier
# collection (Full_PQs.csv) holds a longer text, that text is used instead.
pqs$nchar <- nchar(pqs$questionText)
len_counts <- table(pqs$nchar[pqs$nchar > 150])
spike_len  <- as.numeric(names(which.max(len_counts)))
cut_at     <- if (max(len_counts) > 0.01 * nrow(pqs)) spike_len - 3 else Inf

old_file <- file.path(dict_dir, "Full_PQs.csv")
use_old  <- rep(FALSE, nrow(pqs))
if (file.exists(old_file)) {
  old_pq  <- read.csv2(old_file)
  old_txt <- setNames(as.character(old_pq$questionText), old_pq$id)
  m       <- match(as.character(pqs$id), names(old_txt))
  use_old <- !is.na(m) & nchar(old_txt[m]) > pqs$nchar
  pqs$questionText[use_old] <- old_txt[m][use_old]
}

short <- which(!use_old & (grepl("(\\.\\.\\.|…)\\s*$", pqs$questionText) | pqs$nchar >= cut_at))
cat("Texts to complete:", length(short), "\n")

full_file <- file.path(dict_dir, "PQ_2022_24_fulltexts.rds")
full_txt  <- if (file.exists(full_file)) readRDS(full_file) else list()
for (i in short) {
  key <- as.character(pqs$id[i])
  if (!is.null(full_txt[[key]])) next
  d <- get_json(paste0(api, "/", pqs$id[i]))
  if (!is.null(d) && !is.null(d$value$questionText)) full_txt[[key]] <- d$value$questionText
  if (length(full_txt) %% 500 == 0) saveRDS(full_txt, full_file)
  Sys.sleep(0.2)
}
saveRDS(full_txt, full_file)
hit <- as.character(pqs$id) %in% names(full_txt)
pqs$questionText[hit] <- unlist(full_txt[as.character(pqs$id[hit])])

pqs <- pqs %>%
  mutate(questionText = gsub("<[^>]+>", " ", questionText),
         questionText = gsub("\\s+", " ", trimws(questionText)))

# 3. Write ----------------------------------------------------------------------
# Withdrawn questions were not put to the government and are often tabled again
# in corrected form, so they are excluded.
out <- pqs %>%
  filter(!(isWithdrawn %in% TRUE)) %>%
  select(id, uin, dateTabled, askingMemberId, answeringBodyName, heading, questionText) %>%
  arrange(dateTabled, id)

cat("Written:", nrow(out), "questions,", min(out$dateTabled), "to", max(out$dateTabled), "\n")
write.csv2(out, file.path(dict_dir, "Full_PQs_2022_2024.csv"), row.names = FALSE)
