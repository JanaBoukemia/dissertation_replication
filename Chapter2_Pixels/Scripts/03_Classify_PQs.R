# Classifies written PQs as women-specific with the seeded dictionary and validates the classification.
# - Results/R_dictionary_validation.csv (Table A.4),
# - Results/Dictionary_Errors_Development.xlsx
# - Dictionary/Classified_PQs.csv,

source(file.path("Scripts", "00_Setup.R"))
library(readxl)
library(writexl)
library(yaml)

# Classification -------------------------------------------------------------------

# Terms match at the start of a word and as stems ("pregnan" matches
# "pregnancy", but "rape" does not match "therapeutic").
match_category <- function(text, terms) {
  escaped <- str_replace_all(terms, "([.\\\\+*?\\[\\]\\(\\)\\{\\}|^$])", "\\\\\\1")
  str_detect(text, paste0("(?i)\\b(?:", paste(escaped, collapse = "|"), ")"))
}

classify_ws <- function(df, dict) {
  txt <- df$questionText
  # The addressee "Minister for Women and Equalities" names the minister, not
  # the subject of the question
  txt <- str_remove_all(txt, "(?i)Minister (of State )?for Women and Equalities|Minister for Women")
  # References to earlier questions by title ("the Answer of 20 January 2023 to
  # Question 125287 on Rape: Prosecutions") do not count
  txt <- str_remove_all(txt, regex(paste0("answers? of [^,;?]{1,40}? to (written )?questions? [0-9]+",
                                          "( and [0-9]+)?( on [^,;?]+)?"), ignore_case = TRUE))

  cats    <- names(dict)
  matches <- as.data.frame(sapply(cats, function(cat) match_category(txt, dict[[cat]])))
  hit <- function(pattern, except = character(0)) {
    cols <- setdiff(grep(pattern, cats, value = TRUE), except)
    if (length(cols) == 0) return(rep(FALSE, nrow(df)))
    rowSums(matches[, cols, drop = FALSE]) > 0
  }
  neg <- function(name) if (name %in% cats) matches[[name]] else rep(FALSE, nrow(df))

  cat_1_3 <- hit("^cat(1|2|3)")

  # Food prices count only in a household context
  food_only <- neg("cat3_food_affordability") & !hit("^cat(1|2|3)", "cat3_food_affordability")
  cat_1_3   <- cat_1_3 & !(food_only & neg("neg_food_market"))

  # Housing and employment questions about male-majority groups (veterans,
  # armed forces) do not count
  housing_only <- neg("cat3_employment_housing") & !hit("^cat(1|2|3)", "cat3_employment_housing")
  cat_1_3      <- cat_1_3 & !(housing_only & neg("neg_male_groups"))

  # Requests for figures broken down by sex do not count when "women" or
  # "girls" is the only match
  sex_breakdown <- str_detect(txt, regex(paste0(
    "\\(\\w+\\)\\s*(men|males?|boys)\\s*,?\\s*(and|or)?\\s*\\(\\w+\\)\\s*(women|females?|girls)|",
    "\\(\\w+\\)\\s*(women|females?|girls)\\s*,?\\s*(and|or)?\\s*\\(\\w+\\)\\s*(men|males?|boys)"),
    ignore_case = TRUE))
  cat2_only <- neg("cat2_women_as_subject") & !hit("^cat(1|3)")
  cat_1_3   <- cat_1_3 & !(sex_breakdown & cat2_only)

  # Reproductive terms used for animals do not count
  repro_only <- neg("cat1_reproductive_health") & !hit("^cat(1|2|3)", "cat1_reproductive_health")
  cat_1_3    <- cat_1_3 & !(repro_only & neg("neg_animals"))

  # Category 4: female-dominated workforces; school and hospital buildings do
  # not count when the question concerns pupils' learning or exams
  cat_4 <- (hit("^cat4", "cat4_workplaces") |
              (neg("cat4_workplaces") & !neg("neg_students_learning"))) &
    !neg("neg_male_dominated_sectors")

  (cat_1_3 | cat_4) & !neg("neg_generic_equalities") & !neg("neg_veterinary")
}

dict <- read_yaml(file.path(dict_dir, "women_specific_dictionary_v6.yml"))
stopifnot(all(lengths(dict) > 0))   # an empty category would match every question

pqs <- read.csv2(file.path(dict_dir, "Full_PQs_2022_2024.csv"))
pqs$ws_dict <- classify_ws(pqs, dict)
pqs$session <- if_else(as.Date(pqs$dateTabled) <= as.Date("2023-10-26"), "2022-23", "2023-24")

cat(sprintf("Share flagged as women-specific: %.3f\n", mean(pqs$ws_dict)))
print(pqs %>% group_by(session) %>% summarise(n = n(), ws = sum(ws_dict), rate = mean(ws_dict)))

# Development data (not reported as validation) -------------------------------------

compute_metrics <- function(predicted, manual, label) {
  tp <- sum(predicted & manual == 1); fp <- sum(predicted & manual == 0)
  fn <- sum(!predicted & manual == 1)
  cat(sprintf("%s: precision %.3f, recall %.3f\n", label, tp / (tp + fp), tp / (tp + fn)))
}

coded <- read_excel(file.path(dict_dir, "Coding_Sample_PQs.xlsx"))
coded$ws_dict <- classify_ws(coded, dict)
compute_metrics(coded$ws_dict, coded$women_specific_manual, "Development data (1,000 questions)")

write_xlsx(list(
  false_positives = coded[coded$ws_dict & coded$women_specific_manual == 0, c("id", "heading", "questionText")],
  false_negatives = coded[!coded$ws_dict & coded$women_specific_manual == 1, c("id", "heading", "questionText")]),
  file.path(results_dir, "Dictionary_Errors_Development.xlsx"))

# Stratified samples ------------------------------------------------------------------
# Precision comes from the flagged stratum. Recall weights both strata by their
# size in the corpus. 95% Wilson intervals.

wilson <- function(k, n, z = 1.96) {
  p <- k / n; d <- 1 + z^2 / n
  c((p + z^2 / (2 * n) - z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / d,
    (p + z^2 / (2 * n) + z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / d)
}

evaluate_stratified <- function(val, pool, label) {
  val <- merge(val[, c("id", "ws_hand")], pool[, c("id", "heading", "ws_dict")], by = "id")
  n_f <- sum(val$ws_dict); n_u <- sum(!val$ws_dict)
  k_f <- sum(val$ws_hand[val$ws_dict] == 1); k_u <- sum(val$ws_hand[!val$ws_dict] == 1)
  N_f <- sum(pool$ws_dict); N_u <- sum(!pool$ws_dict)
  recall <- function(p, m) p * N_f / (p * N_f + m * N_u)
  prec <- k_f / n_f; miss <- k_u / n_u
  ci_p <- wilson(k_f, n_f); ci_m <- wilson(k_u, n_u)
  out <- data.frame(sample = label, n_flagged = n_f, n_unflagged = n_u,
                    precision = prec, precision_lo = ci_p[1], precision_hi = ci_p[2],
                    miss = miss, recall = recall(prec, miss),
                    recall_lo = recall(prec, ci_m[2]), recall_hi = recall(prec, ci_m[1]))
  cat(sprintf("%s: precision %.3f [%.3f, %.3f] (n flagged = %d) | estimated recall %.3f [%.3f, %.3f]\n",
              label, prec, ci_p[1], ci_p[2], n_f, out$recall, out$recall_lo, out$recall_hi))
  out
}

session_2324 <- pqs[pqs$session == "2023-24", ]
evaluate_stratified(read.csv2(file.path(dict_dir, "Validation_Sample_PQs_2023_24.csv")),
                    session_2324, "Development sample 1")
evaluate_stratified(read.csv2(file.path(dict_dir, "Validation_Sample_PQs_2023_24_v2.csv")),
                    session_2324, "Development sample 2")

# Validation sample (Table A.4) ---------------------------------------------------------
# 400 questions from the full period, none used in development, drawn once
# with stratification on the flags of dictionary version 5 (150 flagged, 250
# not flagged) and coded by hand without knowledge of the dictionary's decision.

final_file <- file.path(dict_dir, "Validation_Sample_PQs_final.csv")
if (!file.exists(final_file)) {
  used <- c(coded$id,
            read.csv2(file.path(dict_dir, "Validation_Sample_PQs_2023_24.csv"))$id,
            read.csv2(file.path(dict_dir, "Validation_Sample_PQs_2023_24_v2.csv"))$id)
  pool <- pqs[!pqs$id %in% used, ]
  set.seed(2026)
  final_sample <- rbind(pool[pool$ws_dict, ][sample(sum(pool$ws_dict), 150), ],
                        pool[!pool$ws_dict, ][sample(sum(!pool$ws_dict), 250), ])
  final_sample <- final_sample[sample(nrow(final_sample)), c("id", "dateTabled", "heading", "questionText")]
  final_sample$ws_hand <- NA
  write.csv2(final_sample, final_file, row.names = FALSE)
  stop("Validation sample drawn. Code ws_hand by hand, then run this script again.")
}

val <- read.csv2(final_file)
stopifnot(!anyNA(val$ws_hand))

validation <- rbind(
  evaluate_stratified(val, pqs, "Full period"),
  evaluate_stratified(val[val$id %in% pqs$id[pqs$session == "2022-23"], ],
                      pqs[pqs$session == "2022-23", ], "2022-23 session"),
  evaluate_stratified(val[val$id %in% session_2324$id, ], session_2324, "2023-24 session"))
write.csv2(validation, file.path(results_dir, "R_dictionary_validation.csv"), row.names = FALSE)

write.csv2(select(pqs, -session), file.path(dict_dir, "Classified_PQs.csv"), row.names = FALSE)
