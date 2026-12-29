# Robustness check: strict definition of women-specific PQs. A dictionary-coded
# PQ is kept only if it names women or an explicitly gendered topic, or concerns
# a clearly female-dominated occupation.

# - Outputs/Results/Strict_PQ_shares_by_MP.csv
# - Tables/Table_A.5_Strict_PQ_Robustness.docx

source(file.path("Scripts", "00_Setup.R"))

gendered <- regex(paste0(
  "\\bwom[ae]n\\b|\\bgirls?\\b|\\bmothers?\\b|maternity|pregnan|abortion|menopaus|",
  "endometriosis|cervical|breast cancer|ovarian|domestic abuse|domestic violence|",
  "sexual (violence|assault|harassment|offen)|\\brape\\b|misogyn|femicide|stalking|",
  "coercive control|controlling behaviour|gender pay|equal pay|paternity|",
  "parental leave|single parent|eating disorder|postnatal|perinatal|miscarriage|",
  "\\bbab(y|ies)\\b|healthy start|childcare|child care|period product|sanitary|",
  "\\bivf\\b|fertility|female genital|\\bfgm\\b|suffrag|international women|\\bwidow"),
  ignore_case = TRUE)

workforce <- regex(paste0(
  "\\bnurs(e|es|ing)\\b|midwi|\\bteachers?\\b|teaching assistant|classroom assistant|",
  "care workers?|social care (staff|workforce|workers?)|early years|health visitor|",
  "social workers?|childminder|nursery"),
  ignore_case = TRUE)

pqs <- read_delim(file.path(dict_dir, "Classified_PQs.csv"), delim = ";", show_col_types = FALSE) %>%
  mutate(ws_dict = as.logical(ws_dict)) %>%
  filter(as.Date(dateTabled) >= win_start, as.Date(dateTabled) <= win_end) %>%
  mutate(txt    = paste(heading, questionText),
         strict = ws_dict & (str_detect(txt, gendered) | str_detect(txt, workforce)))

cat("Dictionary-coded PQs:", sum(pqs$ws_dict), "| kept under the strict definition:", sum(pqs$strict),
    sprintf("(%.0f%%)\n", 100 * sum(pqs$strict) / sum(pqs$ws_dict)))

mps <- read_delim(file.path(input_dir, "UK_Scatter.csv"), delim = ";",
                  locale = locale(decimal_mark = ","), show_col_types = FALSE)

d <- mps %>%
  inner_join(pqs %>% group_by(askingMemberId) %>% summarise(n_pqs = n(), n_strict = sum(strict)),
             by = c("parl_id" = "askingMemberId")) %>%
  mutate(sub_broad    = prop_women_pq,
         sub_strict   = n_strict / n_pqs,
         group_strict = congruence_groups(prop_female_visual, sub_strict))

stopifnot(nrow(d) == nrow(mps), all(d$n_pqs == d$total_pqs))

# Independents have no party-commitment code
d_party <- d %>% filter(!is.na(party_commitment))

compare <- function(var) {
  ct <- cor.test(d$prop_female_visual, d[[var]])
  list(r        = unname(ct$estimate), p_r = ct$p.value,
       women    = 100 * mean(d[[var]][d$gender_pol == "F"]),
       men      = 100 * mean(d[[var]][d$gender_pol == "M"]),
       p_gender = t.test(d[[var]] ~ d$gender_pol)$p.value,
       high     = 100 * mean(d_party[[var]][d_party$party_commitment == "High commitment"]),
       low      = 100 * mean(d_party[[var]][d_party$party_commitment == "Low commitment"]),
       p_party  = t.test(d_party[[var]] ~ d_party$party_commitment)$p.value,
       median   = 100 * median(d[[var]]))
}
broad  <- compare("sub_broad")
strict <- compare("sub_strict")
str(list(broad = broad, strict = strict))

n_change <- sum(as.character(d$group) != as.character(d$group_strict))
print(table(broad = str_sub(d$group, 1, 7), strict = str_sub(d$group_strict, 1, 7)))
cat("MPs who change group:", n_change, "of", nrow(d), "\n")

cat("\nShare of women MPs per group, broad vs. strict:\n")
print(round(100 * cbind(broad  = prop.table(table(d$group, d$gender_pol), 1)[, "F"],
                        strict = prop.table(table(d$group_strict, d$gender_pol), 1)[, "F"]), 1))

rho <- cor.test(d$sub_broad, d$sub_strict, method = "spearman", exact = FALSE)
cat(sprintf("Spearman rank correlation, broad vs. strict: rho = %.2f\n", unname(rho$estimate)))


# Table A.5 -------------------------------------------------------------------------------

column <- function(x) c(
  sprintf("%s (%s)", fmt_nz(x$r), fmt_p_eq(x$p_r)),
  fmt_pct(x$women), fmt_pct(x$men),
  sprintf("%s points (%s)", fmt_num(x$women - x$men, 1), fmt_p_eq(x$p_gender)),
  fmt_pct(x$high), fmt_pct(x$low),
  sprintf("%s points (%s)", fmt_num(x$high - x$low, 1), fmt_p_eq(x$p_party)),
  fmt_pct(x$median))

table_A.5 <- tibble(
  ` ` = c("Correlation, visual and substantive representation",
          "Women-specific share: women MPs", "Women-specific share: men MPs",
          "Difference by MP gender",
          "Women-specific share: high-commitment parties", "Women-specific share: low-commitment parties",
          "Difference by party commitment",
          "Median MP's women-specific share",
          "MPs who change congruence group"),
  `Broad (main analysis)` = c(column(broad), "—"),
  `Strict (robustness)`   = c(column(strict),
                              sprintf("%d of %d (%.0f%%)", n_change, nrow(d), 100 * n_change / nrow(d))))
print(table_A.5)

write_tables("Table_A.5_Strict_PQ_Robustness.docx",
             make_table(table_A.5,
                        caption = "Main Results under the Broad and the Strict Definition of Women-Specific PQs",
                        note    = sprintf(paste0(
                          "N = %d MPs with both measures available. Party comparisons exclude the %d Independent ",
                          "MPs (n = %d: %d high-commitment, %d low-commitment). Shares are means across MPs. ",
                          "p-values from Pearson correlations and Welch t-tests. Rank correlation between the ",
                          "broad and the strict share: Spearman's ρ = %s."),
                          nrow(d), nrow(d) - nrow(d_party), nrow(d_party),
                          sum(d_party$party_commitment == "High commitment"),
                          sum(d_party$party_commitment == "Low commitment"),
                          fmt_nz(unname(rho$estimate), 2))))

write_csv(d %>% select(parl_id, firstName_pol, lastName_pol, gender_pol, party, party_commitment,
                       prop_female_visual, total_pqs, sub_broad, n_strict, sub_strict, group, group_strict),
          file.path(results_dir, "Strict_PQ_shares_by_MP.csv"))
