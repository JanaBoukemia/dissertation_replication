# Case Selection: Similarity to Switzerland: Paired Cohen's d between the selected stimuli
# Outputs: Table C.1
# - Outputs/Results/Similarity_to_CH.csv
# - Outputs/Tables/Table_C.1_Case_Selection.docx

source(file.path("Scripts", "00_Setup.R"))   # make_table(), write_tables()

# Data ----------------------------------------------------------------------

# Sources: see Table C.1
countries <- data.frame(
  country  = c("CH",  "AT",  "DE",  "DK",  "ES",  "FR",  "GB",  "IT",  "NL"),
  wage     = c(11.1,  12.0,  14.2,   5.4,   6.2,   6.2,  13.3,   4.1,   6.1),
  unpaid   = c(47.8,  71.2,  61.3,  30.6,  97.9,  65.9,  77.9, 133.6,  55.2),
  leave    = c( 7.8,  16.0,  14.0,  10.6,  14.4,  16.0,  11.7,  17.4,  16.0),
  enrol    = c( 0.0,  21.4,  39.6,  53.8,  41.8,    NA,  19.4,   4.8,   0.0),
  cost     = c(15,     2,     1,    10,     6,     9,    19,     0,    18),
  ftemp    = c(17,    35,    38,    72,    54,    58,    40,    38,    32),
  prolific = c(NA,   379,  4287,   161,  1831,  1512, 45529,  2479,  1660)
)

indicators <- c("wage", "unpaid", "leave", "enrol", "cost", "ftemp")


# Similarity score ------------------------------------------------------------

ch <- countries[countries$country == "CH", indicators]

distances <- sapply(indicators, function(v) {
  abs(countries[[v]] - ch[[v]]) / sd(countries[[v]], na.rm = TRUE)
})
rownames(distances) <- countries$country

similarity <- data.frame(
  country    = countries$country,
  similarity = rowMeans(distances, na.rm = TRUE),
  prolific   = countries$prolific
)
similarity <- similarity[similarity$country != "CH", ]
similarity$rank <- rank(similarity$similarity)
similarity <- similarity[order(similarity$rank), ]

print(similarity, row.names = FALSE, digits = 3)

# Robustness: enrolment -------------------------------------------------------

# Without enrolment
sim_no_enrol <- rowMeans(distances[, setdiff(indicators, "enrol")])
sort(sim_no_enrol[names(sim_no_enrol) != "CH"])

# With 2024 enrolment values
enrol_2024 <- c(CH = 0, AT = 25.09, DE = 43.05, DK = 55.78, ES = 47.95,
                FR = NA, GB = 18.84, IT = 4.67, NL = 0)

dist_2024 <- distances
dist_2024[, "enrol"] <- abs(enrol_2024[rownames(dist_2024)] - enrol_2024["CH"]) /
  sd(enrol_2024, na.rm = TRUE)

sim_2024 <- rowMeans(dist_2024, na.rm = TRUE)
sort(sim_2024[names(sim_2024) != "CH"])

# Table C.1 -------------------------------------------------------------------

fmt_dec <- function(x, digits) {
  ifelse(is.na(x), "–", ifelse(x == 0, "0", formatC(x, format = "f", digits = digits)))
}
fmt_big <- function(x) {
  ifelse(is.na(x), "–", formatC(round(x), format = "d", big.mark = ","))
}

sim_all  <- setNames(similarity$similarity[match(countries$country, similarity$country)],
                     countries$country)
rank_all <- setNames(similarity$rank[match(countries$country, similarity$country)],
                     countries$country)

rows_C.1 <- list(
  "Gender wage gap (%)"                               = fmt_dec(countries$wage, 1),
  "Unpaid labor gap (%)"                              = fmt_dec(countries$unpaid, 1),
  "Paid maternity leave (full-rate equivalent weeks)" = fmt_dec(countries$leave, 1),
  "Enrollment under 3 (%)"                            = fmt_dec(countries$enrol, 1),
  "Childcare cost (% of household disposable income)" = fmt_dec(countries$cost, 0),
  "Mothers in full-time employment (%)"               = fmt_dec(countries$ftemp, 0),
  "Similarity score"                                  = fmt_dec(sim_all, 2),
  "Rank"                                              = fmt_big(rank_all),
  "Prolific participants"                             = fmt_big(countries$prolific)
)

table_C.1 <- data.frame(Indicator = names(rows_C.1), do.call(rbind, rows_C.1),
                        row.names = NULL, check.names = FALSE)
names(table_C.1) <- c("Indicator", countries$country)

print(table_C.1, row.names = FALSE)


# Save ------------------------------------------------------------------------

write.csv(similarity[, c("country", "similarity", "rank")],
          "Outputs/Results/Similarity_to_CH.csv", row.names = FALSE)

write_tables("Table_C.1_Case_Selection.docx",
             make_table(table_C.1, "Similarity of candidate countries to Switzerland",
             ))
