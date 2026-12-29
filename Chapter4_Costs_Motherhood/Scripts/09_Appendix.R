# Appendix Tables 
# - Tables/Table_C.4_Party_Label.docx
# - Tables/Table_C.5_Single_Warmth_Items.docx
# - Tables/Table_C.6_Country_Interaction.docx
# - Tables/Table_C.7_Covariates.docx
# - Tables/Table_C.8_Mediation_Covariates.docx
# - Tables/Table_C.9_Viability_Items.docx
# - Tables/Table_C.10_Issue_Competence.docx
# - Tables/Table_C.11_Respondent_Gender.docx
# - Tables/Table_C.12_Familiarity_Descriptives.docx
# - Tables/Table_C.13_Familiarity_Subgroups.docx
# - Tables/Table_C.14_Parental_Status.docx
# - Tables/Table_C.15_Ideology.docx
# - Tables/Table_C.16_Gender_Attitudes_CH.docx
# - Tables/Table_C.17_Gender_Attitudes_DE.docx

source(file.path("Scripts", "00_Setup.R"))
library(mediation)

CH <- load_country("CH")
DE <- load_country("DE")
CH_img <- images_only(CH)
DE_img <- images_only(DE)

terms_main <- c(condmat = "Maternal appeal (home)", condmat_work = "Maternal appeal (work)",
                condfem = "Feminine image")
ref_note <- "OLS coefficients, standard errors in parentheses. Reference category: masculine image."
four_cols <- list(Term = "", W_CH = "Warmth", C_CH = "Competence", W_DE = "Warmth", C_DE = "Competence")

# Warmth and competence models in both countries, columns W_CH, C_CH, W_DE, C_DE
by_country <- function(rhs, data_ch = CH_img, data_de = DE_img) {
  list(W_CH = lm(as.formula(paste("warmth ~", rhs)), data = data_ch),
       C_CH = lm(as.formula(paste("competence ~", rhs)), data = data_ch),
       W_DE = lm(as.formula(paste("warmth ~", rhs)), data = data_de),
       C_DE = lm(as.formula(paste("competence ~", rhs)), data = data_de))
}


# Table C.4: Party label, Germany only -----------------------------------
# Each appeal compared with the masculine image under the SPD and the CDU label

party_model <- function(treat, name) {
  d <- DE %>% filter(cond %in% c(treat, "masc"))
  d[[name]] <- as.numeric(d$cond == treat)
  lm(as.formula(paste("viability ~", name, "* d_cdu")), data = d)
}
party_models <- list(Home = party_model("mat", "home"), Work = party_model("mat_work", "work"))
party_terms <- c(home = "Maternal appeal (home)", work = "Maternal appeal (work)", d_cdu = "CDU label",
                 "home:d_cdu" = "Home × CDU", "work:d_cdu" = "Work × CDU")

write_tables("Table_C.4_Party_Label.docx",
             reg_ft(party_models, party_terms, "Party-label moderation check (Germany only)",
                    note = paste("Outcome: viability. OLS coefficients, standard errors in parentheses.",
                                 "Each model compares one maternal appeal with the masculine image.",
                                 "CDU label: 1 = CDU, 0 = SPD. Switzerland had no party manipulation.",
                                 stars_note),
                    labels = list(Term = "", Home = "Home model", Work = "Work model")))


# Table C.5: Single warmth items --------------------------------------------

item_models <- list(Warm_CH  = lm(warm ~ cond, data = CH_img),  Like_CH  = lm(symp ~ cond, data = CH_img),
                    Trust_CH = lm(trust ~ cond, data = CH_img), Warm_DE  = lm(warm ~ cond, data = DE_img),
                    Like_DE  = lm(symp ~ cond, data = DE_img),  Trust_DE = lm(trust ~ cond, data = DE_img))

write_tables("Table_C.5_Single_Warmth_Items.docx",
             reg_ft(item_models, terms_main, "Regressions with single warmth items",
                    note = paste(ref_note, "Items on 1–7 scales.", stars_note),
                    labels = list(Term = "", Warm_CH = "Warm", Like_CH = "Likeable", Trust_CH = "Trustworthy",
                                  Warm_DE = "Warm", Like_DE = "Likeable", Trust_DE = "Trustworthy")) %>%
               spanner(c("", "Switzerland", "Germany"), c(1, 3, 3)))


# Table C.6: Country difference in competence effects ----------------------

pooled <- bind_rows(CH_img %>% mutate(country = "CH"), DE_img %>% mutate(country = "DE")) %>%
  mutate(country = factor(country, levels = c("CH", "DE")))

write_tables("Table_C.6_Country_Interaction.docx",
             reg_ft(list(Competence = lm(competence ~ cond * country, data = pooled)),
                    c(terms_main, countryDE = "Germany (vs. Switzerland)",
                      "condmat:countryDE" = "Home × Germany", "condmat_work:countryDE" = "Work × Germany",
                      "condfem:countryDE" = "Feminine × Germany"),
                    "Country comparison of competence effects (pooled interaction)",
                    note = paste("Outcome: competence. OLS coefficients, standard errors in parentheses.",
                                 "Reference category: masculine image, Switzerland.", stars_note)))

m_C.6 <- lm(competence ~ cond * country, data = pooled)

broom::tidy(m_C.6) %>%
  dplyr::filter(term != "(Intercept)") %>%
  dplyr::mutate(b = sprintf("%.2f", estimate),
                p = ifelse(p.value < .001, "< .001",
                           sub("^0", "", sprintf("%.3f", p.value)))) %>%
  dplyr::select(term, b, p)

# Table C.7: Sociodemographic covariates ----------------------------------

terms_cov <- c(terms_main, female = "Woman respondent", age = "Age", matura = "Matura/Abitur or higher",
               ideology_c = "Ideology (centred)")
cov_models <- by_country("cond + female + age + matura + ideology_c")

write_tables("Table_C.7_Covariates.docx",
             reg_ft(cov_models, terms_cov, "Main analysis with sociodemographic covariates",
                    note = paste(ref_note, "Ideology: left-right self-placement, mean-centred,",
                                 "higher = further right.", stars_note),
                    labels = four_cols) %>%
               spanner(c("", "Switzerland", "Germany"), c(1, 2, 2)))
library(broom)
purrr::map_dfr(cov_models, tidy, .id = "model") %>%
  dplyr::filter(term != "(Intercept)") %>%
  dplyr::mutate(b = sprintf("%.2f", estimate),
                p = ifelse(p.value < .001, "< .001",
                           sub("^0", "", sprintf("%.3f", p.value)))) %>%
  dplyr::select(model, term, b, p) %>%
  print(n = Inf)

# Table C.8: Mediation with covariates -------------------------------------

covariates <- "female + age + matura + ideology_c"
run_cov_mediation <- function(country, setting) {
  treat <- if (setting == "home") "mat" else "mat_work"
  d <- (if (country == "CH") CH else DE) %>%
    filter(cond %in% c(treat, "masc", "fem")) %>%
    mutate(treat = as.numeric(cond == treat))
  m_m <- eval(bquote(lm(.(as.formula(paste("warmth ~ treat +", covariates))), data = d)))
  m_y <- eval(bquote(lm(.(as.formula(paste("viability ~ treat + warmth +", covariates))), data = d)))
  med <- mediate(m_m, m_y, treat = "treat", mediator = "warmth",
                 boot = TRUE, sims = 5000, boot.ci.type = "bca")
  tibble(country, setting, n = nobs(m_y), acme_cov = med$d.avg, ade_cov = med$z.avg)
}

set.seed(42)
mediation_cov <- expand_grid(country = c("CH", "DE"), setting = c("home", "work")) %>%
  pmap_dfr(run_cov_mediation)

main_med <- read.csv(file.path(results_dir, "Mediation_main.csv")) %>% filter(mediator == "warmth")
table_C.8 <- main_med %>%
  inner_join(mediation_cov, by = c("country", "setting")) %>%
  transmute(Model = paste0(country_names[country], ", ", setting),
            ACME = fmt_num(acme), ACME_cov = fmt_num(acme_cov),
            ADE  = fmt_num(ade),  ADE_cov  = fmt_num(ade_cov))
print(table_C.8)

write_tables("Table_C.8_Mediation_Covariates.docx",
             make_table(table_C.8, "Mediation with sociodemographic covariates",
                        labels = list(ACME = "ACME (no cov.)", ACME_cov = "ACME (with cov.)",
                                      ADE = "ADE (no cov.)", ADE_cov = "ADE (with cov.)"),
                        note = paste("Mediator: warmth. Covariates in the mediator and the outcome model:",
                                     "respondent gender, age, Matura/Abitur or higher, ideology.",
                                     "Estimates without covariates as in Table 4.7.",
                                     "Bootstrapping with 5,000 resamples.")))


# Table C.9: Single viability items -----------------------------------------

viab_items <- c(qual = "Qualification", time = "Time", comm = "Commitment")
table_C.9 <- imap_dfr(viab_items, function(item_label, item) {
  models <- list(CH = lm(as.formula(paste(item, "~ cond")), data = CH_img),
                 DE = lm(as.formula(paste(item, "~ cond")), data = DE_img))
  reg_table(models, terms_main) %>%
    mutate(Item = if_else(row_number() == 1, item_label, ""), .before = 1)
})

write_tables("Table_C.9_Viability_Items.docx",
             make_table(table_C.9, "Single viability items",
                        note = paste(ref_note, "Items on 1–7 scales.", stars_note),
                        labels = list(Term = "", CH = "Switzerland", DE = "Germany")) %>%
               rule_below(c(5, 10)))

# Table C.10: Issue-specific competence, Switzerland ----------------------
# Maternal appeal at home compared with the masculine and feminine images combined

CH_iss <- CH %>% filter(cond %in% c("mat", "masc", "fem")) %>% mutate(mat = as.numeric(cond == "mat"))
issues <- c(iss_healthcare = "Healthcare (soft)", iss_childcare = "Childcare (soft)",
            iss_education  = "Education (soft)",  iss_social    = "Social policy (soft)",
            iss_finance    = "Finance (hard)",    iss_defense   = "Defense (hard)")
table_C.10 <- imap_dfr(issues, function(label, v) {
  s <- summary(lm(as.formula(paste(v, "~ mat")), data = CH_iss))$coefficients["mat", ]
  tibble(Issue = label, b = paste0(fmt_num(s[["Estimate"]]), stars(s[["Pr(>|t|)"]])),
         SE = fmt_num(s[["Std. Error"]]), p = fmt_p(s[["Pr(>|t|)"]]))
})

write_tables("Table_C.10_Issue_Competence.docx",
             make_table(table_C.10, "Issue-specific competence (Switzerland)",
                        labels = list(Issue = "Issue domain"),
                        note = paste("OLS coefficient of the maternal appeal at home, compared with the",
                                     "masculine and feminine images combined. Outcome: issue-specific",
                                     "competence (0–100).", stars_note)) %>%
               italic(j = c("b", "SE", "p"), part = "header"))

imap_dfr(issues, function(label, v) {
  s <- summary(lm(as.formula(paste(v, "~ mat")), data = CH_iss))$coefficients["mat", ]
  tibble(Issue = label,
         b = sprintf("%.2f", s[["Estimate"]]),
         p = ifelse(s[["Pr(>|t|)"]] < .001, "< .001",
                    sub("^0", "", sprintf("%.3f", s[["Pr(>|t|)"]]))))
})

# Table C.11: Respondent gender -------------------------------------------

write_tables("Table_C.11_Respondent_Gender.docx",
             reg_ft(by_country("cond * female"),
                    c(terms_main, female = "Woman respondent", "condmat:female" = "Home × Woman",
                      "condmat_work:female" = "Work × Woman", "condfem:female" = "Feminine × Woman"),
                    "Respondent gender as a moderator",
                    note = paste(ref_note, "Reference respondents: men.", stars_note),
                    labels = four_cols) %>%
               spanner(c("", "Switzerland", "Germany"), c(1, 2, 2)))


# Tables C.12 and C.13: Familiarity with Sarah Wyss -----------------

CH_img <- CH_img %>% mutate(familiar = if_else(familiar_any == 1, "Familiar", "Unfamiliar"))
n_fam <- table(CH_img$familiar)
print(n_fam)

table_C.12 <- map_dfr(c("Unfamiliar", "Familiar"), function(g) {
  CH_img %>%
    filter(familiar == g) %>%
    mutate(cond = factor(cond, levels = c("mat", "mat_work", "fem", "masc"))) %>%
    group_by(cond) %>%
    summarise(N = fmt_int(n()), Warmth = fmt_msd(warmth), Competence = fmt_msd(competence),
              Viability = fmt_msd(viability), .groups = "drop") %>%
    transmute(Condition = cond_labels[as.character(cond)], N, Warmth, Competence, Viability) %>%
    { bind_rows(tibble(Condition = paste(g, "with Sarah Wyss")), .) }
}) %>%
  mutate(across(everything(), ~ replace_na(.x, "")))

write_tables("Table_C.12_Familiarity_Descriptives.docx",
             make_table(table_C.12, "Descriptive means by familiarity group (Switzerland)",
                        note = paste("Means on 1–7 scales, standard deviations in parentheses.",
                                     "Familiar: respondents who said they knew Sarah Wyss, whether or",
                                     "not they named her party correctly.")) %>%
               bold(i = which(table_C.12$N == ""), part = "body") %>%
               italic(j = "N", part = "header"))

fam_models <- map(c(U = "Unfamiliar", F = "Familiar"), function(g) {
  d <- CH_img %>% filter(familiar == g)
  list(W = lm(warmth ~ cond, data = d), C = lm(competence ~ cond, data = d),
       V = lm(viability ~ cond, data = d))
})
fam_models <- list(W_U = fam_models$U$W, C_U = fam_models$U$C, V_U = fam_models$U$V,
                   W_F = fam_models$F$W, C_F = fam_models$F$C, V_F = fam_models$F$V)

write_tables("Table_C.13_Familiarity_Subgroups.docx",
             reg_ft(fam_models, terms_main, "Subgroup analysis by familiarity group (Switzerland)",
                    note = paste(ref_note, "Results for the familiar group are exploratory.", stars_note),
                    labels = list(Term = "", W_U = "Warmth", C_U = "Competence", V_U = "Viability",
                                  W_F = "Warmth", C_F = "Competence", V_F = "Viability")) %>%
               spanner(c("", paste0("Unfamiliar (N = ", fmt_int(n_fam[["Unfamiliar"]]), ")"),
                         paste0("Familiar (N = ", fmt_int(n_fam[["Familiar"]]), ")")), c(1, 3, 3)))

library(broom)
purrr::map_dfr(fam_models, tidy, .id = "model") %>%
  dplyr::filter(term != "(Intercept)") %>%
  dplyr::mutate(b = sprintf("%.2f", estimate),
                p = ifelse(p.value < .001, "< .001",
                           sub("^0", "", sprintf("%.3f", p.value)))) %>%
  dplyr::select(model, term, b, p) %>%
  print(n = Inf)

# Table C.14: Parental status -----------------------------------------------
# Respondents who did not answer the question count as having no children

write_tables("Table_C.14_Parental_Status.docx",
             reg_ft(by_country("cond * has_kids"),
                    c(terms_main, has_kids = "Has children", "condmat:has_kids" = "Home × Has children",
                      "condmat_work:has_kids" = "Work × Has children",
                      "condfem:has_kids" = "Feminine × Has children"),
                    "Parental status as a moderator",
                    note = paste(ref_note, "Reference respondents: no children.", stars_note),
                    labels = four_cols) %>%
               spanner(c("", "Switzerland", "Germany"), c(1, 2, 2)))


# Table C.15: Respondent ideology --------------------------------------------

write_tables("Table_C.15_Ideology.docx",
             reg_ft(by_country("cond * ideology_c"),
                    c(terms_main, ideology_c = "Ideology (centred)", "condmat:ideology_c" = "Home × Ideology",
                      "condmat_work:ideology_c" = "Work × Ideology",
                      "condfem:ideology_c" = "Feminine × Ideology"),
                    "Respondent ideology as a moderator",
                    note = paste(ref_note, "Ideology: left-right self-placement, mean-centred,",
                                 "higher = further right.", stars_note),
                    labels = four_cols) %>%
               spanner(c("", "Switzerland", "Germany"), c(1, 2, 2)))


# Tables C.16 and C.17: Gender attitudes ---------------------------------------
# Each maternal appeal is compared with the masculine image; gender attitudes
# are centred within each comparison (higher = more traditional).

gatt_models <- function(d) {
  fit <- function(treat, outcome) {
    dd <- d %>% filter(cond %in% c(treat, "masc")) %>%
      mutate(gatt_c = gender_attitudes - mean(gender_attitudes, na.rm = TRUE))
    dd[[treat]] <- as.numeric(dd$cond == treat)
    lm(as.formula(paste(outcome, "~", treat, "* gatt_c")), data = dd)
  }
  list(W_home = fit("mat", "warmth"), C_home = fit("mat", "competence"),
       W_work = fit("mat_work", "warmth"), C_work = fit("mat_work", "competence"))
}
gatt_terms <- c(mat = "Maternal appeal (home)", mat_work = "Maternal appeal (work)",
                gatt_c = "Gender attitudes (centred)", "mat:gatt_c" = "Home × Gender attitudes",
                "mat_work:gatt_c" = "Work × Gender attitudes")
gatt_ft <- function(d, country) {
  reg_ft(gatt_models(d), gatt_terms, paste0("Gender attitudes as a moderator: ", country),
         note = paste("OLS coefficients, standard errors in parentheses. Each model compares one",
                      "maternal appeal with the masculine image. Gender attitudes mean-centred,",
                      "higher = more traditional.", stars_note),
         labels = list(Term = "", W_home = "Warmth", C_home = "Competence",
                       W_work = "Warmth", C_work = "Competence")) %>%
    spanner(c("", "Home appeal", "Work appeal"), c(1, 2, 2))
}

write_tables("Table_C.16_Gender_Attitudes_CH.docx", gatt_ft(CH, "Switzerland"))
write_tables("Table_C.17_Gender_Attitudes_DE.docx", gatt_ft(DE, "Germany"))

