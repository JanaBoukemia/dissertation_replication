# Main results
# - Issue_message_contrasts.csv
# - Results/Mediation_main.csv
# - Tables/Table_4.5_Descriptives.docx
# - Tables/Table_4.6_Main_Effects.docx
# - Tables/Table_4.7_Mediation.docx
# - Tables/Table_4.8_Home_vs_Work.docx
# - Tables/Table_4.9_Issue_Messages.docx

source(file.path("Scripts", "00_Setup.R"))
library(mediation)

CH <- load_country("CH")
DE <- load_country("DE")
CH_img <- images_only(CH)
DE_img <- images_only(DE)

# Table 4.5: Descriptives by condition ---------------------------------------------

descriptives <- function(d, country) {
  d %>%
    filter(!is.na(warmth), !is.na(competence), !is.na(viability)) %>%
    mutate(cond = factor(cond, levels = c("mat", "mat_work", "fem", "masc", "soft", "hard"))) %>%
    group_by(cond) %>%
    summarise(N = fmt_int(n()), Warmth = fmt_msd(warmth), Competence = fmt_msd(competence),
              Viability = fmt_msd(viability), .groups = "drop") %>%
    transmute(Condition = cond_labels[as.character(cond)], N, Warmth, Competence, Viability) %>%
    { bind_rows(tibble(Condition = country), .) }
}

# Table 4.6: Main effects of the visual portrayals on warmth and competence --------------

terms_main <- c(condmat = "Maternal appeal (home)", condmat_work = "Maternal appeal (work)",
                condfem = "Feminine image")

main_models <- list(W_CH = lm(warmth ~ cond, data = CH_img),
                    W_DE = lm(warmth ~ cond, data = DE_img),
                    C_CH = lm(competence ~ cond, data = CH_img),
                    C_DE = lm(competence ~ cond, data = DE_img))
walk(main_models, ~ print(summary(.x)$coefficients))

write_tables("Table_4.6_Main_Effects.docx",
             reg_ft(main_models, c(terms_main, "(Intercept)" = "Constant"),
                    "Effects of visual portrayals on perceived warmth and competence",
                    note = paste("OLS coefficients, standard errors in parentheses.",
                                 "Reference category: masculine image.", stars_note),
                    labels = list(Term = "", W_CH = "CH", W_DE = "DE", C_CH = "CH", C_DE = "DE")) %>%
               spanner(c("", "Warmth", "Competence"), c(1, 2, 2)))


# Table 4.7: Mediation (H3a, H3b) -----------------------------------------------------
# Each maternal appeal is compared with the masculine and feminine images combined.
# The seed and the order of the eight models are kept fixed so that the bootstrap
# reproduces the dissertation's numbers.

med_data <- function(d, treat) {
  d %>% filter(cond %in% c(treat, "masc", "fem")) %>% mutate(treat = as.numeric(cond == treat))
}

med_specs <- expand_grid(country = c("CH", "DE"), setting = c("home", "work"),
                         mediator = c("warmth", "competence"))

run_mediation <- function(country, setting, mediator) {
  d   <- med_data(if (country == "CH") CH else DE, if (setting == "home") "mat" else "mat_work")
  # formulas are written into the calls, because mediate() refits them with update()
  m_m <- eval(bquote(lm(.(as.formula(paste(mediator, "~ treat"))), data = d)))
  m_y <- eval(bquote(lm(.(as.formula(paste("viability ~ treat +", mediator))), data = d)))
  med <- mediate(m_m, m_y, treat = "treat", mediator = mediator,
                 boot = TRUE, sims = 5000, boot.ci.type = "bca")
  used  <- complete.cases(d[c("viability", "treat", mediator)])   # same sample as the mediation
  total <- summary(lm(viability ~ treat, data = d[used, ]))$coefficients["treat", ]
  if (abs(total[["Estimate"]] - med$tau.coef) > 1e-6) warning("Total effect differs from mediate().")
  tibble(country, setting, mediator, n = nobs(m_y),
         total_b = total[["Estimate"]], total_p = total[["Pr(>|t|)"]],
         acme = med$d.avg, acme_lo = med$d.avg.ci[1], acme_hi = med$d.avg.ci[2], acme_p = med$d.avg.p,
         ade = med$z.avg, ade_lo = med$z.avg.ci[1], ade_hi = med$z.avg.ci[2], ade_p = med$z.avg.p)
}

set.seed(42)
mediation_main <- pmap_dfr(med_specs, run_mediation)
print(as.data.frame(mediation_main %>% mutate(across(where(is.double), ~ round(.x, 3)))))
write.csv(mediation_main, file.path(results_dir, "Mediation_main.csv"), row.names = FALSE)

table_4.7 <- mediation_main %>%
  transmute(Model    = if_else(mediator == "warmth",
                               paste0(country, ", ", if_else(setting == "home", "home (H3a)", "work (H3b)")), ""),
            Mediator = str_to_title(mediator),
            Total    = fmt_num(total_b), Total_p = fmt_p(total_p),
            ACME     = fmt_num(acme), CI = fmt_ci(acme_lo, acme_hi, fmt_num), ACME_p = fmt_p(acme_p),
            ADE      = fmt_num(ade), ADE_p = fmt_p(ade_p))

write_tables("Table_4.7_Mediation.docx",
             make_table(table_4.7, "Mediation results",
                        labels = list(Total = "Total b", Total_p = "p", CI = "95% CI",
                                      ACME_p = "p", ADE_p = "p"),
                        note = paste("Total b = total effect of the appeal on viability (OLS).",
                                     "ACME = average causal mediation effect (indirect effect),",
                                     "ADE = average direct effect. 95% CIs from bias-corrected and",
                                     "accelerated bootstrapping with 5,000 resamples. Reference category:",
                                     "masculine and feminine images combined.")) %>%
               italic(j = c("Total_p", "ACME_p", "ADE_p"), part = "header") %>%
               rule_below(c(2, 4, 6)))


# Table 4.8: viability at home vs. at work (H3c) -------------------------------------

h3c <- function(d) {
  lm(viability ~ work + warmth + competence,
     data = d %>% filter(cond %in% c("mat", "mat_work")) %>% mutate(work = as.numeric(cond == "mat_work")))
}
h3c_models <- list(CH = h3c(CH), DE = h3c(DE))
walk(h3c_models, ~ print(summary(.x)$coefficients))

write_tables("Table_4.8_Home_vs_Work.docx",
             reg_ft(h3c_models,
                    c(work = "Work condition (H3c)", warmth = "Warmth", competence = "Competence",
                      "(Intercept)" = "Constant"),
                    "Viability by context: home vs. work",
                    note = paste("OLS coefficients, standard errors in parentheses. Sample: the two",
                                 "maternal appeals; reference category: maternal appeal at home. The",
                                 "work-condition coefficient tests H3c, net of warmth and competence.",
                                 stars_note),
                    labels = list(Term = "", CH = "Switzerland", DE = "Germany")))


# Table 4.9: Issue messages (H4, H5) ---------------------------------------------------

issue_data <- function(d) {
  d %>% filter(cond %in% c("mat", "soft", "hard")) %>%
    mutate(msg = factor(recode(as.character(cond), mat = "none"), levels = c("none", "soft", "hard")))
}
CH_iss <- issue_data(CH)
DE_iss <- issue_data(DE)

issue_models <- list(W_CH = lm(warmth ~ msg, data = CH_iss),
                     W_DE = lm(warmth ~ msg, data = DE_iss),
                     C_CH = lm(competence ~ msg, data = CH_iss),
                     C_DE = lm(competence ~ msg, data = DE_iss))

write_tables("Table_4.9_Issue_Messages.docx",
             reg_ft(issue_models,
                    c(msgsoft = "Soft issue", msghard = "Hard issue", "(Intercept)" = "Constant"),
                    "Issue message moderation results",
                    note = paste("OLS coefficients, standard errors in parentheses. Reference category:",
                                 "maternal appeal at home without issue message.", stars_note),
                    labels = list(Term = "", W_CH = "CH", W_DE = "DE", C_CH = "CH", C_DE = "DE")) %>%
               spanner(c("", "Warmth (H4)", "Competence (H5)"), c(1, 2, 2)))

# Contrasts reported in Section 4.4.4: any message vs. none (warmth), and hard
# vs. soft message (refit with the soft message as reference category)
contrast <- function(d, outcome, test) {
  fit <- if (test == "any") {
    lm(as.formula(paste(outcome, "~ any_msg")), data = mutate(d, any_msg = as.numeric(msg != "none")))
  } else {
    lm(as.formula(paste(outcome, "~ msg")), data = mutate(d, msg = relevel(msg, ref = "soft")))
  }
  s <- summary(fit)$coefficients[if (test == "any") "any_msg" else "msghard", ]
  tibble(b = s[["Estimate"]], se = s[["Std. Error"]], p = s[["Pr(>|t|)"]])
}

issue_contrasts <- expand_grid(country = c("CH", "DE"),
                               test = c("Any message vs. none (warmth)", "Hard vs. soft (warmth)",
                                        "Hard vs. soft (competence)")) %>%
  mutate(res = map2(country, test, function(cn, t) {
    contrast(if (cn == "CH") CH_iss else DE_iss,
             if (grepl("competence", t)) "competence" else "warmth",
             if (grepl("^Any", t)) "any" else "hard_soft")
  })) %>%
  unnest(res)
print(issue_contrasts %>% mutate(text = paste0("b = ", fmt_num(b), ", ", fmt_p_eq(p))))
write.csv(issue_contrasts, file.path(results_dir, "Issue_message_contrasts.csv"), row.names = FALSE)

library(broom)
purrr::map_dfr(issue_models, tidy, .id = "model") %>%
  dplyr::filter(term != "(Intercept)") %>%
  dplyr::mutate(b = sprintf("%.2f", estimate),
                p = ifelse(p.value < .001, "< .001",
                           sub("^0", "", sprintf("%.3f", p.value)))) %>%
  dplyr::select(model, term, b, p) %>%
  print(n = Inf)

issue_contrasts %>%
  dplyr::mutate(b = sprintf("%.2f", b),
                p = ifelse(p < .001, "< .001", sub("^0", "", sprintf("%.3f", p)))) %>%
  dplyr::select(country, test, b, p)
