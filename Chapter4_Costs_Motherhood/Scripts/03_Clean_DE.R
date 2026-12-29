# Study 2 (Germany): cleans survey and build the analysis file
# - Outputs/Data/DE_long.csv)

source(file.path("Scripts", "00_Setup.R"))

data <- read_qualtrics("1_Survey.csv")
data <- data[-c(1, 2), ]                                
data <- data %>% filter(Finished == "True", to_num(Progress) == 100)

# German respondents who gave informed consent and were assigned a condition
DE <- data %>%
  filter(Locale == "DE") %>%
  select(-matches("_ch$|_ch_")) %>%
  filter(a4_de == "Ja", condition != "", !is.na(condition))
cat("German respondents:", nrow(DE), "\n")


# Background variables -----------------------------------------------------------

# Highest school-leaving qualification; Abitur and Fachhochschulreife are the
# university entrance qualifications
abitur <- c("Abitur bzw. erweiterte Oberschule mit Abschluss 12. Klasse (Hochschulreife)",
            "Fachhochschulreife (Abschluss einer Fachoberschule etc.)")

DE <- DE %>%
  mutate(
    b2_de       = to_num(b2_de),
    b5_de_1     = to_num(b5_de_1),
    age_group   = age_group(b2_de),
    edu_group   = if_else(b4_de %in% abitur, edu_high, edu_low),
    ideology_c  = b5_de_1 - mean(b5_de_1, na.rm = TRUE),  # left-right, mean-centred
    party_label = case_when(grepl("spd", condition) ~ "SPD",
                            grepl("cdu", condition) ~ "CDU",
                            TRUE ~ NA_character_),
    d_cdu       = as.numeric(party_label == "CDU")
  ) %>%
  family_variables()


# Long format ----------------------------------------------------------------------

background <- c("ResponseId", "condition", "party_label", "d_cdu",
                "b1_de", "b2_de", "b3_de", "b4_de", "b5_de_1",
                "age_group", "edu_group", "ideology_c",
                "gender_attitudes", "has_children", "n_children",
                "child_under18", "child_under6", "single_parent", "employment_single",
                "work_division", "childcare_fairness")

# Column names that differ from the standard pattern in the Qualtrics export:
# mobile warmth item "_wa" in the work conditions, a typo ("sdp") in one mobile
# trust item, and a dot in three desktop viability items
fix_de <- c(mwar_mat_work_spd_war_1 = "mwar_mat_work_spd_wa_1",
            mwar_mat_work_cdu_war_1 = "mwar_mat_work_cdu_wa_1",
            mwar_mat_work_spd_tr_1  = "mwar_mat_work_sdp_tr_1",
            setNames(paste0("viab_masc_cdu._", 1:3),     paste0("viab_masc_cdu_", 1:3)),
            setNames(paste0("viab_mat_work_cdu._", 1:3), paste0("viab_mat_work_cdu_", 1:3)),
            setNames(paste0("viab_hard_cdu._", 1:3),     paste0("viab_hard_cdu_", 1:3)))

conds_de <- as.vector(outer(c("mat", "masc", "fem", "mat_work", "soft", "hard"),
                            c("spd", "cdu"), paste, sep = "_"))

DE_long <- long_format(DE, conds_de, background, fix_de) %>%
  rename(gender = b1_de, birth_year = b2_de, state = b3_de,
         education = b4_de, ideology = b5_de_1) %>%
  mutate(female = as.numeric(gender == "Weiblich"),
         image_condition = sub("_(spd|cdu)$", "", condition))

print(DE_long %>%
        group_by(condition) %>%
        summarise(n = n(), mobile = mean(mobile),
                  across(c(warmth, competence, viability), ~ round(mean(.x, na.rm = TRUE), 2))))

write_data(DE_long, "DE_long.csv")
