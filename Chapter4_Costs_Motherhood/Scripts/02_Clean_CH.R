# Study 1 (Switzerland): clean survey and builds the analysis file 
# - Outputs/Data/CH_long.csv)

source(file.path("Scripts", "00_Setup.R"))

data <- read_qualtrics("1_Survey.csv")
data <- data[-c(1, 2), ]
data <- data %>% filter(Finished == "True", to_num(Progress) == 100)

# Swiss respondents who gave informed consent and were assigned a condition
CH <- data %>%
  filter(Locale == "CH") %>%
  select(-matches("_de$|_de_|_spd|_sdp|_cdu")) %>%
  filter(a4_ch == "Ja", condition != "", !is.na(condition))
cat("Swiss respondents:", nrow(CH), "\n")


# Background variables ---------------------------------------------------------

matura_or_higher <- c(
  "Gymnasiale Maturität",
  "Lehrerseminar, Schule für Unterrichtsberufe (für Vor- und Primarschule)",
  "Berufsmaturität",
  "Bachelor Fachhochschule (FH) oder Pädagogische Hochschule (PH)",
  "Abgeschlossenes Grundstudium, Halblizenziat (Universitäre Hochschule oder eidgenössische technische Hochschule)",
  "Bachelor, Lizenziat das 3-4 Jahre erfordert (Universitäre Hochschule oder eidgenössische technische Hochschule)",
  "Lizenziat das mehr als 4 Jahre erfordert (Universitäre Hochschule oder eidgenössische technische Hochschule)",
  "Master, Diplom, Nachdiplom (Universitäre Hochschule oder eidgenössische technische Hochschule)",
  "Doktorat, PhD (Universitäre Hochschule oder eidgenössische technische Hochschule)",
  "Master, Diplom, Nachdiplom Fachhochschule (FH) oder Pädagogische Hochschule (PH)"
)

CH <- CH %>%
  mutate(
    b2_ch      = to_num(b2_ch),
    b6_ch_1    = to_num(b6_ch_1),
    age_group  = age_group(b2_ch),
    edu_group  = if_else(b5_ch %in% matura_or_higher, edu_high, edu_low),
    ideology_c = b6_ch_1 - mean(b6_ch_1, na.rm = TRUE),   # left-right, mean-centred
    # Familiarity with Sarah Wyss (asked after treatment):
    # 0 = unfamiliar or unsure, 1 = familiar, party wrong or unknown, 2 = familiar, correct party
    familiarity = case_when(
      c2 %in% c("Nein", "Ich bin mir unsicher")             ~ 0,
      c2 == "Ja" & c3 == "SP - Sozialdemokratische Partei" ~ 2,
      c2 == "Ja"                                           ~ 1,
      TRUE ~ NA_real_),
    familiar_any = as.numeric(familiarity > 0),
    region_ch = case_when(b4_ch == "Basel-Stadt" ~ "Basel-Stadt",
                          b4_ch == "Basel-Land"  ~ "Basel-Land",
                          TRUE                   ~ "Rest der Schweiz")
  ) %>%
  family_variables()

print(CH %>% count(region_ch, familiarity) %>% group_by(region_ch) %>% mutate(pct = round(100 * n / sum(n), 1)))


# Long format ----------------------------------------------------------------------

background <- c("ResponseId", "condition",
                "b1_ch", "b2_ch", "b3_ch", "b4_ch", "b5_ch", "b6_ch_1",
                "age_group", "edu_group", "ideology_c",
                "familiarity", "familiar_any",
                "gender_attitudes", "has_children", "n_children",
                "child_under18", "child_under6", "single_parent", "employment_single",
                "work_division", "childcare_fairness")

# The mobile trust item of the work condition has no "_ch" in the name
fix_ch <- c(mwar_mat_work_ch_tr_1 = "mwar_mat_work_tr_1")

CH_long <- long_format(CH, c("mat_ch", "mat_work_ch", "masc_ch", "fem_ch", "soft_ch", "hard_ch"),
                       background, fix_ch) %>%
  rename(gender = b1_ch, birth_year = b2_ch, canton = b3_ch, region = b4_ch,
         education = b5_ch, ideology = b6_ch_1) %>%
  mutate(female = as.numeric(gender == "Weiblich"))

print(CH_long %>%
        group_by(condition) %>%
        summarise(n = n(), mobile = mean(mobile),
                  across(c(warmth, competence, viability), ~ round(mean(.x, na.rm = TRUE), 2))))

write_data(CH_long, "CH_long.csv")
