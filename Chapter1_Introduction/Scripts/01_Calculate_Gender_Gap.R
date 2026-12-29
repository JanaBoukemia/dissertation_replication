# Calculate descriptives for representation gap

library(dplyr)
library(tidyr)

# Load in data
S1 <- read.csv2(file.path("Inputs", "S1.csv"), sep = ",")
S1 <- S1[-c(1, 2), ]

# Delete timers and metadata -------------

S1 <- S1 %>% 
  select(-matches("time", ignore.case = TRUE),
         -matches("Click", ignore.case = TRUE),
         -matches("Page\\.Submit", ignore.case = TRUE),
         -matches("First\\.Click", ignore.case = TRUE),
         -matches("Last\\.Click", ignore.case = TRUE))

S1 <- S1 %>% 
  select(-any_of(c("StartDate", "EndDate", "Status", "IPAddress", "Progress",
                   "Duration..in.seconds.", "Finished", "RecordedDate",
                   "RecipientLastName", "RecipientFirstName", "RecipientEmail",
                   "ExternalReference", "LocationLatitude", "LocationLongitude",
                   "DistributionChannel", "UserLanguage", "Q_RecaptchaScore",
                   "Q_RecaptchaStatus", "Q_RecaptchaError", "Q_Language",
                   "Q_TotalDuration", "X0_Einverst", "X0_feedback.")))


# Rename variables -----------------------------------------
#    f4 = feeling represented by different groups of MPs
#    f5 = expected focus of representation
#    f6 = expected group-specific focus of representation
#    f7 = expected model of representation - descriptive
#    f8 = expected style of representation

S1 <- S1 %>% 
  rename(
    # Demographics & country identifiers
    gender_de     = gender_quota_de,
    gender_ch     = gender_quota_ch,
    gender_uk     = gender_quota_uk,
    age_de        = age_quota_de.,
    age_ch        = age_quota_ch,
    age_uk        = age_quota_uk,
    region_de     = region_quota_de.,
    region_ch     = region_quota_ch,
    region_uk     = region_quota_uk,
    education_de  = education_quota_de,
    education_ch  = education_quota_ch,
    education_uk  = education_quota_uk,
    
    # f4 — feeling represented by different MPs of preferred party
    fobr_female_mps = f4_1,
    fobr_male_mps   = f4_2,
    fobr_workers    = f4_3,
    fobr_migrants   = f4_4,
    fobr_young      = f4_5,
    fobr_own_mp     = f4_6,
    fobr_all_mps    = f4_7,
    
    # f5 — expected focus of represientation
    focus_constituency = f5_1,
    focus_party_voters = f5_2,
    focus_social_group = f5_3,
    focus_all_citizens = f5_4,
    
    # f6 — expected group-specific focus
    attention_women    = f6_1,
    attention_workers  = f6_2,
    attention_migrants = f6_3,
    attention_young    = f6_4,
    attention_other    = f6_5,
    
    # f7 — expected model: descriptive representation
    desc_rep_1 = f7_1,
    desc_rep_2 = f7_2,
    desc_rep_3 = f7_3,
    desc_rep_4 = f7_4,
    desc_rep_5 = f7_5,
    
    # f8 — expected style of representation
    style_1 = f8_1,
    style_2 = f8_2,
    style_3 = f8_3,
    style_4 = f8_4,
    style_5 = f8_5
  )

table(S1$gender_ch)

# Build unified gender and country variables ---------------
S1 <- S1 %>% 
  mutate(
    # Convert empty strings to NA in the country-specific gender vars
    gender_de = na_if(gender_de, ""),
    gender_ch = na_if(gender_ch, ""),
    gender_uk = na_if(gender_uk, ""),
    
    # Standardise gender labels across countries to English
    gender_de_std = case_when(
      gender_de == "Männlich"  ~ "Male",
      gender_de == "Weiblich"  ~ "Female",
      gender_de == "Non-binär" ~ "Non-binary"
    ),
    gender_ch_std = case_when(
      gender_ch == "Männlich"  ~ "Male",
      gender_ch == "Weiblich"  ~ "Female",
      gender_ch == "Non-binär" ~ "Non-binary"
    ),
    gender_uk_std = case_when(
      gender_uk == "Male"       ~ "Male",
      gender_uk == "Female"     ~ "Female",
      gender_uk == "Non-binary" ~ "Non-binary"
    ),
    
    # Combine into one gender variable
    gender = coalesce(gender_de_std, gender_ch_std, gender_uk_std),
    
    # Identify which country each respondent is from
    country = case_when(
      !is.na(gender_de_std) ~ "DE",
      !is.na(gender_ch_std) ~ "CH",
      !is.na(gender_uk_std) ~ "UK"
    )
  )


# Clean and recode items -------------------------------

# Convert empty strings to NA and create numeric versions of f4
S1 <- S1 %>% 
  mutate(
    fobr_female_mps = na_if(fobr_female_mps, ""),
    fobr_male_mps   = na_if(fobr_male_mps,   ""),
    attention_women = na_if(attention_women, ""),
    attention_workers  = na_if(attention_workers,  ""),
    attention_migrants = na_if(attention_migrants, ""),
    attention_young    = na_if(attention_young,    ""),
    
    fobr_female_mps_num = suppressWarnings(as.numeric(fobr_female_mps)),
    fobr_male_mps_num   = suppressWarnings(as.numeric(fobr_male_mps))
  )

# Helper function to recode the 5-point Likert items (DE + EN labels)
recode_likert <- function(x) {
  case_when(
    x == "Überhaupt nicht wichtig" ~ 1,
    x == "Nicht so wichtig"        ~ 2,
    x == "Unentschieden"           ~ 3,
    x == "Wichtig"                 ~ 4,
    x == "Sehr wichtig"            ~ 5,
    x == "Not important at all"    ~ 1,
    x == "Not very important"      ~ 2,
    x == "Undecided"               ~ 3,
    x == "Somewhat important"      ~ 4,
    x == "Very important"          ~ 5,
    TRUE ~ NA_real_
  )
}

S1 <- S1 %>% 
  mutate(
    attention_women_num    = recode_likert(attention_women),
    attention_workers_num  = recode_likert(attention_workers),
    attention_migrants_num = recode_likert(attention_migrants),
    attention_young_num    = recode_likert(attention_young)
  )

# Rename the identity variables
S1 <- S1 %>% 
  rename(
    class_group = h3,
    class_ladder = h4
  )

# 2. Build identity dummies
S1 <- S1 %>% 
  mutate(
    # Convert to character/numeric as needed
    class_group_num = suppressWarnings(as.numeric(class_group)),
    class_ladder_num = suppressWarnings(as.numeric(class_ladder)),
    
    # Working class identification: categories 1 (lower) and 2 (working)
    is_working_class = case_when(
      class_group_num %in% c(1, 2) ~ "Working class",
      class_group_num %in% c(3, 4, 5, 6) ~ "Middle/upper class",
      TRUE ~ NA_character_
    ),
    
    # Age groups
    year_of_birth = coalesce(
      suppressWarnings(as.numeric(age_de)),
      suppressWarnings(as.numeric(age_ch)),
      suppressWarnings(as.numeric(age_uk))
    ),
    age = 2025 - year_of_birth,
    is_young = ifelse(age < 30, "Under 30", "30+")
  )

# Re-do the recode 
S1 <- S1 %>% 
  mutate(
    is_working_class = case_when(
      # German labels (DE + CH)
      class_group == "Unterschicht"          ~ "Working class",
      class_group == "Arbeiterschicht"       ~ "Working class",
      class_group == "Untere Mittelschicht"  ~ "Middle/upper class",
      class_group == "Mittelschicht"         ~ "Middle/upper class",
      class_group == "Obere Mittelschicht"   ~ "Middle/upper class",
      class_group == "Oberschicht"           ~ "Middle/upper class",
      # English labels (UK) — in case they appear
      class_group == "Lower class"           ~ "Working class",
      class_group == "Working class"         ~ "Working class",
      class_group == "Lower middle class"    ~ "Middle/upper class",
      class_group == "Middle class"          ~ "Middle/upper class",
      class_group == "Upper middle class"    ~ "Middle/upper class",
      class_group == "Upper class"           ~ "Middle/upper class",
      TRUE ~ NA_character_
    )
  )

# Migratory background: born abroad or at least one parent born abroad
# (definition from the questionnaire). Respondents with missing or
# "don't know" answers and no answer indicating a migratory background are NA.
born_in_country <- function(x) {
  case_when(
    x %in% c("Ja", "Yes")  ~ TRUE,
    x %in% c("Nein", "No") ~ FALSE
  )
}

S1 <- S1 %>% 
  mutate(
    born_self   = coalesce(born_in_country(h12_de),  born_in_country(h12_ch.), born_in_country(h12_uk.)),
    born_father = coalesce(born_in_country(h14_de.), born_in_country(h14_ch.), born_in_country(h14_uk)),
    born_mother = coalesce(born_in_country(h16_de.), born_in_country(h16_ch.), born_in_country(h16_uk)),
    has_migratory_background = case_when(
      !born_self | !born_father | !born_mother ~ "Migratory background",
      born_self & born_father & born_mother    ~ "No migratory background"
    )
  )

# Sample check ---------------------------------------------
table(S1$country, S1$gender, useNA = "ifany")

# Descriptives for the introduction ------------------------

## 7a. f4: feeling represented by female vs male MPs of preferred party
S1 %>% 
  filter(gender == "Female") %>% 
  group_by(country) %>% 
  summarise(
    n               = sum(!is.na(fobr_female_mps_num)),
    mean_female_mps = mean(fobr_female_mps_num, na.rm = TRUE),
    mean_male_mps   = mean(fobr_male_mps_num,   na.rm = TRUE),
    gap             = mean_female_mps - mean_male_mps
  )


## 7b. f6: share saying women need special attention (headline number)
S1 %>% 
  filter(gender == "Female") %>% 
  group_by(country) %>% 
  summarise(
    n              = sum(!is.na(attention_women_num)),
    mean_attention = mean(attention_women_num, na.rm = TRUE),
    pct_important  = mean(attention_women_num >= 4, na.rm = TRUE) * 100
  )

# Pooled across countries, by respondent gender
S1 %>% 
  filter(!is.na(gender), !is.na(attention_women_num)) %>% 
  group_by(gender) %>% 
  summarise(
    n              = n(),
    mean_attention = mean(attention_women_num),
    pct_important  = mean(attention_women_num >= 4) * 100
  )


## 7c. f6 comparison: attention to women vs other groups (women respondents)
S1 %>% 
  filter(gender == "Female") %>% 
  summarise(
    pct_women    = mean(attention_women_num    >= 4, na.rm = TRUE) * 100,
    pct_workers  = mean(attention_workers_num  >= 4, na.rm = TRUE) * 100,
    pct_migrants = mean(attention_migrants_num >= 4, na.rm = TRUE) * 100,
    pct_young    = mean(attention_young_num    >= 4, na.rm = TRUE) * 100
  )

# Same comparison, by country
S1 %>% 
  filter(gender == "Female") %>% 
  group_by(country) %>% 
  summarise(
    pct_women    = mean(attention_women_num    >= 4, na.rm = TRUE) * 100,
    pct_workers  = mean(attention_workers_num  >= 4, na.rm = TRUE) * 100,
    pct_migrants = mean(attention_migrants_num >= 4, na.rm = TRUE) * 100,
    pct_young    = mean(attention_young_num    >= 4, na.rm = TRUE) * 100
  )

# Gender gap across all four attention items
gap_table <- S1 %>% 
  filter(!is.na(gender), gender %in% c("Female", "Male")) %>% 
  group_by(gender) %>% 
  summarise(
    pct_women    = mean(attention_women_num    >= 4, na.rm = TRUE) * 100,
    pct_workers  = mean(attention_workers_num  >= 4, na.rm = TRUE) * 100,
    pct_migrants = mean(attention_migrants_num >= 4, na.rm = TRUE) * 100,
    pct_young    = mean(attention_young_num    >= 4, na.rm = TRUE) * 100
  )

print(gap_table)

# Gender gap on attention to women
gap_women <- S1 %>% 
  filter(!is.na(gender), gender %in% c("Female", "Male")) %>% 
  group_by(gender) %>% 
  summarise(pct = mean(attention_women_num >= 4, na.rm = TRUE) * 100, .groups = "drop") %>% 
  pivot_wider(names_from = gender, values_from = pct) %>% 
  mutate(gap = Female - Male) %>% 
  pull(gap)

# Class gap on attention to workers
gap_workers <- S1 %>% 
  filter(!is.na(is_working_class)) %>% 
  group_by(is_working_class) %>% 
  summarise(pct = mean(attention_workers_num >= 4, na.rm = TRUE) * 100, .groups = "drop") %>% 
  pivot_wider(names_from = is_working_class, values_from = pct) %>% 
  mutate(gap = `Working class` - `Middle/upper class`) %>% 
  pull(gap)

# Age gap on attention to young people
gap_young <- S1 %>% 
  filter(!is.na(is_young)) %>% 
  group_by(is_young) %>% 
  summarise(pct = mean(attention_young_num >= 4, na.rm = TRUE) * 100, .groups = "drop") %>% 
  pivot_wider(names_from = is_young, values_from = pct) %>% 
  mutate(gap = `Under 30` - `30+`) %>% 
  pull(gap)

# Migration gap on attention to people with a migratory background
gap_migrants <- S1 %>% 
  filter(!is.na(has_migratory_background)) %>% 
  group_by(has_migratory_background) %>% 
  summarise(pct = mean(attention_migrants_num >= 4, na.rm = TRUE) * 100, .groups = "drop") %>% 
  pivot_wider(names_from = has_migratory_background, values_from = pct) %>% 
  mutate(gap = `Migratory background` - `No migratory background`) %>% 
  pull(gap)

# Comparison table
data.frame(
  group = c("Women (gender gap)", "Workers (class gap)", "Young (age gap)",
            "Migratory background (migration gap)"),
  in_group_minus_out_group_gap = c(gap_women, gap_workers, gap_young, gap_migrants)
)