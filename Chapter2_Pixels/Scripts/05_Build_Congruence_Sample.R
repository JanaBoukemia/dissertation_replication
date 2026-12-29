# Congruence sample: MPs who appear with at least one other person in their
# images and submitted at least one PQ.
# - Inputs/UK_Scatter.csv

source(file.path("Scripts", "00_Setup.R"))

UK_scatter <- read.csv2(file.path(input_dir, "UK_Final_Fair.csv")) %>%
  mutate(gender_pol = std_gender(gender_pol)) %>%
  filter(!is.na(num_total_faces_without_pol), num_total_faces_without_pol > 0, total_pqs > 0) %>%
  mutate(prop_female_visual = num_female_faces_without_pol / num_total_faces_without_pol,
         prop_women_pq      = women_pqs / total_pqs,
         gender_label       = factor(ifelse(gender_pol == "F", "Women MPs", "Men MPs"),
                                     levels = c("Women MPs", "Men MPs")),
         party_commitment   = assign_party_commitment(party),
         party_grouped      = group_party(party),
         group              = congruence_groups(prop_female_visual, prop_women_pq))

print(table(UK_scatter$party, UK_scatter$party_commitment, useNA = "ifany"))
print(table(UK_scatter$group))
cat(sprintf("Medians: visual %.3f, PQs %.3f\n",
            median(UK_scatter$prop_female_visual), median(UK_scatter$prop_women_pq)))

stopifnot(!anyNA(UK_scatter$group), !anyNA(UK_scatter$gender_pol))

write.csv2(UK_scatter, file.path(input_dir, "UK_Scatter.csv"), row.names = FALSE)
