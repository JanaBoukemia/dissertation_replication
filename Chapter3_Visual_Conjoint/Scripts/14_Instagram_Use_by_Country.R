# Share of MPs with an Instagram account, by country and gender (Table 3.1)
# Input: Inputs/CH_Instagram.csv, Inputs/DE_Instagram.csv, Inputs/UK_Instagram.csv

source(file.path("Scripts", "00_Setup.R"))

mps <- map_dfr(c("CH", "DE", "UK"), ~
  read_delim(file.path(input_dir, paste0(.x, "_Instagram.csv")), delim = ";", trim_ws = TRUE,
             show_col_types = FALSE, col_types = cols(.default = col_character())))

instagram_share <- function(d) {
  summarise(d, total = n(), with_instagram = sum(!is.na(Instagram)),
            percent_with_instagram = round(100 * with_instagram / total, 1), .groups = "drop")
}
instagram_use <- bind_rows(mps %>% group_by(Country, Gender) %>% instagram_share(),
                           mps %>% group_by(Country) %>% instagram_share() %>% mutate(Gender = "All")) %>%
  arrange(Country, Gender)
print(instagram_use)
write_csv(instagram_use, file.path(results_dir, "Table_3.1_Instagram_use_MPs.csv"))
