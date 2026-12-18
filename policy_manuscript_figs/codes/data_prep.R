library(tidyverse)
library(patchwork)
library(gtsummary)
library(gt)
library(sf)

# load the final final geocoded data - the bundle
geocoded_res <- read_rds("data/data_for_analysis_gisvn.RDS")

incidence_prereform_dat <- geocoded_res$incidence_data %>% 
    mutate(
        period = if_else(
            date_hosp <= as.Date("2025-08-01"),
            "Pre-reform", "Post-reform"
        ),
        old_city = case_when(
            str_detect(old_city, regex("H\\.?C\\.?M|Hồ Chí Minh", ignore_case = TRUE)) ~ "Hồ Chí Minh City",
            str_detect(old_city, "Bà Rịa") ~ "Bà Rịa - Vũng Tàu",
            str_detect(old_city, "Bình Dương") ~ "Bình Dương",
            TRUE ~ old_city
        )
    ) %>% 
    filter(
        date_hosp <=as.Date("2025-08-01"),
        !is.na(longitude)
    )
    

# incidence_prereform_dat %>% 
#    filter(is.na(id_space_lvl3_address) | is.na(id_space_lvl3_coordinate)) %>% 
#    View()