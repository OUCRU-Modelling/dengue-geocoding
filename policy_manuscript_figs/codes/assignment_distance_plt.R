source("policy_manuscript_figs/codes/data_prep.R")

# Compute distance ----------
assignment_distance_file <- "policy_manuscript_figs/data/assignment_distance_df.rds"

# distance between BORDER of raw and assigned lvl 3 polygons 
assignment_distance <- if(file.exists(assignment_distance_file)){
  read_rds(assignment_distance_file)
}else{
  incidence_prereform_dat %>%
    filter(!is.na(id_space_lvl3_address), !is.na(id_space_lvl3_coordinate)) %>%
    # filter(old_city == "Hồ Chí Minh City") |>
    filter(id_space_lvl3_address != id_space_lvl3_coordinate) %>%
    as.data.frame() %>% 
    left_join(
      geocoded_res$spatial_area_lvl3_prereform %>%
        select(id_space_lvl3, geometry) %>%
        rename(
          geometry_addr = geometry
        ),
      by = join_by(id_space_lvl3_address == id_space_lvl3)
    ) %>%
    left_join(
      geocoded_res$spatial_area_lvl3_prereform %>%
        select(id_space_lvl3, geometry) %>%
        rename(
          geometry_coord = geometry
        ),
      by = join_by(id_space_lvl3_coordinate == id_space_lvl3)
    ) %>%
    mutate(
      distance_centroid_km = map2_dbl(
        geometry_addr,
        geometry_coord,
        \(a, b) st_distance(st_centroid(a), st_centroid(b))
      ),
      distance_border_km = map2_dbl(
        geometry_addr,
        geometry_coord,
        \(a, b) st_distance(a, b)
      )
    ) %>%
    select(
      longitude, latitude, 
      id_space_lvl3_address, id_space_lvl3_coordinate, 
      distance_border_km, distance_centroid_km, 
      date_hosp, old_city
    )
}

# write_rds(assignment_distance, assignment_distance_file)

# Distance plot ----------
assignment_distance_plt <- assignment_distance %>%
  mutate(
    distance_binned = case_when(
      distance_border_km == 0 ~ "0",
      distance_border_km >= 10 ~ ">=10",
      TRUE ~ as.character(floor(distance_border_km))
    ),
    distance_binned = factor(
      distance_binned,
      levels = c("0", as.character(1:9), ">=10")
    )
  ) %>%
  ggplot(aes(x = distance_binned)) +
  geom_bar(
    aes(fill = old_city)
  ) +
  geom_text(
    stat = "count",
    aes(label = after_stat(count)),
    vjust = -0.5,
    size = 3
  ) +
  labs(
    title = "Distribution of distance between mismatched communes",
    x = "Distance between nearest edges (km)",
    y = "Count",
    fill = "Pre-reform province"
  ) +
  theme_minimal()
