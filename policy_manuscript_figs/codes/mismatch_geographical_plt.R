# prep dependencies ---------
source("policy_manuscript_figs/codes/data_prep.R")
library(ggmagnify)

assignment_distance_file <- "policy_manuscript_figs/data/assignment_distance_df.rds"
assignment_distance <- if(file.exists(assignment_distance_file)){
  read_rds(assignment_distance_file)
}else{
  source("policy_manuscript_figs/codes/mismatch_geographical_plt.R")
  assignment_distance
}

# Prepping data --------

## mismatch points ----------
mismatch_points <- assignment_distance %>%
  mutate(
    distance_type = case_when(
        distance_border_km == 0 ~ "distance = 0",
        .default="distance > 0"
    )
  ) %>% 
  st_as_sf(
    coords = c("longitude", "latitude"),
    crs = 4326                      
    ) %>%
  st_transform(
    st_crs(geocoded_res$spatial_area_lvl3_prereform)
  )

old_hcmc <- geocoded_res$spatial_area_lvl3_prereform %>% 
  filter(id_1 == 79)

## subset mismatch points --------------
# select a year to better visualize (less overlapping points)
select_year <- 2022
plot_df <- mismatch_points %>% 
      filter(old_city == "Hồ Chí Minh City") %>% 
      filter(year(date_hosp ) == select_year)

## zoom info ----------
# boundaries for the ggmagnify plot
xy <- st_coordinates(plot_df)
zoom_box <- c(
  xmin = unname(quantile(xy[, 1], 0.15)),
  xmax = unname(quantile(xy[, 1], 0.85)),
  ymin = unname(quantile(xy[, 2], 0.15)),
  ymax = unname(quantile(xy[, 2], 0.80))
)

# boundaries of old hcmc
bb <- st_bbox(old_hcmc)
w <- as.numeric(bb["xmax"] - bb["xmin"])
h <- as.numeric(bb["ymax"] - bb["ymin"])
# end point for zoom box
to_box <- c(
  xmin = unname(bb["xmin"] + 0.62 * w),
  xmax = unname(bb["xmax"] + 0.30 * w),
  ymin = unname(bb["ymin"] + 0.52 * h),
  ymax = unname(bb["ymin"] + 1.00 * h)
)

shift_x <- 0.2 * w
to_box[c("xmin", "xmax")] <- to_box[c("xmin", "xmax")] + shift_x


# Mismatched geographical distribution ---------

## Both distance >0 and =0 ---------
geo_w_neighbors_plt <- ggplot(data = old_hcmc) +
  geom_sf(
    fill = "grey95",
    color = "grey70",
    linewidth = 0.2
  ) +
  geom_sf(
    data = plot_df,
    aes(color = distance_type),
    size = 0.4,
    alpha = 0.3
  ) +
  scale_color_manual(
    values = c("distance = 0" = "cornflowerblue", "distance > 0" = "coral")
  ) +
  coord_sf(
    default_crs = st_crs(old_hcmc),
    xlim = c(bb["xmin"], bb["xmax"] + 0.15 * w),
    ylim = c(bb["ymin"], bb["ymax"]),
    clip = "off"
  ) +
  labs(
    title = "Spatial distribution of geocoded records with commune mismatches",
    subtitle = paste0(
      "Ho Chi Minh City (pre-reform boundaries), ", select_year,
      " | n = ", format(nrow(plot_df), big.mark = ","),
      " mismatched records"
    ),
    caption = paste(
      "Each point represents a geocoded record whose spatially assigned commune differs from the commune recorded in the raw data.",
      "Colors indicate the distance category between the two communes.",
      sep = "\n"
    ),
    color = "Distance between raw and assigned communes"
  ) +
  theme_minimal() +
  theme(
    plot.caption.position = "plot",
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.title = element_blank(),
    legend.position = "bottom",
    plot.caption = element_text(
      hjust = .6
    )
  ) +
  guides(
    color = guide_legend(
      override.aes = list(
        size = 3,
        alpha = 1
      )
    )
  )

### + magifier -------------
geo_w_neighbors_plt_magfinied <- geo_w_neighbors_plt +
  # magnified layer
  geom_magnify(
    from = zoom_box,
    to   = to_box,
    shadow = FALSE,
    linewidth = 0.4,
    proj = "single"      
  ) 
geo_w_neighbors_plt_magfinied


## WITHOUT distance = 0 ---------
plot_df_no_neighbors <- plot_df %>% 
  filter(distance_border_km > 0)
  
geo_no_neighbors_plt <- ggplot(data = old_hcmc) +
  geom_sf(
    fill = "grey95", color = "grey70", linewidth = 0.2
  ) +
  geom_sf(
    data = plot_df_no_neighbors,
    color = "coral",
    size = 0.4, alpha = 0.3
  ) +
  coord_sf(
    crs = st_crs(old_hcmc),
    default_crs = st_crs(old_hcmc),
    xlim = c(bb["xmin"], to_box["xmax"] + 0.05 * w),
    ylim = c(bb["ymin"], bb["ymax"]),
    clip = "off"
  ) +
  labs(
    title = "Spatial distribution of geocoded records with commune mismatches",
    subtitle = paste0(
      "Ho Chi Minh City (pre-reform), ", select_year,
      "\nNon-neighboring communes (distance > 0 km) | n = ",
      format(nrow(plot_df_no_neighbors), big.mark = ",")
    ),
    caption = "Each point represents a geocoded record whose assigned commune is geographically separated from its recorded commune"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.title = element_blank()
  )

### magnified plot ----------
geo_no_neighbors_plt_magnified <- geo_no_neighbors_plt +
  geom_magnify(
    from = zoom_box,
    to = to_box,
    shadow = FALSE,
    linewidth = 0.4,
    expand = 0,
    proj = "single"
  )
geo_no_neighbors_plt_magnified

## ONLY distance = 0 ---------
plot_df_only_neighbors <- plot_df %>% 
  filter(distance_border_km == 0)

geo_only_neighbors_plt <- ggplot(data = old_hcmc) +
  geom_sf(
    fill = "grey95", color = "grey70", linewidth = 0.2
  ) +
  geom_sf(
    data = plot_df_only_neighbors,
    color = "cornflowerblue",
    size = 0.4, alpha = 0.3
  ) +
  coord_sf(
    crs = st_crs(old_hcmc),
    default_crs = st_crs(old_hcmc),
    xlim = c(bb["xmin"], to_box["xmax"] + 0.05 * w),
    ylim = c(bb["ymin"], bb["ymax"]),
    clip = "off"
  ) +
  labs(
    title = "Spatial distribution of geocoded records with commune mismatches",
    subtitle = paste0(
      "Ho Chi Minh City (pre-reform), ", select_year,
      "\nNeighboring communes (distance = 0 km) | n = ",
      format(nrow(plot_df_only_neighbors), big.mark = ",")
    ),
    caption = paste(
      "Each point represents a geocoded record whose assigned commune",
      "differs from but is geographically adjacent to its recorded commune.",
      sep = "\n"
    )
  ) +
  theme_minimal() +
  theme(
    plot.caption.position = "plot",
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.title = element_blank()
  )

### + magnifier ----------
geo_only_neighbors_plt_magnified <- geo_only_neighbors_plt +
  geom_magnify(
    from = zoom_box,
    to = to_box,
    shadow = FALSE,
    linewidth = 0.4,
    expand = 0,
    proj = "single"
  )
geo_only_neighbors_plt_magnified

# Specific mismatch ---------
plot_polygon_assignment <- function(row, polygon_dat = old_hcmc,
                                    crs=st_crs("EPSG:4326")
                                    ) {

  point <- row$geometry

  poly_addr     <- polygon_dat %>% filter(id_space_lvl3 == row$id_space_lvl3_address)
  poly_assigned <- polygon_dat %>% filter(id_space_lvl3 == row$id_space_lvl3_coordinate)
  focus         <- bind_rows(poly_addr, poly_assigned)
  context       <- polygon_dat[unique(unlist(st_intersects(focus, polygon_dat))), ]

  ggplot() +
    geom_sf(data = context,       fill = "grey95", color = "grey75", linewidth = 0.25) +
    geom_sf(data = poly_addr,     aes(fill = "Raw address polygon", color = "Raw address polygon"), alpha = 0.35, linewidth = 1) +
    geom_sf(data = poly_assigned, aes(fill = "Assigned polygon",    color = "Assigned polygon"),    alpha = 0.35, linewidth = 1) +
    geom_sf(data = point,         shape = 21, fill = "black", size = 2) +
    scale_fill_manual( values = c("Raw address polygon" = "#2563eb", "Assigned polygon" = "#dc2626")) +
    scale_color_manual(values = c("Raw address polygon" = "#1d4ed8", "Assigned polygon" = "#b91c1c")) +
    coord_sf(datum = NA) +
    labs(
      title    = "Address versus assigned polygon",
      subtitle = paste(
        paste(
          paste(poly_addr$name_3, poly_addr$name_2, sep = ", "),
          paste(poly_assigned$name_3, poly_assigned$name_2, sep = ", "),
          sep = " -> "
        ),
        sep = "\n"
      ),
      fill = NULL, color = NULL
    ) +
    theme_minimal()
}

## Examples for mismatch distance = 0 ----------
example_neighbors_plt <- plot_df_only_neighbors %>% 
  slice(1:12) %>%
  mutate(
    plot = map(seq_len(n()), 
      \(i) plot_polygon_assignment(.[i, ])
    )
  ) %>% 
  pull(plot) %>% 
  wrap_plots(ncol = 3, widths = 12, heights = 6, guides = "collect") &
  theme(legend.position = "bottom")

## Examples for mismatch distance > 0 ----------
example_not_neighbors_plt <- plot_df_no_neighbors %>% 
  slice(1:12) %>%
  mutate(
    plot = map(seq_len(n()), 
      \(i) plot_polygon_assignment(.[i, ])
    )
  ) %>% 
  pull(plot) %>% 
  wrap_plots(ncol = 3, widths = 12, heights = 6, guides = "collect") &
  theme(legend.position = "bottom")

