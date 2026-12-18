source("policy_manuscript_figs/codes/data_prep.R")

# Summary tables ---------
agree_prop_dat <- incidence_prereform_dat %>% 
  # compute summary
  group_by(old_city) %>% 
  summarize(
    count_agree = sum(id_space_lvl3_address == id_space_lvl3_coordinate, na.rm=TRUE),
    total = n(),
    prop_agree = count_agree / total
  ) %>% 
  arrange(desc(total)) %>% 
  ungroup()

overall_agree <- incidence_prereform_dat %>% 
  summarize(
    count_agree = sum(id_space_lvl3_address == id_space_lvl3_coordinate, na.rm=TRUE),
    total = n(),
    prop_agree = count_agree / total
  ) 

# Generate gt fig ---------
geocode_agreement <- bind_rows(
    agree_prop_dat %>% mutate(group = "By Province"),
    overall_agree %>% 
        mutate(
            old_city = "All provinces",
            group = "Overall"
        )
  ) %>% 
  gt(groupname_col = "group") %>% 
      cols_label(
          old_city    = "Area",
          count_agree = "Coordinate & Raw data agrees",
          total       = "Total geocoded records",
          prop_agree  = "% agree"
      ) %>% 
      fmt_number(
          columns = c(count_agree, total),
          decimals = 0,
          sep_mark = ","
      ) %>% 
      fmt_percent(
          columns = prop_agree,
          decimals = 1
      ) %>% 
      data_color(
          columns = prop_agree,
          colors = scales::col_numeric(
          palette = c("#f8696b", "#ffeb84", "#63be7b"),
          domain = c(0, 1)
          )
      ) %>% 
      cols_align(align = "center", columns = c(count_agree, total, prop_agree)) %>% 
      tab_style(
          style = list(
          cell_text(weight = "bold", size = "small"),
          cell_fill(color = "#e8e8e8")
          ),
          locations = cells_row_groups()
      ) %>% 
      tab_style(
          style = cell_borders(sides = "top", color = "black", weight = px(3)),
          locations = cells_row_groups(groups = "Overall")
      ) %>% 
      tab_style(
          style = cell_text(weight = "bold"),
          locations = cells_column_labels()
      ) %>% 
      tab_style(
          style = cell_text(weight = "bold"),
          locations = cells_body(rows = old_city == "All provinces")
      ) 