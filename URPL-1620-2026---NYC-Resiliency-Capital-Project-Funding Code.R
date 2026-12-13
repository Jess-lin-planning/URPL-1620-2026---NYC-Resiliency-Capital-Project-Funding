
# 0. install sf package for R to read shape files
install.packages("sf")

library(tidyverse)
library(janitor)
library(sf)

# 1. Read CSV and clean column names
cpdb_projects <- read.csv("cpdb_projects_26exec.csv") |> 
  clean_names() |> 
  # NOTE: ?grepl = search for matches to argument pattern within each element of 
  # a character vector: they differ in the format of and amount of detail in the results.
  filter (!grepl("climate control", coalesce(description, ""),
                 ignore.case = TRUE)
  ) # preliminary filtering of projects that are "climate projects" but not resiliency-based projects
# example HVAC upgrades/indoor climate projects
#will do even more filtering later on

# 2. adding shapefiles so that I can do joins in QGIS
cp_shapes <- read_sf("cpdb_projects_poly.shp") |> 
  clean_names() |> 
  st_drop_geometry() |> 
  # making shapefile into table for cleaning and future exporting
  distinct(maprojid) |> 
  # deletes duplicate roles so we don't double count
  mutate(in_poly = TRUE)

cp_points <- read_sf("cpdb_projects_pts.shp") |> 
  clean_names() |> 
  st_drop_geometry() |> 
  distinct(maprojid) |> 
  # deletes duplicate roles so we don't double count
  mutate(in_points = TRUE)

# 2.5. create character vector for agencies that oversee buildings and public facilities
# for deeper clean later one when we group them by project type
build_agency <- c( "HHC", "DOE", "NYCHA", "HPD", "DCAS", "FDNY", "NYPL",
                   "BPL", "QBPL", "DOC", "DCLA", "CUNY", "ACS", "DHS", "DFTA"
)

# 3. joining csv and shapefile into one singular dataframe to clean up
projects_clean <- cpdb_projects |> 
  left_join(cp_shapes, by = "maprojid") |> 
  left_join(cp_points, by = "maprojid") |> 
  mutate(
    in_poly = coalesce(in_poly, FALSE),
    in_points  = coalesce(in_points, FALSE),
    spatial_type = case_when(
      in_poly ~ "Funding Mapped by Polygons",
      in_points  ~ "Funding Mapped by Points",
      TRUE ~ "Unmapped Funding"
    )
  ) |> 
  select(
    maprojid, magency, magencyname, magencyacro, description, projectid,
    spatial_type, plannedcommit_total, commit_total, adopt_total, spent_total
  )

# 4. big clean up data frame to capture as many resiliency based projects as possible
# To note: there is a nonzero chance I missed some resiliency projects

# Neighborhood-Scale Coastal Resiliency Projects
# NOTE: ?grepl = search for matches to argument pattern within each element of 
# a character vector: they differ in the format of and amount of detail in the results.
# categories are taken from the OMB Climate Reporting Report for Capital Investment
cat_neighborhood <- projects_clean |> 
  filter(
    grepl("east side coastal|escr|lower manhattan coastal|lmcr|
           two bridges|battery park city|red hook|hunts point|
           coney island|rockaway|south shore|east shore|tottenville",
          description, ignore.case = TRUE) |
      grepl("escr|lmcr", maprojid, ignore.case = TRUE)
  ) |> 
  mutate(
    omb_category = "Neighborhood-Scale Coastal Resiliency Projects",
    flood_group = "Coastal Flooding"
  )

# Coastal Resiliency Projects
cat_coastal <- projects_clean |> 
  filter(
    grepl("coastal resilien|coastal protection|seawall|floodwall|
           flood wall|bulkhead|shoreline|levee|berm|revetment|
           dune|storm surge|tidal barrier|resilient waterfront",
          description, ignore.case = TRUE)
  ) |> 
  mutate(
    omb_category = "Coastal Resiliency Projects",
    flood_group = "Coastal Flooding"
  )

# Wetland Restoration
cat_wetland <- projects_clean |> 
  filter(
    grepl("wetland|marsh restoration|living shoreline|salt marsh",
          description, ignore.case = TRUE)
  ) |> 
  mutate(
    omb_category = "Wetland Restoration",
    flood_group = "Stormwater Flooding"
  )

# Bluebelts
cat_bluebelt <- projects_clean |> 
  filter(grepl("bluebelt", description, ignore.case = TRUE)) |> 
  mutate(
    omb_category = "Bluebelts Program",
    flood_group = "Stormwater Flooding"
  )

# Cloudburst
cat_cloudburst <- projects_clean |> 
  filter(grepl("cloudburst", description, ignore.case = TRUE)) |> 
  mutate(
    omb_category = "Cloudburst Management",
    flood_group = "Stormwater Flooding"
  )

# Green Infrastructure
# NOTE: making a guess that gi is also equal to green infastructure
cat_gi <- projects_clean |> 
  filter(
    grepl("green infrastructure|gi-|gi:|bioswale|rain garden|
           permeable|porous", description, ignore.case = TRUE)
  ) |> 
  mutate(
    omb_category = "Green Infrastructure",
    flood_group = "Stormwater Flooding"
  )

# Tree Canopy
cat_trees <- projects_clean |> 
  filter(
    grepl("tree plant|street tree|urban forest|tree canopy|reforest",
          description, ignore.case = TRUE)
  ) |> 
  mutate(
    omb_category = "Tree Canopy",
    flood_group = "Stormwater Flooding"
  )

# Flood Protection for Buildings
cat_buildings <- projects_clean |> 
  filter(
    grepl("flood|sandy|ida|resilien|surge", description,
          ignore.case = TRUE) &
      grepl("building|school|hospital|nycha|housing|facility|boiler|
           roof|elevator|generator|campus|library|precinct|firehouse",
            description, ignore.case = TRUE) |
      
      (magencyacro %in% build_agency &
         (grepl("resilien|climate|flood|sandy|ida|storm surge",
                description, ignore.case = TRUE) |
            grepl("sandy|ida|resil|flood", maprojid,
                  ignore.case = TRUE)))
  ) |> 
  mutate(
    omb_category = "Flood Protection for Buildings",
    flood_group = "Stormwater Flooding"
  )

# Sewer Buildout
cat_sewer <- projects_clean |> 
  filter(
    grepl("storm sewer|sanitary and storm|trunk sewer|
           combined sewer|bcso|drainage|sewer buildout|
           sewer reconstruct|catch basin|outfall|culvert|
           pumping station|pump station|stormwater tier",
          description, ignore.case = TRUE)
  ) |> 
  mutate(
    omb_category = "Sewer Buildout",
    flood_group = "Stormwater Flooding"
  )

# Planning & Preparedness
cat_planning <- projects_clean |> 
  filter(
    grepl("resilien|climate|flood|stormwater|coastal|sandy|ida",
          description, ignore.case = TRUE) &
      grepl("plan|study|preparedness|assessment|model|mapping|
           feasibility|scope|investigation",
            description, ignore.case = TRUE)
  ) |> 
  mutate(
    omb_category = "Planning & Preparedness",
    flood_group = "Stormwater Flooding"
  )

# Other Resiliency Initiatives
cat_other <- projects_clean |> 
  filter(
    grepl("resilien|climate|flood|sandy|ida|stormwater|storm water",
          description, ignore.case = TRUE) |
      grepl("sandy|ida|resil|flood", maprojid, ignore.case = TRUE)
  ) |> 
  mutate(
    omb_category = "Other Resiliency Initiatives",
    flood_group = "Stormwater Flooding"
  )

# 5. Joining all the category databases into 1
cpdb_final <- bind_rows(
  cat_neighborhood, cat_wetland, cat_trees, cat_gi, cat_coastal, cat_cloudburst,
  cat_bluebelt, cat_buildings, cat_sewer, cat_planning, cat_other) |> 
  distinct(maprojid, .keep_all = TRUE)
# distinct keeps it from double counting

# 6. Finally summarizing the total amount across project categories
cpdb_table <- cpdb_final |> 
group_by (flood_group, omb_category) |> 
  summarise(
    projects = n(),
    committed_money = round(sum(commit_total, na.rm = TRUE)/1e6, 1), #I don't know if I need this...
    adopted_money = round(sum(adopt_total, na.rm = TRUE)/1e6, 1),
    spent_money = round(sum(spent_total, na.rm = TRUE)/1e6, 1 ),
    plannedcommit_money = round(sum(plannedcommit_total, na.rm = TRUE)/1e6, 1)
  )

write.csv(cpdb_table, "cleaned_table.csv")
write.csv(cpdb_final, "Table for QGIS.csv")

# 7. plotting a bar graph to map out how much as been spent and what are commitments
cp_chart <- cpdb_table |> 
  select(
    omb_category,
    flood_group,
    `Commmitted Funding` = committed_money,
    `Cummulative Funding Spent as of 2026`  = spent_money
  ) |> 
  pivot_longer(
    cols      = c(`Commmitted Funding`, `Cummulative Funding Spent as of 2026`),
    names_to  = "budget_stage",
    values_to = "millions"
  ) |> 
  mutate(
    budget_stage = factor(
      budget_stage,
      levels = c("Commmitted Funding", "Cummulative Funding Spent as of 2026")
    )
  )

resiliency_plot <- ggplot(
  cp_chart,
  aes(x = reorder(omb_category, millions), y = millions, fill = budget_stage)
) +
  geom_col(position = position_dodge(width = 0.72), width = 0.68) +
  coord_flip() +
  scale_x_discrete(
    labels = function(x) str_wrap(x, width = 40) 
    # Wraps long category labels so bars get more horizontal room
  ) +
  scale_y_continuous(
    breaks = seq(0, 3000, by = 500),
    labels = function(x) {
      ifelse(x >= 1000,
             paste0("$", x / 1000, "B"),
             paste0("$", x, "M"))
    }
    ) +
  scale_fill_manual(
    values = c(
      "Commmitted Funding" = "#1b4965",
      "Cummulative Funding Spent as of 2026"  = "#62b6cb"
    )
  ) +
  labs(
    title    = "Majority of Capital Funding for Resiliency-Related Capital Projects\nare Allocated to Neighborhood-Scale Coastal Resiliency Projects",
    subtitle = "Commmitted Funding vs. Total Funding Spent as of 2026",
    x        = NULL,
    y        = "Funding ($ Millions)",
    fill     = NULL,
    caption  = "Source: New York City Department of City Planning Database - Capital Projects Database (FY26exec)"
  ) +
  guides(fill = guide_legend(ncol = 1,
         keyheight = unit(0.4, "cm"),
         keywidth  = unit(0.4, "cm")
         )
  )+
  theme_minimal(base_size = 11) +
  theme (
    legend.position = "bottom",
    legend.justification = "left",
    legend.box = "vertical",
    legend.box.just = "left",
    legend.location = "plot",
    legend.spacing.y     = unit(0.1, "cm"), 
    legend.box.spacing   = unit(0.15, "cm"),
    panel.grid.major.y  = element_blank(),
    plot.title          = element_text(face = "bold"),
    plot.title.position = "plot",
    plot.margin         = margin(5, 10, 5, 5)
  )
print(resiliency_plot)

# 8. Chart: Mappable vs. Unmapped Resiliency Funding
poly_summary <- cpdb_final |> 
  group_by(omb_category, spatial_type) |> 
  summarise(
    projects = n(),
    commit_M = round(sum(commit_total, na.rm = TRUE)/1e6, 1),
    .groups = "drop"
  )

poly_plot <- ggplot(
  poly_summary,
  aes(x = reorder(omb_category, commit_M, sum), y = commit_M, fill = spatial_type)
) +
  geom_col(width = 0.7) +
  coord_flip() +
  scale_y_continuous(
    labels = function(x) {
      ifelse(x >= 1000,
             paste0("$", x / 1000, "B"),
             paste0("$", x, "M"))
    }
  ) +
  scale_fill_manual(
    values = c(
      "Funding Mapped by Polygons" = "#1b4965",
      "Funding Mapped by Points" = "#62b6cb",
      "Unmapped Funding" = "#e07a5f"
    )
  ) +
  labs(
    title    = "Half of Resiliency-related Capital Funding Can't be Traced on a Map",
    subtitle = "Tracking FY26 Capital Funding By What is Mappable and What isn't Mappable",
    x        = NULL,
    y        = "Committed Funding ($ Millions)",
    fill     = NULL,
    caption  = "Source: New York City Department of City Planning Database - Capital Projects Database (FY26exec)"
  ) +
  theme_minimal(base_size = 11) +
  theme (
    legend.position = "bottom",
    legend.justification = "left",
    legend.box = "vertical",
    legend.box.just = "left",
    legend.location = "plot",
    panel.grid.major.y  = element_blank(),
    plot.title          = element_text(face = "bold"),
    plot.title.position = "plot",
    plot.margin         = margin(5, 10, 5, 5)
  )

print(poly_plot)

#9. Quantifying how much funding can't be tracked
tracking_summary <- cpdb_final |>
  mutate(
    tracking_status = if_else(spatial_type == "Unmapped Funding", "Untracked (Unmapped)", "Tracked (Mapped: Poly + Pts)")
  ) |>
  group_by(tracking_status) |>
  summarise(
    projects = n(),
    pct_projects = round(n() / nrow(cpdb_final) * 100, 1),
    committed_M = round(sum(commit_total, na.rm = TRUE) / 1e6, 1),
    pct_committed = round(sum(commit_total, na.rm = TRUE) / sum(cpdb_final$commit_total, na.rm = TRUE) * 100, 1),
    .groups = "drop"
  )