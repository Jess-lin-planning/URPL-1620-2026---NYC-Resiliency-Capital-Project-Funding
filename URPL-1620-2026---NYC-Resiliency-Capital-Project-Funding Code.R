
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
      in_poly ~ "Polygon Mapped",
      in_points  ~ "Point Mapped",
      TRUE    ~ "Unmapped (No Geometry)"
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

# 7. plotting a bar graph to map out how much as been spent and what is the planned committments
cp_chart <- cpdb_table |> 
  select(
    omb_category,
    flood_group,
    `Planned (4-Yr Plan)` = plannedcommit_money,
    `Spent (Cumulative)`  = spent_money
  ) |> 
  pivot_longer(
    cols      = c(`Planned (4-Yr Plan)`, `Spent (Cumulative)`),
    names_to  = "budget_stage",
    values_to = "millions"
  ) |> 
  mutate(
    budget_stage = factor(
      budget_stage,
      levels = c("Planned (4-Yr Plan)", "Spent (Cumulative)")
    )
  )

resiliency_plot <- ggplot(
  cp_chart,
  aes(x = reorder(omb_category, millions), y = millions, fill = budget_stage)
) +
  geom_col(position = position_dodge(width = 0.72), width = 0.68) +
  coord_flip() +
  scale_y_continuous(labels = function(x) paste0("$", format(x, big.mark = ",", trim = TRUE), "M")) +
  scale_fill_manual(
    values = c(
      "Planned (4-Yr Plan)" = "#1b4965",
      "Spent (Cumulative)"  = "#62b6cb"
    )
  ) +
  labs(
    title    = "Majority of Capital Funding for Resiliency-Related Capital Projects 
    are Allocated to Neighborhood-Scale Coastal Resiliency Projects",
    subtitle = "4-year planned commitments vs. cumulative spending to date (FY2026 Exec CPDB)",
    x        = NULL,
    y        = "Funding ($ Millions)",
    fill     = "Budget Stage",
    caption  = "Source: NYC DCP Capital Projects Database (FY2026 Executive)."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position    = "top",
    panel.grid.major.y = element_blank(),
    plot.title         = element_text(face = "bold"),
    plot.title.position = "plot",
    plot.margin        = margin(15, 15, 15, 15)
  )
print(resiliency_plot)

# 8. Chart: Mappable vs. Unmapped Resiliency Funding (Option 1)
poly_summary <- cpdb_final |> 
  mutate(
    spatial_type = factor(
      spatial_type,
      levels = c("Polygon Mapped", "Point Mapped", "Unmapped (No Geometry)")
    )
  ) |> 
  group_by(omb_category, spatial_type) |> 
  summarise(
    projects  = n(),
    planned_M = round(sum(plannedcommit_total, na.rm = TRUE) / 1e6, 1),
    .groups   = "drop"
  )

poly_plot <- ggplot(
  poly_summary,
  aes(x = reorder(omb_category, planned_M, sum), y = planned_M, fill = spatial_type)
) +
  geom_col(width = 0.7) +
  coord_flip() +
  scale_y_continuous(labels = function(x) paste0("$", format(x, big.mark = ",", trim = TRUE), "M")) +
  scale_fill_manual(
    values = c(
      "Polygon Mapped"         = "#1b4965",
      "Point Mapped"           = "#62b6cb",
      "Unmapped (No Geometry)" = "#e07a5f"
    )
  ) +
  labs(
    title    = "An Overwhelming Amount of Capital Funding for Resiliency Can't be Mapped",
    subtitle = "4-year planned commitments by CPDB spatial geometry type (FY2026 Exec CPDB)",
    x        = NULL,
    y        = "Planned Commitments ($ Millions)",
    fill     = NULL,
    caption  = "Source: NYC DCP Capital Projects Database (FY2026 Executive)."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position     = "top",
    panel.grid.major.y  = element_blank(),
    plot.title          = element_text(face = "bold"),
    plot.title.position = "plot",
    plot.margin         = margin(15, 15, 15, 15)
  )

print(poly_plot)
