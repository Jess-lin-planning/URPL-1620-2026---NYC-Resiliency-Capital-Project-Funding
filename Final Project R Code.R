library (tidyverse)
library (janitor)

#read csv and cleanup

cpdb_projects <- read.csv("cpdb_projects_26exec.csv") |> 
  clean_names() |> 
  mutate (plannedcommit_nccstate = as.numeric(plannedcommit_nccstate),
          plannedcommit_nccfederal = as.numeric(plannedcommit_nccfederal),
          plannedcommit_nccother = as.numeric(plannedcommit_nccother),
          plannedcommit_noncitycost = as.numeric(plannedcommit_noncitycost)
  )

#selecting funding columns that are the most necessary
# committed budget = entire contract amount is registered as a commitment in that year
# allocated = what was actually allocated in the contract
# spent = what was spent in the construction
projects_clean <- cpdb_projects |> 
  select(maprojid,magencyacro, magencyname, description, projectid, plannedcommit_total, commit_total, adopt_total, spent_total)

#parse through description columns for as many resiliency-related projects
cpdb_resiliency <- projects_clean |> 
  mutate(
    desc_lower = str_to_lower(coalesce(description, "")),
    id_lower   = str_to_lower(coalesce(maprojid, "")),
    resiliency_type = case_when(
      str_detect(desc_lower, "resilien|climate|flood|storm\\s*surge|sea\\s*level|tidal|cloudburst|\\bsandy\\b|\\bida\\b") |
        str_detect(id_lower, "sandy|ida|resil|flood") ~ "Direct Resiliency & Storm Recovery",
      
      str_detect(desc_lower, "seawall|bulkhead|shoreline|levee|\\bberm\\b|revetment|dune|wetland|marsh|esplanade|waterfront") ~ "Coastal & Shoreline Protection",
      
      str_detect(desc_lower, "green\\s*infra|^gi\\s*-|bioswale|rain\\s*garden|permeable|porous|storm\\s*water|stormwater|bluebelt|\\bcso\\b|combined\\s*sewer|drainage|detention|retention") ~ "Stormwater & Green Infrastructure",
      
      str_detect(desc_lower, "storm\\s*sewer|sanitary\\s*and\\s*storm|trunk\\s*sewer|pump(ing)?\\s*station|outfall|culvert|catch\\s*basin") ~ "Gray Sewer & Pumping",
      
      TRUE ~ NA_character_
    )
  ) |> 
  filter(!is.na(resiliency_type))

# Quick check: counts and funding by category and agency
cpdb_resiliency |> 
  group_by(resiliency_type) |> 
  summarize(
    projects = n(),
    planned_B = sum(plannedcommit_total, na.rm = TRUE) / 1e9,
    committed_B = sum(commit_total, na.rm = TRUE) / 1e9,
    spent_B = sum(spent_total, na.rm = TRUE) / 1e9
  )
