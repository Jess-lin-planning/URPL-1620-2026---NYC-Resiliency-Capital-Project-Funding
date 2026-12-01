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

projects_clean <- cpdb_projects |> 
  select(magencyacro, magencyname, description, projectid, plannedcommit_total, adopt_total, spent_total)
