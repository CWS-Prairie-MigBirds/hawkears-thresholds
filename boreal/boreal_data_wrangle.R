## Download all boreal ARU projects for the HawkEars threshold analysis
## Boreal counterpart of prairie_region/bcr11_data_wrangle.R (same approach):
## download main + AI reports for every project, combine, drop coordinates,
## save one file that boreal/he_evaluate_wildtrax.R reads.
##
## Output: boreal/data/wt_boreal_projects_main_ai.rds  (list: ai, main)
## boreal/data/ is in .gitignore, so this raw file never goes to GitHub.

#1. Load libraries----

library(tidyverse)
library(wildrtrax)
library(data.table)
library(here)

#2. Login to WildTrax----
# Either WT_USERNAME / WT_PASSWORD in ~/.Renviron (Meg), or a local
# wt_login.R that sets them (Janine). wt_login.R is not in the repo.

if (file.exists(here("wt_login.R"))) source(here("wt_login.R"))
wt_auth()

#3. Pick the projects----
# 3456 = the boreal project validated so far. Add the other boreal projects
# whose recordings have been run through HawkEars on WildTrax AND transcribed.
# The Churchill grid recordings (local HawkEars scores in the "Grids" Drive
# folder) can be added here once they're uploaded and transcribed; then use
# boreal/churchill_local_scores.R to evaluate the local scores against them.

BOREAL_PROJECTS <- c(3456)

# Helper to find candidates: list your ARU projects and search by name
projects <- wt_get_projects(sensor = "ARU")
projects %>%
  filter(str_detect(project, regex("boreal|BBMP|churchill|wapusk|PONI|nelson",
                                   ignore_case = TRUE))) %>%
  select(project_id, project, any_of(c("organization", "status", "tasks", "year"))) %>%
  print(n = 50)

projs_HE <- projects %>% filter(project_id %in% BOREAL_PROJECTS)
stopifnot(nrow(projs_HE) == length(BOREAL_PROJECTS))

#4. Download the data----
# Takes a while with many projects

# project_id is added to each table: the AI report doesn't carry it
wt_main <- purrr::map(.x = projs_HE$project_id,
                      .f = ~ wt_download_report(project_id = .x, sensor_id = "ARU",
                                                reports = c("main")) %>%
                        mutate(project_id = .x))

wt_ai <- purrr::map(.x = projs_HE$project_id,
                    .f = ~ wt_download_report(project_id = .x, sensor_id = "ARU",
                                              reports = c("ai")) %>%
                      mutate(project_id = .x))

df_main <- rbindlist(wt_main, fill = TRUE)
df_ai   <- rbindlist(wt_ai, fill = TRUE)

# Tasks with no method are usually untranscribed placeholders
check <- df_main %>% filter(is.na(task_method))
nrow(check)

# How much is there per project? (tasks transcribed, AI detections)
df_main %>% distinct(project_id, task_id) %>% count(project_id, name = "tasks")
df_ai %>% count(project_id, version, name = "ai_detections")

## remove lat longs to hide locations
df_main[, c("latitude", "longitude")] <- NA

#5. Save----

dir.create(here("boreal", "data"), recursive = TRUE, showWarnings = FALSE)
saveRDS(list(df_ai, df_main), here("boreal", "data", "wt_boreal_projects_main_ai.rds"))
