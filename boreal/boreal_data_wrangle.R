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

# 428 = Boreal Bird Monitoring Program - Prairie Region (2016-ongoing).
#       Too big for the API download, so it's read from a WildTrax web export
#       (see LOCAL_EXPORTS below).
BOREAL_PROJECTS <- c(3456, 428)

# Projects read from a WildTrax web download instead of the API.
# The *_main_report.csv and *_ai_report.csv are copied into
# boreal/data/wildtrax_<id>/ (git-ignored) the first time, then read from there.
LOCAL_EXPORTS <- list(
  "428" = "C:/Users/megre/OneDrive/Desktop/Projects and Scripts/LCSP_wetlands/data/raw/bbmp aru"
)

# Keep morning recordings only (03:00-10:59), as in the prairie set.
# 428 also has dusk and nocturnal recordings; FALSE keeps everything.
MORNING_ONLY <- TRUE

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
# One project and one report at a time, with retries and a fresh login between
# tries (big projects like 428 can time out, and the login token expires).
# Each download is cached in boreal/data/, so re-running skips what's done.

dir.create(here("boreal", "data"), recursive = TRUE, showWarnings = FALSE)

# Read a WildTrax web export (copy it into the repo's data folder first)
read_local_export <- function(id, report) {
  src  <- LOCAL_EXPORTS[[as.character(id)]]
  dest <- here("boreal", "data", paste0("wildtrax_", id))
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  f_src <- list.files(src, pattern = paste0("_", report, "_report\\.csv$"), full.names = TRUE)
  if (length(f_src) != 1) stop("Expected one *_", report, "_report.csv in ", src)
  f <- file.path(dest, basename(f_src))
  if (!file.exists(f)) {
    message("Copying ", basename(f_src), " (", round(file.size(f_src) / 1e6), " MB) into ", dest)
    stopifnot(file.copy(f_src, f))
  }
  if (report == "main") return(fread(f, showProgress = TRUE))
  # AI report: read only the columns the analysis uses (it's very large)
  hdr  <- names(fread(f, nrows = 0))
  want <- c("organization", "version", "location", "location_id", "recording_date_time",
            "recording_id", "task_id", "species_code", "species_common_name",
            "species_scientific_name", "detection_time", "ai_detection_time",
            "start_s", "confidence", "is_species_allowed_in_project")
  message("AI report columns: ", paste(hdr, collapse = ", "))
  fread(f, select = intersect(want, hdr), showProgress = TRUE)
}

dl <- function(id, report, tries = 3) {
  cache <- here("boreal", "data", paste0("wt_", id, "_", report, ".rds"))
  if (file.exists(cache)) return(readRDS(cache))
  if (as.character(id) %in% names(LOCAL_EXPORTS)) {
    out <- read_local_export(id, report) %>% mutate(project_id = id)
    saveRDS(out, cache)
    return(out)
  }
  for (i in seq_len(tries)) {
    message("Project ", id, " ", report, " report, try ", i, "...")
    out <- tryCatch(wt_download_report(project_id = id, sensor_id = "ARU",
                                       reports = report),
                    error = function(e) { message("  failed: ", conditionMessage(e)); NULL })
    if (!is.null(out)) {
      out <- out %>% mutate(project_id = id)   # the AI report doesn't carry it
      saveRDS(out, cache)
      return(out)
    }
    Sys.sleep(30 * i)
    try(wt_auth(force = TRUE), silent = TRUE)
  }
  warning("Project ", id, " ", report, " report failed after ", tries, " tries; skipped")
  NULL
}

wt_main <- purrr::map(projs_HE$project_id, dl, report = "main")
wt_ai   <- purrr::map(projs_HE$project_id, dl, report = "ai")

# Which ones came through?
tibble(project_id = projs_HE$project_id,
       main = !map_lgl(wt_main, is.null),
       ai   = !map_lgl(wt_ai, is.null))

# API downloads and web exports store some columns differently (dates,
# TRUE vs "t"), so make everything text before stacking, then turn the
# numbers the analysis needs back into numbers.
as_text <- function(d) if (is.null(d)) NULL else
  as_tibble(d) %>% mutate(across(everything(), as.character))

df_main <- rbindlist(map(wt_main, as_text), fill = TRUE) %>%
  mutate(task_duration = as.numeric(task_duration),
         project_id    = as.integer(project_id))
df_ai   <- rbindlist(map(wt_ai, as_text), fill = TRUE) %>%
  mutate(confidence = as.numeric(confidence),
         across(any_of(c("detection_time", "ai_detection_time", "start_s")), as.numeric),
         project_id = as.integer(project_id))

# One detection-time column whatever the source called it (he_evaluate_wildtrax.R
# uses detection_time to drop detections after the end of the listened task)
if (!"detection_time" %in% names(df_ai)) df_ai$detection_time <- NA_real_
for (alt in intersect(c("ai_detection_time", "start_s"), names(df_ai))) {
  df_ai$detection_time <- coalesce(df_ai$detection_time, df_ai[[alt]])
}
df_ai %>% group_by(project_id) %>%
  summarise(rows = n(), missing_detection_time = sum(is.na(detection_time)))

# Rows per project after stacking (these must not be 0)
df_main %>% count(project_id, name = "main_rows")
stopifnot(nrow(df_main) > 0, nrow(df_ai) > 0)

# The same recording can sit in more than one project (e.g. 3456 and 428).
# Counting it twice would double its TPs / FPs, so keep each recording's
# tasks from one project only (the first in BOREAL_PROJECTS).
shared <- df_main %>% distinct(project_id, recording_id) %>%
  count(recording_id) %>% filter(n > 1)
message(nrow(shared), " recordings are in more than one project")
if (nrow(shared)) {
  keep <- df_main %>% distinct(project_id, recording_id) %>%
    mutate(rank = match(project_id, BOREAL_PROJECTS)) %>%
    group_by(recording_id) %>% slice_min(rank, n = 1, with_ties = FALSE) %>%
    ungroup() %>% select(project_id, recording_id)
  df_main <- df_main %>% semi_join(keep, by = c("project_id", "recording_id"))
  df_ai   <- df_ai   %>% semi_join(keep, by = c("project_id", "recording_id"))
}

# Morning only (as in the prairie set)
if (MORNING_ONLY) {
  # Hour read straight from the text ("2023-06-17 03:11:00" -> 3). Parsing with
  # as.POSIXct() can fail on a whole column when the two sources store the
  # time differently, which silently dropped every task.
  hr <- function(x) {
    x <- as.character(x)
    h <- suppressWarnings(as.integer(sub("^\\S+[ T](\\d{1,2}):.*$", "\\1", x)))
    h[!is.na(x) & !grepl("[ T]\\d{1,2}:", x)] <- 0L   # date with no time = midnight
    h
  }
  print(head(unique(df_main$recording_date_time)))
  print(table(project = df_main$project_id, hour = hr(df_main$recording_date_time),
              useNA = "ifany"))
  before  <- n_distinct(df_main$task_id)
  df_main <- df_main %>% filter(hr(recording_date_time) >= 3, hr(recording_date_time) <= 10)
  df_ai   <- df_ai %>% filter(recording_id %in% df_main$recording_id)
  message("Morning only: kept ", n_distinct(df_main$task_id), " of ", before, " tasks")
  if (!nrow(df_main)) stop("Morning filter removed every task; see the hour table above")
}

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
# Never save an empty file
df_main %>% distinct(project_id, task_id) %>% count(project_id, name = "tasks")
df_ai %>% count(project_id, version, name = "ai_detections")
stopifnot(nrow(df_main) > 0, nrow(df_ai) > 0)
saveRDS(list(df_ai, df_main), here("boreal", "data", "wt_boreal_projects_main_ai.rds"))
