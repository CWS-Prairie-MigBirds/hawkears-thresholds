## Wrangle the local HawkEars scores for the Churchill grid recordings
##
## Source: Janine's Drive folder "Grids" (with subfolder "rarities"), files like
##   CHURCH-278-4_20260616_100000_scores.txt
## HawkEars label format: start <tab> end <tab> CODE;score, min score 0.10.
##
## The recordings aren't transcribed in WildTrax yet, so for now this script
##   1. reads every *_scores.txt into one tidy table
##   2. summarises what HawkEars found (per recording, per species)
##   3. writes the list of recordings that need WildTrax tasks
## Part 4 runs the validation once those tasks are transcribed. Because these
## were run locally down to 0.10, they can be evaluated below WildTrax's 0.30 floor.

library(tidyverse)
library(here)
source(here("boreal", "he_evaluate_local.R"))

# Local copy of the Drive "Grids" folder (download it, or the Google Drive for
# desktop path). Subfolders (rarities/) are read too.
SCORES_DIR <- "C:/path/to/Grids"
CLASSIFIER <- "HawkEars (local, Churchill grids)"   # add the HawkEars version used

#1. Read the scores----

det <- he_read_local(SCORES_DIR, format = "audacity", suffix = "_scores",
                     pattern = "_scores\\.txt$", recursive = TRUE,
                     classifier = CLASSIFIER)

# Which subfolder each file came from (Grids vs rarities)
score_files <- list.files(SCORES_DIR, pattern = "_scores\\.txt$", recursive = TRUE)
src <- tibble(file      = sub("_scores\\.txt$", "", basename(score_files)),
              subfolder = if_else(dirname(score_files) == ".", "Grids",
                                  basename(dirname(score_files))))
dups <- src %>% count(file) %>% filter(n > 1)
if (nrow(dups)) message(nrow(dups), " recordings appear in more than one subfolder")

#2. What's in there----

recs <- det %>%
  distinct(file) %>%
  extract(file, c("location", "date", "time"), "^(.+?)_(\\d{8})_(\\d{6})$",
          remove = FALSE) %>%
  mutate(recording_date_time = lubridate::ymd_hms(paste(date, time))) %>%
  left_join(distinct(src, file, .keep_all = TRUE), by = "file") %>%
  select(file, location, recording_date_time, subfolder)

# Files whose names don't parse won't match WildTrax later
filter(recs, is.na(location))

recs %>%
  group_by(subfolder) %>%
  summarise(recordings = n(), locations = n_distinct(location),
            first = min(recording_date_time), last = max(recording_date_time))

# Max score per recording x species
rec_sp <- det %>%
  filter(!is.na(score)) %>%
  group_by(file, species_code) %>%
  summarise(score = max(score), .groups = "drop")

# Species overview: how many recordings each species reaches a given score in
spp_summary <- rec_sp %>%
  group_by(species_code) %>%
  summarise(recordings_any   = n(),
            recordings_ge_05 = sum(score >= 0.5),
            recordings_ge_08 = sum(score >= 0.8),
            max_score        = max(score)) %>%
  arrange(desc(recordings_ge_05))
print(spp_summary, n = 40)

# Species per recording at 0.5 (a rough sense of how busy each recording is)
recs <- recs %>%
  left_join(rec_sp %>% filter(score >= 0.5) %>% count(file, name = "species_ge_05"),
            by = "file") %>%
  mutate(species_ge_05 = replace_na(species_ge_05, 0L))

#3. Save----
# boreal/data/ is git-ignored: these stay on your computer

dir.create(here("boreal", "data"), recursive = TRUE, showWarnings = FALSE)
saveRDS(det, here("boreal", "data", "churchill_local_scores.rds"))
write_csv(recs %>% arrange(location, recording_date_time),
          here("boreal", "data", "churchill_recordings_to_transcribe.csv"))
write_csv(spp_summary, here("boreal", "data", "churchill_species_summary.csv"))

#4. Once the recordings are transcribed in WildTrax----
# a) add the Churchill project ID to BOREAL_PROJECTS in boreal_data_wrangle.R
#    and re-run it (or download that project on its own)
# b) WildTrax location names must match the file names (CHURCH-278-4) and the
#    recording times must match; otherwise pass file_lookup = (file, recording_id)
# c) then:
#
# data <- readRDS(here("boreal", "data", "wt_boreal_projects_main_ai.rds"))
# res  <- he_evaluate_classifier(data, det,
#                                suffix        = "_scores",
#                                classifier    = CLASSIFIER,
#                                resolution    = "task",
#                                by_species    = TRUE,
#                                return_paired = TRUE)
# res$metrics        # precision / recall / F by species x threshold, from 0.10
# res$paired         # unit x species table; the figure code in
#                    # he_evaluate_wildtrax.R (count_at() onward) runs on it
