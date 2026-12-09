# =============================================================================
# Export one region's validation results for the GitHub Pages site
#
#   source(here::here("hawkears-validation-site", "R", "export_site_data.R"))
#   export_site_json(paired, main, id = "boreal", label = "Boreal", ...)
#
# Writes docs/data/<id>.json (species-level counts only: no locations,
# recordings or coordinates) and adds/updates the region in docs/data/datasets.json.
# Run it at the end of he_evaluate_wildtrax.R (boreal) or
# he_evaluate_wildtrax_PRA.R (prairie), then commit the two JSON files.
#
# paired : unit x species table from the evaluate script
#          (columns classifier, species_code, human, score; score 0 = not detected)
# main   : the main report used for the analysis (for names, task counts, years)
# =============================================================================

export_site_json <- function(paired, main,
                             id, label,
                             region       = "",
                             description  = "",
                             project_ids  = NULL,
                             time_of_day  = "",
                             unit         = c("task", "recording"),
                             docs_dir     = here::here("docs")) {
  unit <- match.arg(unit)
  stopifnot(all(c("classifier", "species_code", "human", "score") %in% names(paired)))
  thr <- round(seq(0.01, 0.99, by = 0.01), 2)

  paired <- as.data.frame(paired)
  paired <- paired[!is.na(paired$species_code) & paired$species_code != "", ]
  main   <- as.data.frame(main)

  # Common names
  nm <- unique(main[!is.na(main$species_code), c("species_code", "species_common_name")])
  nm <- nm[!duplicated(nm$species_code), ]

  # Project names (needs a WildTrax login; falls back to IDs)
  projects <- NULL
  if (length(project_ids)) {
    pn <- tryCatch(wildrtrax::wt_get_projects(sensor = "ARU"), error = function(e) NULL)
    projects <- lapply(project_ids, function(p) {
      list(id = p,
           name = if (!is.null(pn) && p %in% pn$project_id)
                    pn$project[match(p, pn$project_id)] else paste("Project", p))
    })
  }

  count_species <- function(d) {
    list(code    = d$species_code[1],
         name    = nm$species_common_name[match(d$species_code[1], nm$species_code)],
         n_human = sum(d$human),
         tp      = vapply(thr, function(t) sum(d$human  & d$score >= t - 1e-9), integer(1)),
         fp      = vapply(thr, function(t) sum(!d$human & d$score >= t - 1e-9), integer(1)))
  }

  classifiers <- lapply(split(paired, paired$classifier), function(p) {
    sp <- unname(lapply(split(p, p$species_code), count_species))
    list(name      = p$classifier[1],
         min_score = min(p$score[p$score > 0]),
         pooled    = list(n_human = sum(vapply(sp, `[[`, integer(1), "n_human")),
                          tp      = Reduce(`+`, lapply(sp, `[[`, "tp")),
                          fp      = Reduce(`+`, lapply(sp, `[[`, "fp"))),
         species   = sp)
  })

  unit_col <- if (unit == "task") "task_id" else "recording_id"
  yrs <- suppressWarnings(as.integer(substr(as.character(main$recording_date_time), 1, 4)))

  out <- list(
    meta = list(id          = id,
                label       = label,
                region      = region,
                description = description,
                projects    = projects,
                unit        = unit,
                n_units     = length(unique(main[[unit_col]])),
                n_locations = length(unique(main$location)),
                years       = I(range(yrs, na.rm = TRUE)),
                time_of_day = time_of_day,
                generated   = format(Sys.Date()),
                thresholds  = thr,
                min_n_included = 1),
    classifiers = unname(classifiers))

  dir.create(file.path(docs_dir, "data"), recursive = TRUE, showWarnings = FALSE)
  f <- file.path(docs_dir, "data", paste0(id, ".json"))
  jsonlite::write_json(out, f, auto_unbox = TRUE, digits = NA, null = "null", na = "null")

  # Register the region in datasets.json (keeps the other regions as they are)
  idx_f <- file.path(docs_dir, "data", "datasets.json")
  idx <- if (file.exists(idx_f)) jsonlite::read_json(idx_f) else list()
  entry <- list(id = id, label = label, file = paste0("data/", id, ".json"), status = "ready")
  pos <- which(vapply(idx, function(x) identical(x$id, id), logical(1)))
  if (length(pos)) idx[[pos[1]]] <- entry else idx <- c(idx, list(entry))   # keep its place
  jsonlite::write_json(idx, idx_f, auto_unbox = TRUE, pretty = TRUE)

  message("Wrote ", f, " (", length(out$classifiers), " classifier(s), ",
          out$meta$n_units, " ", unit, "s) and updated datasets.json")
  invisible(f)
}
