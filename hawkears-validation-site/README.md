# HawkEars validation site

GitHub Pages site: https://cws-prairie-migbirds.github.io/hawkears-thresholds/

Shows how well HawkEars detections match human transcription of the same WildTrax
recordings, by region, with species-specific thresholds. Visitors can also run the
same validation on their own WildTrax exports in the browser.

## How the site gets its data

Each region's analysis script exports its results to the site:

| Region | Analysis script | Writes |
|---|---|---|
| Boreal | `boreal/boreal_data_wrangle.R`, then `boreal/he_evaluate_wildtrax.R` | `docs/data/boreal.json` |
| Prairie (BCR 11) | `prairie_region/bcr11_data_wrangle.R`, then `prairie_region/he_evaluate_wildtrax_PRA.R` | `docs/data/prairie.json` |

The last step of each evaluate script ("8. Publish to the website") calls
`export_site_json()` from `hawkears-validation-site/R/export_site_data.R`. It writes
species-level counts only (no locations, recordings or coordinates) and registers
the region in `docs/data/datasets.json`. Then commit and push:

```
docs/data/<region>.json
docs/data/datasets.json
```

GitHub Pages republishes within a few minutes. A region marked `"status": "pending"`
in `datasets.json` shows as greyed out until its file is exported.

To add a region, copy the step-8 block into that region's script with a new `id`.

## Site files

```
docs/index.html          the page
docs/validate.js         in-browser CSV parsing and counting ("Evaluate your data")
docs/data/datasets.json  list of regions shown
docs/data/<region>.json  one file per region
docs/.nojekyll           serve files as-is
```

Settings → Pages: deploy from branch `main`, folder `/docs`.

Preview locally: `python -m http.server -d docs 8000`, then open http://localhost:8000.

## The old automatic workflow

`.github/workflows/update-results.yml` downloads a single project from the WildTrax
API on a schedule and writes `docs/data/results.json`. The site no longer reads that
file, and the API download can't handle large projects like 428. Disable it under
Actions → Update validation results → ⋯ → Disable workflow (or delete the file).

## How the numbers are counted

- **Unit:** presence per task × species.
- **Human truth:** species tagged in the task, restricted to species HawkEars reports
  in the dataset (unknowns, abiotic and out-of-model species are not misses).
- **HawkEars score:** maximum score for the species within the part of the recording
  the listener heard (`detection_time < task_duration`), after removing species not
  allowed in the project.
- **TP / FP / FN** at thresholds 0.01–0.99; precision with Wilson 95% intervals.
- **Groups:** reliable at floor, species threshold, verify (precision target never
  reached), limited data (< 30 human detections or no true positives).
- **Score floor:** WildTrax stores HawkEars scores ≥ 0.30 only; thresholds at the
  floor are shown as "≤ 0.30".

This recall differs from `wildrtrax::wt_evaluate_classifier()`, which leaves out human
tags HawkEars never detected and so starts at recall 1.0. Precision is the same.
