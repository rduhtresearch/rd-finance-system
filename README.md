# NHS Research Finance Tool

A five-step Shiny application for processing ICT costing templates and generating finance posting plans.

## Prerequisites

```r
install.packages(c(
  "shiny", "bslib", "DT", "dplyr", "tidyr", "purrr",
  "openxlsx", "stringr", "DBI", "duckdb", "rlang",
  "readr", "shinyjs", "plotly"
))
```

## First-time Setup

Run once to initialise all databases and sample data:

```r
source("setup.R")
```

This creates `~/nhs_finance_app_data/` containing:
- `finance_rules_AH.duckdb` — distribution rules, amount map, routing rules (Scenario A, COMM_AH_V1)
- `ict_local.duckdb`        — ICT costing table (populated during processing)
- `app_data.duckdb`         — study sessions, overrides, audit log, organisation master

## Launch

```r
shiny::runApp("app.R")
```

## File Structure

```
├── app.R                        # Main Shiny application
├── setup.R                      # Database initialisation
├── pipeline_fixed.r             # Stage A + B pipeline (unchanged)
├── add_study_arm.r              # Study arm assignment (unchanged)
├── posting_test.r               # Posting plan engine (unchanged)
├── modules/
│   ├── pipeline_backend.R       # Validation, stacking, DB persistence
│   ├── posting_backend.R        # Posting preparation helpers
│   └── ui_components.R          # Reusable UI components
└── www/
    └── styles.css               # Complete design language
```

## Workflow

| Step | Screen              | What happens                                                   |
|------|---------------------|----------------------------------------------------------------|
| 1    | Study Intake        | Enter study name, CPMS ID, scenario, MFF rate, organisations, upload file |
| 2    | Validation          | Pre-flight check runs; pipeline processes the workbook         |
| 3    | Classification      | Review auto-detected categories; apply overrides; live cost total updates |
| 4    | Plan Preview        | Posting plan generated; destination and arm summaries shown    |
| 5    | Approve & Export    | Full line detail and audit view; approve; download CSV or Excel |

## Database Paths

Defaults to `~/nhs_finance_app_data/`. Override with environment variables:

```r
Sys.setenv(NHS_SETUP_DIR = "/your/path")
shiny::runApp("app.R")
```

## Notes

- Only **Scenario A** has sample rules configured in `setup.R`. Add rows to `dist_rules`, `amount_map`, and `routing_rules` in `finance_rules_AH.duckdb` for additional scenarios.
- `pipeline_fixed.r` source path was updated from an absolute path to `source('add_study_arm.r')` (relative). All other logic is unchanged.
- The app persists study sessions and audit events to `app_data.duckdb`. Closing the browser does not lose progress.
