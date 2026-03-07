# =============================================================================
# modules/edge_template_builder.R
# Build export-ready EDGE template data frames.
# =============================================================================

EDGE_TEMPLATE_COLUMNS <- c(
  "EDGE Project ID",
  "Template Name",
  "Template Level (Project | Participant | ProjectSite)",
  "Project Arm (Participant only)",
  "Project Site Name (ProjectSite only)",
  "Cost Item Description",
  "Analysis Code",
  "Cost Category",
  "Default Cost",
  "Currency",
  "Department",
  "Overhead Cost",
  "Time"
)

empty_edge_template <- function() {
  out <- as.data.frame(matrix(ncol = length(EDGE_TEMPLATE_COLUMNS), nrow = 0))
  names(out) <- EDGE_TEMPLATE_COLUMNS
  out
}

#' Build one EDGE template for a special sheet.
build_edge_template_special <- function(data) {
  if (is.null(data) || nrow(data) == 0) return(empty_edge_template())

  data |>
    dplyr::mutate(
      adjusted_amount = suppressWarnings(as.numeric(adjusted_amount)),
      Activity = as.character(Activity)
    ) |>
    dplyr::summarise(
      total = sum(adjusted_amount, na.rm = TRUE),
      .by = c(Study_Arm, sheet_name, Activity, row_id, staff_group, edge_key)
    ) |>
    dplyr::mutate(
      Full_Visit_Name = paste0("VISIT - ", stringr::str_replace_all(Activity, "\\.", " ")),
      `EDGE Project ID` = NA_character_,
      `Template Name` = Study_Arm,
      `Template Level (Project | Participant | ProjectSite)` = "Participant",
      `Project Arm (Participant only)` = NA_character_,
      `Project Site Name (ProjectSite only)` = NA_character_,
      `Cost Item Description` = Full_Visit_Name,
      `Analysis Code` = edge_key,
      `Cost Category` = "Research Cost",
      `Default Cost` = total,
      `Currency` = "GBP",
      `Department` = NA_character_,
      `Overhead Cost` = NA_character_,
      `Time` = NA_character_
    ) |>
    dplyr::select(dplyr::all_of(EDGE_TEMPLATE_COLUMNS))
}

#' Build one EDGE template for a main study arm.
build_edge_template_main <- function(data) {
  if (is.null(data) || nrow(data) == 0) return(empty_edge_template())

  enriched <- data |>
    dplyr::mutate(
      adjusted_amount = suppressWarnings(as.numeric(adjusted_amount)),
      Visit = as.character(Visit),
      Visit_Label = if ("Visit_Label" %in% names(data)) as.character(Visit_Label) else NA_character_,
      Visit_Label = dplyr::coalesce(Visit_Label, Visit)
    )

  enriched |>
    dplyr::summarise(
      total = sum(adjusted_amount, na.rm = TRUE),
      Visit_Label = dplyr::first(Visit_Label),
      .by = c(study_name, Visit, Study_Arm, edge_key)
    ) |>
    dplyr::mutate(
      Full_Visit_Name = paste0("VISIT - ", stringr::str_replace_all(Visit_Label, "\\.", " ")),
      `EDGE Project ID` = NA_character_,
      `Template Name` = Study_Arm,
      `Template Level (Project | Participant | ProjectSite)` = "Participant",
      `Project Arm (Participant only)` = NA_character_,
      `Project Site Name (ProjectSite only)` = NA_character_,
      `Cost Item Description` = Full_Visit_Name,
      `Analysis Code` = edge_key,
      `Cost Category` = "Research Cost",
      `Default Cost` = total,
      `Currency` = "GBP",
      `Department` = NA_character_,
      `Overhead Cost` = NA_character_,
      `Time` = NA_character_
    ) |>
    dplyr::select(dplyr::all_of(EDGE_TEMPLATE_COLUMNS))
}

#' Build all EDGE templates as a named list of data frames.
build_all_edge_templates <- function(data) {
  if (is.null(data) || nrow(data) == 0) return(list())

  required_cols <- c("sheet_name", "Study_Arm", "adjusted_amount", "edge_key",
                     "Activity", "row_id", "staff_group", "Visit")
  df <- data
  for (col in required_cols) {
    if (!col %in% names(df)) df[[col]] <- NA
  }

  special_sheets <- c("Unscheduled Activities", "Setup & Closedown", "Pharmacy")

  special_list <- lapply(special_sheets, function(sheet) {
    sheet_df <- df |>
      dplyr::filter(sheet_name == sheet)
    if (nrow(sheet_df) == 0) return(NULL)
    build_edge_template_special(sheet_df)
  })
  names(special_list) <- special_sheets
  special_list <- special_list[!vapply(special_list, is.null, logical(1))]

  main_arms <- df |>
    dplyr::filter(
      !sheet_name %in% special_sheets,
      !is.na(Study_Arm),
      trimws(Study_Arm) != "",
      !Study_Arm %in% c("Unscheduled Activities", "SSP", "SC")
    ) |>
    dplyr::distinct(Study_Arm) |>
    dplyr::arrange(Study_Arm) |>
    dplyr::pull(Study_Arm)

  main_list <- lapply(main_arms, function(arm) {
    arm_df <- df |>
      dplyr::filter(Study_Arm == arm, !sheet_name %in% special_sheets)
    if (nrow(arm_df) == 0) return(NULL)
    build_edge_template_main(arm_df)
  })
  names(main_list) <- main_arms
  main_list <- main_list[!vapply(main_list, is.null, logical(1))]

  c(special_list, main_list)
}

#' Sanitize a string for folder/file names.
sanitize_edge_name <- function(x, fallback = "study") {
  value <- trimws(as.character(x))
  if (length(value) == 0 || is.na(value) || !nzchar(value)) value <- fallback

  value <- gsub("[^A-Za-z0-9._-]+", "_", value)
  value <- gsub("^_+|_+$", "", value)
  if (!nzchar(value)) value <- fallback
  value
}

#' Build a unique export directory path using study name + timestamp.
build_edge_export_dir <- function(base_dir, study_name, timestamp = Sys.time()) {
  safe_study <- sanitize_edge_name(study_name, fallback = "study")
  stamp <- format(timestamp, "%Y%m%d_%H%M%S")
  candidate <- file.path(base_dir, paste0(safe_study, "_", stamp))

  if (!dir.exists(candidate)) return(candidate)

  idx <- 1L
  repeat {
    alt <- paste0(candidate, "_", idx)
    if (!dir.exists(alt)) return(alt)
    idx <- idx + 1L
  }
}

#' Write EDGE templates to CSV files in the target directory.
write_edge_templates_csv <- function(templates, output_dir) {
  if (is.null(templates) || length(templates) == 0L) return(character(0))

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  template_names <- names(templates)
  if (is.null(template_names)) template_names <- rep("", length(templates))
  if (length(template_names) < length(templates)) {
    template_names <- c(template_names, rep("", length(templates) - length(template_names)))
  }

  safe_names <- vapply(template_names, sanitize_edge_name, character(1), fallback = "template")
  safe_names <- make.unique(safe_names, sep = "_")
  file_paths <- file.path(output_dir, paste0(safe_names, ".csv"))

  for (i in seq_along(templates)) {
    readr::write_csv(templates[[i]], file_paths[[i]], na = "")
  }

  file_paths
}
