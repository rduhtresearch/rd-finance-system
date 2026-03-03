# =============================================================================
# modules/posting_backend.R
# Data preparation helpers for the posting plan engine.
# generate_posting_plan() is sourced from posting_test.r.
# =============================================================================

#' Prepare the classified activity dataframe for generate_posting_plan().
#' Merges study metadata (provider_org, pi_org) and applies overrides.
prepare_for_posting <- function(classified_df, study_meta) {
  df <- classified_df

  # Inject routing context from study metadata
  df$provider_org <- study_meta$provider_org %||% NA_character_
  df$pi_org       <- study_meta$pi_org       %||% NA_character_

  # Ensure required identity columns present
  if (!"study_name" %in% names(df)) df$study_name <- study_meta$study_name %||% NA_character_
  if (!"cpms_id"    %in% names(df)) df$cpms_id    <- study_meta$cpms_id    %||% NA_character_

  df
}

#' Format a posting amount for display (£ with commas, 2dp).
fmt_gbp <- function(x) paste0("\u00a3", formatC(round(as.numeric(x), 2), format = "f", digits = 2, big.mark = ","))

#' Compute destination summary table for the plan preview.
summarise_destinations <- function(posting_plan) {
  if (is.null(posting_plan) || nrow(posting_plan) == 0)
    return(data.frame(Destination = character(), Lines = integer(), Amount = numeric(), Share = numeric()))

  total <- sum(posting_plan$posting_amount, na.rm = TRUE)

  posting_plan |>
    dplyr::group_by(Destination = destination_bucket) |>
    dplyr::summarise(Lines = dplyr::n(), Amount = sum(posting_amount, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(Share = round(Amount / total * 100, 1)) |>
    dplyr::arrange(dplyr::desc(Amount))
}

#' Compute posting summary by Study Arm.
summarise_by_arm <- function(posting_plan) {
  if (is.null(posting_plan) || nrow(posting_plan) == 0) return(data.frame())

  total <- sum(posting_plan$posting_amount, na.rm = TRUE)

  posting_plan |>
    dplyr::group_by(`Study Arm` = Study_Arm) |>
    dplyr::summarise(Lines = dplyr::n(), Amount = sum(posting_amount, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(Share = round(Amount / total * 100, 1)) |>
    dplyr::arrange(dplyr::desc(Amount))
}
