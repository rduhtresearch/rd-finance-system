# =============================================================================
# modules/posting_lines_preprocess.R
# Prepare Step 6 posting lines for EDGE template generation.
# =============================================================================

#' Ensure required columns are present for EDGE preprocessing.
ensure_edge_input_columns <- function(data) {
  if (is.null(data)) return(data.frame())
  df <- data

  defaults <- list(
    row_id = seq_len(nrow(df)),
    scenario_id = "A",
    posting_line_type_id = "DIRECT",
    contract_cost = NA_real_,
    sheet_name = NA_character_,
    Activity = NA_character_,
    staff_group = NA_character_,
    Study_Arm = NA_character_,
    Visit = NA_character_,
    Visit_Label = NA_character_,
    study_name = NA_character_
  )

  for (col in names(defaults)) {
    if (!col %in% names(df)) {
      df[[col]] <- defaults[[col]]
    }
  }

  df
}

#' Rebalance posting lines so adjusted amounts align with contract cost totals.
adjust_posting_lines_for_edge <- function(posting_lines) {
  if (is.null(posting_lines) || nrow(posting_lines) == 0) return(data.frame())

  df <- ensure_edge_input_columns(posting_lines)
  df$posting_amount <- suppressWarnings(as.numeric(df$posting_amount))
  df$contract_cost <- suppressWarnings(as.numeric(df$contract_cost))

  df |>
    dplyr::group_by(row_id, scenario_id) |>
    dplyr::mutate(
      base_sum = sum(posting_amount, na.rm = TRUE),
      contract_price = {
        rounded <- round(contract_cost, 0)
        if (all(is.na(rounded))) base_sum else rounded[!is.na(rounded)][1]
      },
      multiplier = dplyr::if_else(base_sum == 0, 0, contract_price / base_sum),
      adjusted_amount = dplyr::if_else(base_sum == 0, 0, round(posting_amount * multiplier, 2))
    ) |>
    dplyr::mutate(
      residual = round(contract_price - sum(adjusted_amount, na.rm = TRUE), 2),
      has_direct = any(posting_line_type_id == "DIRECT", na.rm = TRUE),
      direct_row_idx = if (has_direct[1]) min(which(posting_line_type_id == "DIRECT")) else 1L,
      is_residual_row = row_number() == direct_row_idx,
      adjusted_amount = dplyr::if_else(
        is_residual_row,
        round(adjusted_amount + residual, 2),
        adjusted_amount
      ),
      adjusted_sum_check = round(sum(adjusted_amount, na.rm = TRUE), 2),
      diff_check = round(contract_price - adjusted_sum_check, 2)
    ) |>
    dplyr::ungroup() |>
    dplyr::select(-has_direct, -direct_row_idx, -is_residual_row)
}

#' Assign deterministic EDGE keys to special and main-arm posting groups.
assign_edge_keys <- function(data) {
  if (is.null(data) || nrow(data) == 0) {
    out <- ensure_edge_input_columns(data.frame())
    out$edge_key <- character(0)
    return(out)
  }

  df <- ensure_edge_input_columns(data)
  special_sheets <- c("Unscheduled Activities", "Setup & Closedown", "Pharmacy")

  special_keys <- df |>
    dplyr::filter(sheet_name %in% special_sheets) |>
    dplyr::distinct(sheet_name, Activity, row_id, staff_group, Study_Arm) |>
    dplyr::arrange(sheet_name, Study_Arm, row_id, Activity, staff_group) |>
    dplyr::mutate(edge_key_special = sprintf("EDGE-%04d", dplyr::row_number()))

  main_start <- nrow(special_keys)

  main_keys <- df |>
    dplyr::filter(!sheet_name %in% special_sheets) |>
    dplyr::distinct(Study_Arm, Visit) |>
    dplyr::arrange(Study_Arm, Visit) |>
    dplyr::mutate(edge_key_main = sprintf("EDGE-%04d", dplyr::row_number() + main_start))

  df |>
    dplyr::left_join(
      special_keys,
      by = c("sheet_name", "Activity", "row_id", "staff_group", "Study_Arm")
    ) |>
    dplyr::left_join(main_keys, by = c("Study_Arm", "Visit")) |>
    dplyr::mutate(edge_key = dplyr::coalesce(edge_key_special, edge_key_main)) |>
    dplyr::select(-edge_key_special, -edge_key_main)
}

#' Full preprocessing pipeline for EDGE template build input.
preprocess_posting_lines_for_edge <- function(posting_lines) {
  posting_lines |>
    adjust_posting_lines_for_edge() |>
    assign_edge_keys()
}
