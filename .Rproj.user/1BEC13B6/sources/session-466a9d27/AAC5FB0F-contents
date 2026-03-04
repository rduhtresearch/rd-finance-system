# =============================================================================
# modules/pipeline_backend.R
# ICT validation, classification helpers, and DB persistence layer
# Assumes pipeline_fixed.r has been sourced by app.R
# =============================================================================

# ── Null-coalescing operator ────────────────────────────────────────────────
`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0 && !is.na(a[1]) && a[1] != "") a else b

# =============================================================================
# 1. Pre-flight Validation
# =============================================================================

#' Validate an ICT workbook before processing.
#' Returns a list: valid, sheets, errors, warnings, info, metadata
validate_ict_workbook <- function(file_path) {
  result <- list(valid = TRUE, sheets = character(),
                 errors = list(), warnings = list(), info = list(), metadata = list())

  add <- function(lst, type, msg, sheet = NA_character_) {
    lst[[type]] <- c(lst[[type]], list(list(message = msg, sheet = sheet)))
    lst
  }

  if (!file.exists(file_path)) {
    result <- add(result, "errors", "File not found. Please re-upload.")
    result$valid <- FALSE
    return(result)
  }

  sheets <- tryCatch(openxlsx::getSheetNames(file_path), error = function(e) NULL)
  if (is.null(sheets)) {
    result <- add(result, "errors", "File cannot be opened. Ensure it is a valid .xlsx and not password-protected.")
    result$valid <- FALSE
    return(result)
  }

  result$sheets <- sheets
  result <- add(result, "info", paste0(length(sheets), " sheet(s) detected: ", paste(sheets, collapse = ", ")))

  REQUIRED_COLS <- c("Activity.Cost", "Total.Activity.Cost")

  for (sht in sheets) {
    raw <- tryCatch(openxlsx::read.xlsx(file_path, sheet = sht, colNames = FALSE), error = function(e) NULL)
    if (is.null(raw)) {
      result <- add(result, "warnings", "Sheet could not be read and will be skipped.", sht)
      next
    }

    # Extract metadata
    get_kv <- function(r, key) {
      idx <- which(trimws(as.character(r[[1]])) == key)
      if (!length(idx)) return(NA_character_)
      val <- trimws(as.character(r[[2]][idx[1]]))
      if (is.na(val) || val == "") NA_character_ else val
    }
    study_name <- get_kv(raw, "Study")
    cpms_id    <- get_kv(raw, "Study Id")

    if (is.na(study_name)) {
      result <- add(result, "warnings", "Study name not found in metadata rows.", sht)
    } else {
      result$metadata[[sht]] <- list(study = study_name, cpms_id = cpms_id)
      result <- add(result, "info", paste0("Study: '", study_name, "' | CPMS: ", cpms_id %||% "Not found"), sht)
    }

    # Find header row
    header_row <- which(apply(raw, 1, function(row) all(c("Activity", "Activity Type", "Department") %in% row)))
    if (!length(header_row)) {
      result <- add(result, "warnings", "Section header row (Activity / Activity Type / Department) not found. Sheet will be skipped.", sht)
      next
    }

    # Build section df for checks
    section <- tryCatch({
      d <- raw[header_row[1]:nrow(raw), , drop = FALSE]
      colnames(d) <- make.names(as.character(d[1, ]), unique = TRUE)
      d[-1, , drop = FALSE]
    }, error = function(e) NULL)
    if (is.null(section)) next

    col_names <- names(section)

    # Required columns
    for (col in REQUIRED_COLS) {
      if (!col %in% col_names) {
        result <- add(result, "errors", paste0("Required column '", col, "' not found. Processing will fail."), sht)
        result$valid <- FALSE
      }
    }

    # Activity.Type blanks
    if ("Activity.Type" %in% col_names) {
      n_blank <- sum(is.na(section$Activity.Type) | trimws(as.character(section$Activity.Type)) == "")
      if (n_blank > 0)
        result <- add(result, "warnings",
                      paste0(n_blank, " row(s) have blank Activity.Type — will auto-classify as BASELINE."), sht)
    }

    # MFF row
    if ("Activity.Cost" %in% col_names) {
      has_mff <- any(grepl("Including MFF", as.character(section$Activity.Cost), ignore.case = TRUE))
      if (!has_mff)
        result <- add(result, "warnings", "'Including MFF' row not found — ICT contract cost table may be incomplete.", sht)
    }

    # Zero-cost activities
    if ("Activity.Cost" %in% col_names) {
      costs <- suppressWarnings(as.numeric(as.character(section$Activity.Cost)))
      n_zero <- sum(!is.na(costs) & costs == 0)
      if (n_zero > 0)
        result <- add(result, "warnings", paste0(n_zero, " activity(ies) have £0 cost — verify this is intentional."), sht)
    }
  }

  result
}

# =============================================================================
# 2. Classification Helpers
# =============================================================================

#' Stack all processed sheets into a single dataframe for the classification table.
#' Adds row_id and auto-classification columns.
stack_for_classification <- function(processed_data) {
  if (is.null(processed_data) || length(processed_data) == 0) return(NULL)

  dfs <- purrr::imap(processed_data, function(df, nm) {
    if (is.null(df) || nrow(df) == 0) return(NULL)
    df$sheet_name <- nm
    df
  })
  dfs <- Filter(Negate(is.null), dfs)
  if (!length(dfs)) return(NULL)

  stacked <- dplyr::bind_rows(dfs)
  stacked$row_id <- seq_len(nrow(stacked))

  # Auto-classification
  at_norm <- tolower(trimws(as.character(stacked$Activity.Type)))
  stacked$row_category_auto <- ifelse(grepl("investigation", at_norm), "INVESTIGATION", "BASELINE")
  stacked$calc_tag           <- NA_character_
  stacked$row_category       <- stacked$row_category_auto

  stacked
}

#' Apply a set of override rows (data.frame: row_id, calc_tag) to the stacked df.
apply_overrides <- function(stacked_df, overrides_df) {
  if (is.null(overrides_df) || nrow(overrides_df) == 0) return(stacked_df)

  for (i in seq_len(nrow(overrides_df))) {
    idx <- stacked_df$row_id == overrides_df$row_id[i]
    if (any(idx)) stacked_df$calc_tag[idx] <- overrides_df$calc_tag[i]
  }

  stacked_df$row_category <- dplyr::if_else(
    !is.na(stacked_df$calc_tag) & stacked_df$calc_tag != "",
    stacked_df$calc_tag, stacked_df$row_category_auto
  )
  stacked_df
}

#' Compute a quick cost summary for the classification preview footer.
compute_cost_summary <- function(classified_df, mff_rate = 1.08) {
  if (is.null(classified_df) || nrow(classified_df) == 0)
    return(list(total_raw = 0, total_mff = 0, by_category = data.frame()))

  c_num <- suppressWarnings(as.numeric(as.character(classified_df$Activity.Cost)))
  c_num[is.na(c_num)] <- 0
  classified_df$cost_num <- c_num

  list(
    total_raw    = sum(c_num),
    total_mff    = sum(c_num) * mff_rate,
    by_category  = classified_df |>
      dplyr::group_by(row_category) |>
      dplyr::summarise(n = dplyr::n(), cost = sum(cost_num), .groups = "drop")
  )
}

# =============================================================================
# 3. DB Persistence
# =============================================================================

#' Write an event to the audit log.
write_audit <- function(db_path, event_type, study_id = NA, plan_id = NA, description = "") {
  tryCatch({
    con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path)
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    df <- data.frame(
      event_id    = paste0(gsub("[^A-Za-z0-9]", "", event_type), "_", as.integer(Sys.time() * 1000)),
      event_type  = event_type,
      study_id    = as.character(study_id %||% NA_character_),
      plan_id     = as.character(plan_id  %||% NA_character_),
      description = description,
      created_at  = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      stringsAsFactors = FALSE
    )
    DBI::dbWriteTable(con, "audit_log", df, append = TRUE)
    invisible(TRUE)
  }, error = function(e) invisible(FALSE))
}

#' Upsert a study session.
upsert_study_session <- function(db_path, study_id, study_name = NULL, cpms_id = NULL,
                                  scenario_id = NULL, mff_rate = NULL, provider_org = NULL,
                                  pi_org = NULL, current_step = NULL, file_name = NULL,
                                  status = NULL, ruleset_id = NULL) {
  tryCatch({
    con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path)
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

    now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    existing <- DBI::dbGetQuery(con, "SELECT study_id FROM study_sessions WHERE study_id = ?", params = list(study_id))

    if (nrow(existing) == 0) {
      df <- data.frame(
        study_id = study_id, study_name = study_name %||% NA_character_,
        cpms_id = cpms_id %||% NA_character_, scenario_id = scenario_id %||% "A",
        mff_rate = mff_rate %||% 1.08, provider_org = provider_org %||% NA_character_,
        pi_org = pi_org %||% NA_character_, ruleset_id = ruleset_id %||% "COMM_AH_V1",
        current_step = current_step %||% 1L, file_name = file_name %||% NA_character_,
        status = status %||% "draft", created_at = now, updated_at = now,
        stringsAsFactors = FALSE
      )
      DBI::dbWriteTable(con, "study_sessions", df, append = TRUE)
    } else {
      updates <- list()
      if (!is.null(study_name))   updates$study_name   <- study_name
      if (!is.null(cpms_id))      updates$cpms_id      <- cpms_id
      if (!is.null(scenario_id))  updates$scenario_id  <- scenario_id
      if (!is.null(mff_rate))     updates$mff_rate     <- mff_rate
      if (!is.null(provider_org)) updates$provider_org <- provider_org
      if (!is.null(pi_org))       updates$pi_org       <- pi_org
      if (!is.null(current_step)) updates$current_step <- current_step
      if (!is.null(file_name))    updates$file_name    <- file_name
      if (!is.null(status))       updates$status       <- status
      if (!is.null(ruleset_id))   updates$ruleset_id   <- ruleset_id
      updates$updated_at <- now
      if (length(updates) > 0) {
        set_sql <- paste(paste(names(updates), "= ?"), collapse = ", ")
        DBI::dbExecute(con, paste("UPDATE study_sessions SET", set_sql, "WHERE study_id = ?"),
                       params = c(unname(updates), list(study_id)))
      }
    }
    invisible(TRUE)
  }, error = function(e) { message("upsert_study_session: ", e$message); invisible(FALSE) })
}

#' Load all study sessions (for library view).
load_study_sessions <- function(db_path) {
  tryCatch({
    con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path, read_only = TRUE)
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    DBI::dbGetQuery(con, "SELECT * FROM study_sessions ORDER BY updated_at DESC")
  }, error = function(e) data.frame())
}

#' Load organisations for dropdown.
load_organisations <- function(db_path) {
  tryCatch({
    con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path, read_only = TRUE)
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    DBI::dbGetQuery(con, "SELECT org_id, org_name FROM organisation_master ORDER BY org_name")
  }, error = function(e) data.frame(org_id = character(), org_name = character()))
}

#' Get current MFF rate from the rates table.
get_current_mff_rate <- function(db_path) {
  tryCatch({
    con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path, read_only = TRUE)
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    res <- DBI::dbGetQuery(con, "
      SELECT rate, effective_date, note FROM mff_rates
      WHERE CAST(effective_date AS DATE) <= CURRENT_DATE
      ORDER BY effective_date DESC LIMIT 1")
    if (nrow(res) == 0) list(rate = 1.08, note = "Default")
    else list(rate = res$rate[1], note = res$note[1], effective_date = res$effective_date[1])
  }, error = function(e) list(rate = 1.08, note = "Default"))
}

#' Read ICT costing rows for a study from ict_local.duckdb.
read_ict_costing <- function(db_path, cpms_id) {
  tryCatch({
    con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path, read_only = TRUE)
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    DBI::dbGetQuery(con,
      "SELECT CPMS_ID, Visit_Number, Study_Arm, Visit_Label, Activity_Name, staff_group, ICT_Cost
       FROM ict_costing_tbl WHERE CPMS_ID = ?",
      params = list(cpms_id))
  }, error = function(e) {
    message("read_ict_costing: ", e$message)
    data.frame()
  })
}

#' Write (replace) contract costs for a study in ict_local.duckdb.
#' Returns TRUE on success, FALSE on failure.
write_contract_costs <- function(db_path, cpms_id, df) {
  tryCatch({
    con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path)
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

    # Ensure table exists
    DBI::dbExecute(con, "
      CREATE TABLE IF NOT EXISTS contract_cost_tbl (
        CPMS_ID        VARCHAR NOT NULL,
        Visit_Number   VARCHAR NOT NULL,
        Study_Arm      VARCHAR NOT NULL,
        Activity_Name  VARCHAR,
        staff_group    INTEGER,
        contract_cost  DOUBLE  NOT NULL,
        saved_at       TIMESTAMP DEFAULT current_timestamp
      )")

    DBI::dbExecute(con, "DELETE FROM contract_cost_tbl WHERE CPMS_ID = ?", params = list(cpms_id))

    out <- data.frame(
      CPMS_ID       = df$CPMS_ID,
      Visit_Number  = df$Visit_Number,
      Study_Arm     = df$Study_Arm,
      Activity_Name = df$Activity_Name,
      staff_group   = df$staff_group,
      contract_cost = df$contract_cost,
      saved_at      = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      stringsAsFactors = FALSE
    )
    DBI::dbWriteTable(con, "contract_cost_tbl", out, append = TRUE)
    invisible(TRUE)
  }, error = function(e) {
    message("write_contract_costs: ", e$message)
    invisible(FALSE)
  })
}

#' Save approved posting plan metadata.
save_posting_plan <- function(db_path, plan_id, study_id, scenario_id, ruleset_id,
                               mff_rate, total_amount, total_lines,
                               status = "approved", approved_by = "", approval_comment = "") {
  tryCatch({
    con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path)
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    DBI::dbExecute(con, "DELETE FROM posting_plans_store WHERE plan_id = ?", params = list(plan_id))
    df <- data.frame(
      plan_id = plan_id, study_id = study_id, scenario_id = scenario_id,
      ruleset_id = ruleset_id, mff_rate = mff_rate, total_amount = total_amount,
      total_lines = total_lines, status = status,
      generated_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      approved_at  = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      approved_by  = approved_by, approval_comment = approval_comment,
      stringsAsFactors = FALSE
    )
    DBI::dbWriteTable(con, "posting_plans_store", df, append = TRUE)
    invisible(TRUE)
  }, error = function(e) invisible(FALSE))
}
