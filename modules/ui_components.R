# =============================================================================
# modules/ui_components.R
# Reusable UI components for the NHS Finance Tool
# =============================================================================

STEP_LABELS <- c(
  "Study Intake",
  "Validation",
  "Cost Adjustment",
  "Classification",
  "Plan Preview",
  "Approve & Export"
)

SCENARIO_CHOICES <- c(
  "A — Commercial, full cost recovery" = "A",
  "B — Commercial, partial recovery"   = "B",
  "C — Non-commercial, CRN-costed"     = "C",
  "D — Non-commercial, local-costed"   = "D",
  "E — Collaborative, split costs"     = "E",
  "F — Industry-sponsored, external PI"= "F",
  "G — Grant-funded, overhead included"= "G",
  "H — Custom ruleset"                 = "H"
)

CATEGORY_CHOICES <- c(
  "Auto-detect"    = "AUTO",
  "BASELINE"       = "BASELINE",
  "INVESTIGATION"  = "INVESTIGATION",
  "TRAINING_FEE"   = "TRAINING_FEE",
  "CONSULTANT_FEE" = "CONSULTANT_FEE",
  "SETUP_CLOSEDOWN"= "SETUP_CLOSEDOWN"
)

# ── Application Shell ────────────────────────────────────────────────────────

topbar_ui <- function() {
  tags$div(class = "topbar",
    tags$div(class = "topbar-brand",
      tags$span(class = "topbar-logo", "\u2697"),
      tags$span(class = "topbar-title", "NHS Research Finance")
    ),
    tags$div(class = "topbar-center",
      uiOutput("topbar_study_context")
    ),
    tags$div(class = "topbar-actions",
      actionButton("btn_new_study", label = NULL, icon = icon("plus"),
                   class = "btn-icon", title = "New Study"),
      actionButton("btn_library_top", label = NULL, icon = icon("book"),
                   class = "btn-icon", title = "Study Library")
    )
  )
}

sidebar_ui <- function() {
  tags$div(class = "sidebar",
    tags$div(class = "sidebar-section-label", "WORKFLOW"),
    uiOutput("sidebar_steps"),
    tags$div(class = "sidebar-divider"),
    tags$div(class = "sidebar-section-label", "DATABASE"),
    uiOutput("db_status_ui"),
    tags$div(style = "flex:1"),
    tags$div(class = "sidebar-footer",
      uiOutput("sidebar_study_info")
    )
  )
}

# ── Step Progress Indicator ──────────────────────────────────────────────────

render_step_progress <- function(current_step) {
  tags$div(class = "step-progress",
    lapply(seq_along(STEP_LABELS), function(i) {
      status <- if (i < current_step) "complete" else if (i == current_step) "active" else "pending"
      tags$div(
        class = paste0("step-item step-item--", status),
        tags$div(class = "step-dot",
          if (status == "complete") icon("check") else tags$span(as.character(i))
        ),
        tags$div(class = "step-label", STEP_LABELS[i])
      )
    })
  )
}

# ── Validation Report ────────────────────────────────────────────────────────

render_validation_report <- function(val_result) {
  if (is.null(val_result)) return(NULL)

  render_items <- function(items, type) {
    if (!length(items)) return(NULL)
    icon_name <- switch(type, error = "circle-xmark", warning = "triangle-exclamation", "circle-info")
    lapply(items, function(item) {
      tags$div(class = paste0("validation-item validation-item--", type),
        tags$span(class = "validation-icon", icon(icon_name)),
        tags$div(class = "validation-content",
          if (!is.null(item$sheet) && !is.na(item$sheet))
            tags$span(class = "validation-sheet", paste0(item$sheet, ": ")),
          tags$span(item$message)
        )
      )
    })
  }

  tags$div(class = "validation-report",
    if (val_result$valid)
      tags$div(class = "validation-item validation-item--success",
        tags$span(class = "validation-icon", icon("circle-check")),
        tags$div(class = "validation-content", "All validation checks passed. Ready to process.")
      ),
    render_items(val_result$errors,   "error"),
    render_items(val_result$warnings, "warning"),
    render_items(val_result$info,     "info")
  )
}

# ── Status Badges ────────────────────────────────────────────────────────────

category_badge <- function(cat) {
  type <- switch(cat,
    INVESTIGATION   = "investigation",
    BASELINE        = "baseline",
    TRAINING_FEE    = "training",
    CONSULTANT_FEE  = "consultant",
    SETUP_CLOSEDOWN = "setup",
    "baseline"
  )
  tags$span(class = paste0("badge badge--", type), cat)
}

status_badge <- function(status) {
  type <- switch(status,
    approved = "approved", draft = "draft", error = "error", "draft"
  )
  tags$span(class = paste0("badge badge--", type), toupper(status))
}

# ── Metric Card ──────────────────────────────────────────────────────────────

metric_card <- function(title, value, subtitle = NULL) {
  tags$div(class = "metric-card",
    tags$div(class = "metric-value", value),
    tags$div(class = "metric-title", title),
    if (!is.null(subtitle)) tags$div(class = "metric-subtitle", subtitle)
  )
}

# ── Section Card ─────────────────────────────────────────────────────────────

section_card <- function(title, ..., id = NULL, footer = NULL) {
  tags$div(class = "section-card", id = id,
    tags$div(class = "section-card-header", title),
    tags$div(class = "section-card-body", ...),
    if (!is.null(footer)) tags$div(class = "section-card-footer", footer)
  )
}

# ── Step Action Bar ───────────────────────────────────────────────────────────

step_actions <- function(back_id = NULL, next_id = NULL,
                          next_label = "Continue",
                          next_icon  = "arrow-right",
                          next_class = "btn-primary",
                          extra = NULL) {
  tags$div(class = "step-actions",
    if (!is.null(back_id))
      actionButton(back_id, "Back", icon = icon("arrow-left"), class = "btn-secondary"),
    tags$div(style = "flex:1"),
    extra,
    if (!is.null(next_id))
      actionButton(next_id, next_label, icon = icon(next_icon), class = next_class)
  )
}

# ── Inline Bar (for destination summary) ─────────────────────────────────────

inline_bar <- function(pct) {
  tags$div(class = "inline-bar-wrap",
    tags$div(class = "inline-bar-track",
      tags$div(class = "inline-bar-fill",
               style = paste0("width:", max(0, min(100, round(pct, 1))), "%"))
    ),
    tags$span(class = "inline-bar-label", paste0(round(pct, 1), "%"))
  )
}

# ── Processing Log ────────────────────────────────────────────────────────────

processing_log_item <- function(label, status = "pending") {
  icon_el <- switch(status,
    complete = icon("check",    class = "log-icon log-icon--complete"),
    active   = icon("spinner",  class = "log-icon log-icon--active fa-spin"),
    error    = icon("xmark",    class = "log-icon log-icon--error"),
    tags$span(class = "log-icon log-icon--pending", "\u2022")
  )
  tags$div(class = paste0("log-item log-item--", status),
    icon_el,
    tags$span(class = "log-label", label)
  )
}

# ── Study Library Card ────────────────────────────────────────────────────────

study_library_card <- function(session_row, resume_id, view_id) {
  step_labels <- c("Intake","Validation","Cost Adjustment","Classification","Preview","Complete")
  step_n <- min(session_row$current_step, length(step_labels))

  tags$div(class = "study-card",
    tags$div(class = "study-card-header",
      tags$div(class = "study-card-name", session_row$study_name %||% "Unnamed Study"),
      status_badge(session_row$status %||% "draft")
    ),
    tags$div(class = "study-card-meta",
      tags$span(class = "study-card-cpms", paste0("CPMS: ", session_row$cpms_id %||% "—")),
      tags$span(class = "study-card-scenario", paste0("Scenario ", session_row$scenario_id %||% "A"))
    ),
    tags$div(class = "study-card-progress",
      tags$span(class = "study-card-step",
                paste0("Step ", step_n, ": ", step_labels[[step_n]]))
    ),
    tags$div(class = "study-card-footer",
      tags$span(class = "study-card-date",
                format(as.POSIXct(session_row$updated_at), "%d %b %Y %H:%M")),
      tags$div(class = "study-card-actions",
        if (session_row$current_step < 6)
          actionButton(paste0(resume_id, "_", session_row$study_id), "Resume",
                       class = "btn-sm btn-primary"),
        actionButton(paste0(view_id, "_", session_row$study_id), "View",
                     class = "btn-sm btn-secondary")
      )
    )
  )
}

# ── Empty State ───────────────────────────────────────────────────────────────

empty_state <- function(icon_name, heading, body_text, action = NULL) {
  tags$div(class = "empty-state",
    tags$div(class = "empty-state-icon", icon(icon_name)),
    tags$div(class = "empty-state-heading", heading),
    tags$div(class = "empty-state-body", body_text),
    if (!is.null(action)) tags$div(class = "empty-state-action", action)
  )
}
