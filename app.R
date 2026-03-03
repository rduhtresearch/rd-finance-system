# =============================================================================
# app.R — NHS Research Finance Tool
# Five-step workflow: Intake → Validation → Classification → Preview → Approve
# =============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(DT)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(openxlsx)
  library(stringr)
  library(DBI)
  library(duckdb)
  library(rlang)
  library(readr)
  library(shinyjs)
})

# ── Source backend files ─────────────────────────────────────────────────────
source("pipeline_fixed.r")          # process_workbook, run_stage_a, run_stage_b
source("posting_test.r")            # generate_posting_plan
source("modules/pipeline_backend.R")
source("modules/posting_backend.R")
source("modules/ui_components.R")

# ── DB Paths (override via environment variables if needed) ──────────────────
SETUP_DIR     <- path.expand(Sys.getenv("NHS_SETUP_DIR", "~/nhs_finance_app_data"))
RULES_DB_PATH <- file.path(SETUP_DIR, "finance_rules_AH.duckdb")
APP_DB_PATH   <- file.path(SETUP_DIR, "app_data.duckdb")
ICT_DB_PATH   <- file.path(SETUP_DIR, "ict_local.duckdb")

# Check setup has been run
DB_READY <- file.exists(RULES_DB_PATH) && file.exists(APP_DB_PATH)
if (!DB_READY) message("WARNING: Databases not found. Run source('setup.R') first.")

# =============================================================================
# UI
# =============================================================================

ui <- tagList(
  useShinyjs(),
  
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1")
  ),
  
  tags$div(class = "app-shell",
           
           # ── Topbar ─────────────────────────────────────────────────────────────
           topbar_ui(),
           
           # ── Main layout ─────────────────────────────────────────────────────────
           tags$div(class = "main-layout",
                    
                    # ── Sidebar ──────────────────────────────────────────────────────────
                    sidebar_ui(),
                    
                    # ── Content area ─────────────────────────────────────────────────────
                    tags$div(class = "content-area",
                             uiOutput("main_content")
                    )
           )
  )
)

# =============================================================================
# Server
# =============================================================================

server <- function(input, output, session) {
  
  # ── Reactive State ─────────────────────────────────────────────────────────
  rv <- reactiveValues(
    current_step         = 0,        # 0 = library, 1-6 = workflow steps
    study_id             = NULL,
    study_meta           = list(),   # name, cpms, scenario, mff, provider_org, pi_org
    uploaded_path        = NULL,
    validation           = NULL,
    processed_data       = NULL,     # named list of dfs from process_workbook
    stacked_df           = NULL,     # unified classification df
    overrides            = data.frame(row_id = integer(), calc_tag = character()),
    cost_adjustments     = NULL,     # data.frame: ict rows + contract_cost col
    contract_costs_saved = FALSE,    # gates Next button on step 3
    posting_plan         = NULL,
    plan_generating      = FALSE,
    approval             = list(approved = FALSE, by = "", comment = "", timestamp = NULL),
    process_log          = list(),
    organisations        = data.frame()
  )
  
  # ── Initialise ──────────────────────────────────────────────────────────────
  observe({
    if (DB_READY) {
      rv$organisations <- load_organisations(APP_DB_PATH)
    }
  })
  
  # ── Sidebar ─────────────────────────────────────────────────────────────────
  output$sidebar_steps <- renderUI({
    render_step_progress(max(rv$current_step, 1))
  })
  
  output$sidebar_study_info <- renderUI({
    if (rv$current_step == 0 || is.null(rv$study_meta$study_name)) return(NULL)
    tags$div(class = "sidebar-study-meta",
             tags$div(class = "sidebar-study-name",
                      rv$study_meta$study_name %||% "Unnamed Study"),
             tags$div(paste0("CPMS: ", rv$study_meta$cpms_id   %||% "—")),
             tags$div(paste0("Scenario ", rv$study_meta$scenario_id %||% "A"))
    )
  })
  
  output$db_status_ui <- renderUI({
    ok <- DB_READY
    tags$div(class = "db-status",
             tags$div(class = paste0("db-status-dot db-status-dot--", if (ok) "ok" else "err")),
             tags$div(class = "db-status-label",
                      if (ok) "Databases connected" else "Run setup.R")
    )
  })
  
  output$topbar_study_context <- renderUI({
    if (rv$current_step == 0 || is.null(rv$study_meta$study_name)) return(NULL)
    tags$div(class = "topbar-study-context",
             rv$study_meta$study_name %||% "New Study",
             tags$span(style = "margin-left:8px; color: var(--gray-400);",
                       paste0("Step ", rv$current_step, " of 6"))
    )
  })
  
  # ── Navigation ──────────────────────────────────────────────────────────────
  observeEvent(input$btn_new_study, {
    rv$current_step          <- 1
    rv$study_id              <- paste0("STUDY_", as.integer(Sys.time()))
    rv$study_meta            <- list()
    rv$uploaded_path         <- NULL
    rv$validation            <- NULL
    rv$processed_data        <- NULL
    rv$stacked_df            <- NULL
    rv$overrides             <- data.frame(row_id = integer(), calc_tag = character())
    rv$cost_adjustments      <- NULL
    rv$contract_costs_saved  <- FALSE
    rv$posting_plan          <- NULL
    rv$approval              <- list(approved = FALSE, by = "", comment = "", timestamp = NULL)
  })
  
  observeEvent(input$btn_library_top,  { rv$current_step <- 0 })
  observeEvent(input$btn_library_link, { rv$current_step <- 0 })
  
  # ── Main Content Router ─────────────────────────────────────────────────────
  output$main_content <- renderUI({
    switch(as.character(rv$current_step),
           "0" = library_ui(),
           "1" = step1_ui(),
           "2" = step2_ui(),
           "3" = step3_ui(),
           "4" = step4_ui(),
           "5" = step5_ui(),
           "6" = step6_ui(),
           library_ui()
    )
  })
  
  # ===========================================================================
  # STEP 0 — Study Library
  # ===========================================================================
  library_ui <- function() {
    tags$div(
      tags$div(class = "step-header",
               tags$h2("Study Library"),
               tags$p("All studies processed in this session and saved to the database.")
      ),
      
      tags$div(style = "margin-bottom: var(--sp-4);",
               actionButton("btn_new_from_library", "New Study",
                            icon = icon("plus"), class = "btn-primary")
      ),
      
      uiOutput("library_grid_ui")
    )
  }
  
  observeEvent(input$btn_new_from_library, {
    rv$current_step          <- 1
    rv$study_id              <- paste0("STUDY_", as.integer(Sys.time()))
    rv$study_meta            <- list()
    rv$uploaded_path         <- NULL
    rv$validation            <- NULL
    rv$processed_data        <- NULL
    rv$stacked_df            <- NULL
    rv$overrides             <- data.frame(row_id = integer(), calc_tag = character())
    rv$cost_adjustments      <- NULL
    rv$contract_costs_saved  <- FALSE
    rv$posting_plan          <- NULL
    rv$approval              <- list(approved = FALSE, by = "", comment = "", timestamp = NULL)
  })
  
  output$library_grid_ui <- renderUI({
    sessions <- if (DB_READY) load_study_sessions(APP_DB_PATH) else data.frame()
    
    if (nrow(sessions) == 0) {
      return(empty_state("book", "No studies yet",
                         "Upload an ICT template to get started.",
                         actionButton("btn_new_from_library2", "Upload ICT Template",
                                      class = "btn-primary", icon = icon("upload"))))
    }
    
    tags$div(class = "study-grid",
             lapply(seq_len(nrow(sessions)), function(i) {
               study_library_card(sessions[i, ], "resume_study", "view_study")
             })
    )
  })
  
  observeEvent(input$btn_new_from_library2, {
    rv$current_step <- 1
    rv$study_id     <- paste0("STUDY_", as.integer(Sys.time()))
    rv$study_meta   <- list()
  })
  
  # ===========================================================================
  # STEP 1 — Study Intake
  # ===========================================================================
  step1_ui <- function() {
    org_choices <- c("— Select Organisation —" = "")
    if (!is.null(rv$organisations) && nrow(rv$organisations) > 0) {
      org_choices <- c(org_choices, setNames(rv$organisations$org_id, rv$organisations$org_name))
    }
    
    mff_info <- if (DB_READY) get_current_mff_rate(APP_DB_PATH) else list(rate = 1.08, note = "Default")
    
    tags$div(
      tags$div(class = "step-header",
               tags$h2("Step 1 — Study Intake"),
               tags$p("Provide study context before uploading the ICT template.")
      ),
      
      tags$div(style = "display:grid; grid-template-columns:1fr 1fr; gap:var(--sp-6); max-width:860px;",
               
               # Left column
               tags$div(
                 section_card("Study Details",
                              textInput("intake_study_name", "Study Name",
                                        placeholder = "Auto-populated from file if available"),
                              textInput("intake_cpms_id", "CPMS ID",
                                        placeholder = "e.g. CPMS-12345"),
                              selectInput("intake_scenario", "Scenario",
                                          choices = SCENARIO_CHOICES, selected = "A"),
                              tags$div(class = "shiny-input-container",
                                       tags$label("MFF Rate"),
                                       numericInput("intake_mff_rate", NULL,
                                                    value = mff_info$rate, min = 1.0, max = 2.0, step = 0.01),
                                       tags$div(style = "font-size:11px; color:var(--gray-400); margin-top:3px;",
                                                paste0("Current rate: ", mff_info$note))
                              )
                 )
               ),
               
               # Right column
               tags$div(
                 section_card("Organisation & Principal Investigator",
                              selectInput("intake_provider", "Provider Organisation", choices = org_choices),
                              selectInput("intake_pi_org",   "PI Organisation",       choices = org_choices),
                              tags$div(style = "margin-top:var(--sp-4);",
                                       tags$div(class = "section-card-header",
                                                style = "margin: 0 calc(-1*var(--sp-5)) var(--sp-4); padding: var(--sp-3) var(--sp-5); border-top: 1px solid var(--gray-200);",
                                                "ICT TEMPLATE"),
                                       tags$div(class = "upload-zone",
                                                fileInput("intake_file", NULL,
                                                          accept = c(".xlsx", ".xls"),
                                                          buttonLabel = "Browse",
                                                          placeholder = "Drag & drop or click Browse"),
                                                tags$div(class = "upload-zone-icon", icon("file-excel")),
                                                tags$div(class = "upload-zone-label", "ICT Template (.xlsx)"),
                                                tags$div(class = "upload-zone-sub", "Excel workbook with study arm sheets")
                                       )
                              )
                 )
               )
      ),
      
      step_actions(
        back_id  = "btn_library_link",
        next_id  = "btn_step1_next",
        next_label = "Validate Template"
      )
    )
  }
  
  observeEvent(input$btn_step1_next, {
    if (is.null(input$intake_file)) {
      showNotification("Please upload an ICT template to continue.", type = "warning", duration = 4)
      return()
    }
    
    # Persist metadata
    rv$study_meta <- list(
      study_name   = if (nzchar(input$intake_study_name)) input$intake_study_name else NULL,
      cpms_id      = if (nzchar(input$intake_cpms_id))    input$intake_cpms_id    else NULL,
      scenario_id  = input$intake_scenario,
      mff_rate     = input$intake_mff_rate,
      provider_org = if (nzchar(input$intake_provider)) input$intake_provider else NULL,
      pi_org       = if (nzchar(input$intake_pi_org))   input$intake_pi_org   else NULL,
      ruleset_id   = "COMM_AH_V1"
    )
    rv$uploaded_path <- input$intake_file$datapath
    
    if (DB_READY) {
      upsert_study_session(APP_DB_PATH, rv$study_id,
                           study_name   = rv$study_meta$study_name,
                           cpms_id      = rv$study_meta$cpms_id,
                           scenario_id  = rv$study_meta$scenario_id,
                           mff_rate     = rv$study_meta$mff_rate,
                           provider_org = rv$study_meta$provider_org,
                           pi_org       = rv$study_meta$pi_org,
                           file_name    = input$intake_file$name,
                           current_step = 2L
      )
      write_audit(APP_DB_PATH, "TEMPLATE_UPLOADED", rv$study_id,
                  description = paste0("File: ", input$intake_file$name))
    }
    
    rv$current_step <- 2
  })
  
  # ===========================================================================
  # STEP 2 — Validation & Processing
  # ===========================================================================
  step2_ui <- function() {
    tags$div(
      tags$div(class = "step-header",
               tags$h2("Step 2 — Template Validation"),
               tags$p("Review the pre-flight report before processing begins.")
      ),
      
      section_card("Pre-flight Report",
                   uiOutput("validation_report_ui")
      ),
      
      section_card("Processing Log",
                   uiOutput("process_log_ui")
      ),
      
      step_actions(
        back_id    = "btn_step2_back",
        next_id    = "btn_step2_process",
        next_label = "Begin Processing",
        next_icon  = "play"
      )
    )
  }
  
  # Run validation when entering step 2
  observe({
    req(rv$current_step == 2, rv$uploaded_path)
    isolate({
      if (is.null(rv$validation)) {
        rv$validation <- validate_ict_workbook(rv$uploaded_path)
        
        # Auto-populate study name/cpms from file if not provided
        if (!is.null(rv$validation$metadata) && length(rv$validation$metadata) > 0) {
          first_meta <- rv$validation$metadata[[1]]
          if (is.null(rv$study_meta$study_name) && !is.na(first_meta$study))
            rv$study_meta$study_name <- first_meta$study
          if (is.null(rv$study_meta$cpms_id) && !is.na(first_meta$cpms_id))
            rv$study_meta$cpms_id <- first_meta$cpms_id
        }
      }
    })
  })
  
  output$validation_report_ui <- renderUI({
    req(rv$validation)
    render_validation_report(rv$validation)
  })
  
  output$process_log_ui <- renderUI({
    log <- rv$process_log
    if (length(log) == 0) {
      return(tags$div(style = "color:var(--gray-400); font-size:13px;",
                      "Click 'Begin Processing' to start the pipeline."))
    }
    tags$div(class = "process-log",
             lapply(log, function(item) processing_log_item(item$label, item$status))
    )
  })
  
  observeEvent(input$btn_step2_back, { rv$current_step <- 1; rv$validation <- NULL })
  
  observeEvent(input$btn_step2_process, {
    req(rv$uploaded_path, rv$validation)
    
    if (!rv$validation$valid) {
      showNotification("Cannot process: fix blocking errors first.", type = "error", duration = 6)
      return()
    }
    
    # Reset log
    rv$process_log <- list(
      list(label = "Reading workbook sheets...",       status = "active"),
      list(label = "Stage A: Cleaning & standardising", status = "pending"),
      list(label = "Stage B: Reshaping to long format", status = "pending"),
      list(label = "Adding Study Arm columns",           status = "pending"),
      list(label = "Building classification table",      status = "pending")
    )
    
    shinyjs::disable("btn_step2_process")
    
    result <- tryCatch({
      # Step log updates
      set_log <- function(idx, status) {
        rv$process_log[[idx]]$status <- status
      }
      
      set_log(1, "complete"); set_log(2, "active")
      Sys.sleep(0.1)
      
      db_dir_arg <- if (DB_READY) SETUP_DIR else NULL
      
      set_log(2, "complete"); set_log(3, "active")
      Sys.sleep(0.1)
      
      res <- process_workbook(
        input_path  = rv$uploaded_path,
        db_dir      = db_dir_arg,
        export_path = NULL
      )
      
      set_log(3, "complete"); set_log(4, "complete"); set_log(5, "active")
      Sys.sleep(0.1)
      
      res
    }, error = function(e) {
      rv$process_log[[which(sapply(rv$process_log, function(x) x$status == "active"))]]$status <- "error"
      showNotification(paste("Processing failed:", e$message), type = "error", duration = 15)
      NULL
    })
    
    if (!is.null(result)) {
      rv$processed_data <- result
      rv$stacked_df     <- stack_for_classification(result)
      
      rv$process_log[[5]]$status <- "complete"
      
      if (DB_READY) {
        upsert_study_session(APP_DB_PATH, rv$study_id,
                             study_name   = rv$study_meta$study_name,
                             cpms_id      = rv$study_meta$cpms_id,
                             current_step = 3L
        )
        write_audit(APP_DB_PATH, "ICT_PROCESSED", rv$study_id,
                    description = paste0(length(result), " sheets processed"))
      }
      
      showNotification("Processing complete!", type = "message", duration = 3)
      rv$current_step <- 3
    }
    
    shinyjs::enable("btn_step2_process")
  })
  
  # ===========================================================================
  # STEP 3 — Cost Adjustment
  # ===========================================================================
  step3_ui <- function() {
    tags$div(
      tags$div(class = "step-header",
               tags$h2("Step 3 — Cost Adjustment"),
               tags$p("Review ICT template costs and set contract prices. Edit the Contract Cost column directly. Difference = Contract Cost \u2212 ICT Cost.")
      ),

      section_card(
        title = tags$div(
          style = "display:flex; gap:var(--sp-3);",
          actionButton("btn_cost_auto_round", "Auto-Round All",
                       icon = icon("wand-magic-sparkles"), class = "btn-secondary"),
          actionButton("btn_cost_save", "Save to Database",
                       icon = icon("floppy-disk"), class = "btn-primary")
        ),
        DTOutput("tbl_contract_costs")
      ),

      step_actions(
        back_id    = "btn_step3_back",
        next_id    = "btn_step3_next",
        next_label = "Continue to Classification"
      )
    )
  }

  # Load ICT costing data on entry to step 3
  observe({
    req(rv$current_step == 3)
    isolate({
      if (!is.null(rv$cost_adjustments)) return()
      cpms <- rv$study_meta$cpms_id
      if (is.null(cpms) || !nzchar(cpms %||% "")) {
        showNotification("No CPMS ID found \u2014 cannot load ICT costs.", type = "warning", duration = 6)
        return()
      }
      if (!file.exists(ICT_DB_PATH)) {
        showNotification("ICT database not found. Run setup.R first.", type = "error", duration = 8)
        return()
      }
      ict <- read_ict_costing(ICT_DB_PATH, cpms)
      if (nrow(ict) == 0) {
        showNotification("No ICT costing rows found for this study.", type = "warning", duration = 6)
        ict <- data.frame(CPMS_ID = character(), Visit_Number = character(),
                          Study_Arm = character(), Visit_Label = character(),
                          Activity_Name = character(), staff_group = integer(),
                          ICT_Cost = double(), stringsAsFactors = FALSE)
      }
      ict$contract_cost <- NA_real_

      # Pre-fill previously saved values if present
      tryCatch({
        con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ICT_DB_PATH, read_only = TRUE)
        on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
        tbls <- DBI::dbListTables(con)
        if ("contract_cost_tbl" %in% tbls) {
          saved <- DBI::dbGetQuery(con,
            "SELECT Visit_Number, Study_Arm, Activity_Name, staff_group, contract_cost
             FROM contract_cost_tbl WHERE CPMS_ID = ?",
            params = list(cpms))
          if (nrow(saved) > 0) {
            for (i in seq_len(nrow(saved))) {
              idx <- which(
                ict$Visit_Number  == saved$Visit_Number[i] &
                ict$Study_Arm     == saved$Study_Arm[i] &
                (is.na(ict$Activity_Name) & is.na(saved$Activity_Name[i]) |
                 !is.na(ict$Activity_Name) & !is.na(saved$Activity_Name[i]) &
                 ict$Activity_Name == saved$Activity_Name[i])
              )
              if (length(idx) > 0)
                ict$contract_cost[idx[1]] <- saved$contract_cost[i]
            }
          }
        }
      }, error = function(e) NULL)

      rv$cost_adjustments     <- ict
      rv$contract_costs_saved <- FALSE
    })
  })

  output$tbl_contract_costs <- renderDT({
    df <- rv$cost_adjustments
    req(!is.null(df))
    display <- df
    display$Difference <- display$contract_cost - display$ICT_Cost
    keep <- intersect(c("Visit_Number","Study_Arm","Visit_Label","Activity_Name",
                        "staff_group","ICT_Cost","contract_cost","Difference"), names(display))
    datatable(
      display[, keep, drop = FALSE],
      selection = "none",
      rownames  = FALSE,
      editable  = list(target = "cell",
                       disable = list(columns = c(0, 1, 2, 3, 4, 5, 7))),
      options   = list(
        dom           = "ti",
        paging        = FALSE,
        scrollX       = TRUE,
        scrollY       = "55vh",
        scrollCollapse = TRUE
      )
    ) |>
      formatCurrency(c("ICT_Cost", "contract_cost"), currency = "\u00a3", digits = 2) |>
      formatCurrency("Difference", currency = "\u00a3", digits = 2) |>
      formatStyle("Difference",
                  color = styleInterval(0, c("red", "black")))
  })

  observeEvent(input$tbl_contract_costs_cell_edit, {
    info <- input$tbl_contract_costs_cell_edit
    rv$cost_adjustments[info$row, "contract_cost"] <- as.numeric(info$value)
    rv$contract_costs_saved <- FALSE
  })

  observeEvent(input$btn_cost_auto_round, {
    req(rv$cost_adjustments)
    rv$cost_adjustments$contract_cost <- round(rv$cost_adjustments$ICT_Cost, 0)
    rv$contract_costs_saved <- FALSE
  })

  observeEvent(input$btn_cost_save, {
    req(rv$cost_adjustments)
    n_blank <- sum(is.na(rv$cost_adjustments$contract_cost))
    if (n_blank > 0) {
      showNotification(
        paste0(n_blank, " row(s) still have no contract cost. Fill all cells or use Auto-Round All before saving."),
        type = "error", duration = 6
      )
      return()
    }
    cpms <- rv$study_meta$cpms_id
    success <- write_contract_costs(ICT_DB_PATH, cpms, rv$cost_adjustments)
    if (isTRUE(success)) {
      rv$contract_costs_saved <- TRUE
      if (DB_READY) write_audit(APP_DB_PATH, "CONTRACT_COSTS_SAVED", rv$study_id,
                                description = paste0(nrow(rv$cost_adjustments), " rows saved"))
      showNotification("Contract costs saved.", type = "message", duration = 3)
    } else {
      showNotification("Save failed \u2014 check DB connection.", type = "error")
    }
  })

  observe({
    all_filled <- !is.null(rv$cost_adjustments) &&
                  nrow(rv$cost_adjustments) > 0 &&
                  !any(is.na(rv$cost_adjustments$contract_cost))
    shinyjs::toggleState("btn_step3_next",
                         condition = isTRUE(rv$contract_costs_saved) && all_filled)
  })

  observeEvent(input$btn_step3_back, { rv$current_step <- 2 })

  observeEvent(input$btn_step3_next, {
    if (DB_READY) upsert_study_session(APP_DB_PATH, rv$study_id, current_step = 4L)
    rv$current_step <- 4
  })

  # ===========================================================================
  # STEP 4 — Classification Review
  # ===========================================================================
  step4_ui <- function() {
    tags$div(
      tags$div(class = "step-header",
               tags$h2("Step 4 — Classification Review"),
               tags$p("Review auto-detected categories. Select rows and apply overrides where needed.")
      ),
      
      # Controls bar
      tags$div(class = "classification-controls",
               selectInput("cls_sheet_filter", NULL,
                           choices = c("All Sheets" = ""),
                           width = "180px"),
               selectInput("cls_cat_filter", NULL,
                           choices = c("All Categories" = "", "BASELINE", "INVESTIGATION",
                                       "TRAINING_FEE", "CONSULTANT_FEE"),
                           width = "200px"),
               tags$div(class = "classification-counter",
                        uiOutput("cls_counter")
               )
      ),
      
      # Override panel
      section_card("Apply Override to Selected Rows",
                   tags$div(style = "display:flex; gap:var(--sp-3); align-items:flex-end; flex-wrap:wrap;",
                            tags$div(style = "flex:1; min-width:200px;",
                                     selectInput("cls_override_cat", "Override Category", choices = CATEGORY_CHOICES)
                            ),
                            tags$div(
                              actionButton("btn_apply_override", "Apply to Selected",
                                           icon = icon("check"), class = "btn-primary"),
                              actionButton("btn_clear_overrides", "Clear All Overrides",
                                           icon = icon("rotate-left"), class = "btn-secondary",
                                           style = "margin-left:8px;")
                            )
                   )
      ),
      
      section_card("Activity Classification",
                   DTOutput("cls_table"),
                   tags$div(class = "cost-footer",
                            tags$div(
                              tags$span(class = "cost-footer-label", "Estimated total (incl. MFF):"),
                              tags$span(class = "cost-footer-total", textOutput("cls_live_total", inline = TRUE))
                            ),
                            tags$div(class = "cost-footer-note", "Updated as you classify")
                   )
      ),
      
      step_actions(
        back_id    = "btn_step4_back",
        next_id    = "btn_step4_next",
        next_label = "Generate Preview"
      )
    )
  }

  # Populate sheet filter choices
  observe({
    req(rv$current_step == 4, rv$stacked_df)
    sheets <- unique(rv$stacked_df$sheet_name)
    updateSelectInput(session, "cls_sheet_filter",
                      choices = c("All Sheets" = "", setNames(sheets, sheets)))
  })
  
  # Classified data (overrides applied)
  classified_data <- reactive({
    req(rv$stacked_df)
    apply_overrides(rv$stacked_df, rv$overrides)
  })
  
  # Filtered for table display
  cls_display_data <- reactive({
    df <- classified_data()
    if (!is.null(input$cls_sheet_filter) && nzchar(input$cls_sheet_filter))
      df <- df[df$sheet_name == input$cls_sheet_filter, ]
    if (!is.null(input$cls_cat_filter) && nzchar(input$cls_cat_filter))
      df <- df[df$row_category == input$cls_cat_filter, ]
    df
  })
  
  output$cls_counter <- renderUI({
    df <- classified_data()
    if (is.null(df)) return(NULL)
    n_override <- sum(!is.na(df$calc_tag) & df$calc_tag != "")
    tags$span(
      tags$strong(nrow(df)), " activities",
      if (n_override > 0) paste0(" — ", n_override, " override(s) applied")
    )
  })
  
  output$cls_live_total <- renderText({
    df  <- classified_data()
    mff <- rv$study_meta$mff_rate %||% 1.08
    summary <- compute_cost_summary(df, mff)
    fmt_gbp(summary$total_mff)
  })
  
  output$cls_table <- renderDT({
    df <- cls_display_data()
    req(!is.null(df) && nrow(df) > 0)
    
    keep_cols <- c("row_id","Activity","sheet_name","Department","Activity.Type",
                   "Staff.Role","Activity.Cost","row_category_auto","calc_tag","row_category")
    available <- intersect(keep_cols, names(df))
    display   <- df[, available, drop = FALSE]
    
    # Rename for display
    rename_map <- c(row_id = "ID", Activity = "Activity", sheet_name = "Sheet",
                    Department = "Department", Activity.Type = "Activity Type",
                    Staff.Role = "Staff Role", Activity.Cost = "Cost (£)",
                    row_category_auto = "Auto Category", calc_tag = "Override",
                    row_category = "Final Category")
    names(display) <- rename_map[names(display)]
    
    datatable(
      display,
      selection  = "multiple",
      rownames   = FALSE,
      filter     = "none",
      options    = list(
        pageLength  = 50,
        scrollX     = TRUE,
        dom         = "tip",
        order       = list(list(0, "asc")),
        columnDefs  = list(
          list(visible = FALSE, targets = 0),   # hide row_id
          list(className = "dt-right", targets = 6)  # right-align cost
        )
      )
    ) |>
      formatStyle("Final Category",
                  backgroundColor = styleEqual(
                    c("BASELINE","INVESTIGATION","TRAINING_FEE","CONSULTANT_FEE"),
                    c("#DBEAFE","#FEF3C7","#D1FAE5","#EDE9FE")
                  )
      ) |>
      formatStyle("Auto Category",
                  color = "#6C757D"
      )
  })
  
  observeEvent(input$btn_apply_override, {
    rows_sel <- input$cls_table_rows_selected
    if (is.null(rows_sel) || length(rows_sel) == 0) {
      showNotification("Select rows in the table first.", type = "warning", duration = 3)
      return()
    }
    
    override_cat <- input$cls_override_cat
    df           <- cls_display_data()
    selected_ids <- df$row_id[rows_sel]
    
    new_tag <- if (override_cat == "AUTO") NA_character_ else override_cat
    
    # Merge into override table
    for (rid in selected_ids) {
      existing_idx <- which(rv$overrides$row_id == rid)
      if (length(existing_idx) > 0) {
        if (is.na(new_tag)) rv$overrides <- rv$overrides[-existing_idx, ]
        else rv$overrides$calc_tag[existing_idx] <- new_tag
      } else if (!is.na(new_tag)) {
        rv$overrides <- rbind(rv$overrides,
                              data.frame(row_id = rid, calc_tag = new_tag, stringsAsFactors = FALSE))
      }
    }
    
    msg <- if (is.na(new_tag))
      paste0("Removed overrides from ", length(selected_ids), " row(s)")
    else
      paste0("Applied '", override_cat, "' to ", length(selected_ids), " row(s)")
    
    showNotification(msg, type = "message", duration = 3)
  })
  
  observeEvent(input$btn_clear_overrides, {
    rv$overrides <- data.frame(row_id = integer(), calc_tag = character())
    showNotification("All overrides cleared.", type = "message", duration = 3)
  })
  
  observeEvent(input$btn_step4_back, { rv$current_step <- 3 })

  observeEvent(input$btn_step4_next, {
    if (DB_READY) upsert_study_session(APP_DB_PATH, rv$study_id, current_step = 5L)
    rv$current_step <- 5
  })

  # ===========================================================================
  # STEP 5 — Plan Preview
  # ===========================================================================
  step5_ui <- function() {
    tags$div(
      tags$div(class = "step-header",
               tags$h2("Step 5 — Plan Preview"),
               tags$p("Review the estimated posting distribution before generating the full plan.")
      ),
      
      uiOutput("step5_content")
    )
  }

  # Generate plan when entering step 5.
  # Step 1: set flag so renderUI paints the loading UI first.
  observe({
    req(rv$current_step == 5)
    isolate({
      if (!is.null(rv$posting_plan)) return()
      if (is.null(rv$stacked_df)) return()
      if (!file.exists(RULES_DB_PATH)) {
        showNotification("Finance rules DB not found. Run setup.R first.", type = "error", duration = 10)
        return()
      }
      rv$plan_generating <- TRUE
    })
  })
  
  # Step 2: once flag is set, delay briefly so browser paints, then compute.
  # The step animation is driven entirely by JS (setInterval in the script tag
  # injected with the loading UI) — it runs in the browser independently of R,
  # so R blocking the session during computation doesn't affect it.
  observeEvent(rv$plan_generating, {
    req(isTRUE(rv$plan_generating))
    shinyjs::delay(80, {
      tryCatch({
        classified     <- classified_data()
        df_for_posting <- prepare_for_posting(classified, rv$study_meta)
        
        plan <- generate_posting_plan(
          ict           = df_for_posting,
          rules_db_path = RULES_DB_PATH,
          scenario_id   = rv$study_meta$scenario_id   %||% "A",
          ruleset_id    = rv$study_meta$ruleset_id     %||% "COMM_AH_V1",
          mff_rate      = rv$study_meta$mff_rate       %||% 1.08,
          ict_db_path   = if (file.exists(ICT_DB_PATH)) ICT_DB_PATH else NULL,
          output_path   = NULL
        )
        
        rv$posting_plan    <- plan
        rv$plan_generating <- FALSE
        if (DB_READY) write_audit(APP_DB_PATH, "PLAN_GENERATED", rv$study_id,
                                  description = paste0(nrow(plan), " posting lines, Scenario ",
                                                       rv$study_meta$scenario_id %||% "A"))
      }, error = function(e) {
        rv$plan_generating <- FALSE
        showNotification(paste("Plan generation failed:", e$message), type = "error", duration = 15)
      })
    })
  })
  
  output$step5_content <- renderUI({
    plan <- rv$posting_plan
    if (is.null(plan) || isTRUE(rv$plan_generating)) {
      # Render the static loading items with IDs so JS can target them.
      # A <script> tag runs setInterval in the browser — completely independent
      # of R's session, so R blocking during compute does not pause it.
      return(tagList(
        tags$div(class = "process-log",
                 tags$div(class = "log-item log-item--active",  id = "ps1",
                          icon("spinner", class = "log-icon log-icon--active fa-spin"),
                          tags$span(class = "log-label", "Loading finance rules")),
                 tags$div(class = "log-item log-item--pending", id = "ps2",
                          tags$span(class = "log-icon log-icon--pending", "•"),
                          tags$span(class = "log-label", "Applying distribution rules")),
                 tags$div(class = "log-item log-item--pending", id = "ps3",
                          tags$span(class = "log-icon log-icon--pending", "•"),
                          tags$span(class = "log-label", "Calculating amounts")),
                 tags$div(class = "log-item log-item--pending", id = "ps4",
                          tags$span(class = "log-icon log-icon--pending", "•"),
                          tags$span(class = "log-label", "Resolving routing"))
        ),
        tags$script(HTML('
          (function () {
            var stage = 1;
            var labels = ["Loading finance rules","Applying distribution rules",
                          "Calculating amounts","Resolving routing"];

            function setStep(n, status) {
              var el = document.getElementById("ps" + n);
              if (!el) return;
              var iconEl = el.querySelector(".log-icon");
              el.className = "log-item log-item--" + status;
              if (status === "complete") {
                iconEl.className = "log-icon log-icon--complete fa fa-check";
                iconEl.innerHTML = "";
              } else if (status === "active") {
                iconEl.className = "log-icon log-icon--active fa fa-spinner fa-spin";
                iconEl.innerHTML = "";
              } else {
                iconEl.className = "log-icon log-icon--pending";
                iconEl.innerHTML = "\u2022";
              }
            }

            var iv = setInterval(function () {
              // If the loading div is gone (results rendered), stop.
              if (!document.getElementById("ps1")) { clearInterval(iv); return; }
              if (stage >= 4) { clearInterval(iv); return; }
              setStep(stage, "complete");
              stage += 1;
              setStep(stage, "active");
            }, 700);
          })();
        '))
      ))
    }
    
    total_amt <- sum(plan$posting_amount, na.rm = TRUE)
    dest_sum  <- summarise_destinations(plan)
    arm_sum   <- summarise_by_arm(plan)
    
    tagList(
      # Metric strip
      tags$div(class = "metrics-row",
               metric_card("Total Posting Lines",  format(nrow(plan), big.mark = ",")),
               metric_card("Total Amount",         fmt_gbp(total_amt)),
               metric_card("Destinations",         nrow(dest_sum)),
               metric_card("Study Arms",           nrow(arm_sum))
      ),
      
      # Destination table
      section_card("Distribution by Destination",
                   tags$table(class = "dest-table",
                              tags$thead(tags$tr(
                                tags$th("Destination"), tags$th("Lines"),
                                tags$th(style="text-align:right","Amount"), tags$th("Share")
                              )),
                              tags$tbody(
                                lapply(seq_len(nrow(dest_sum)), function(i) {
                                  r <- dest_sum[i, ]
                                  tags$tr(
                                    tags$td(r$Destination),
                                    tags$td(r$Lines),
                                    tags$td(class = "dest-amount", fmt_gbp(r$Amount)),
                                    tags$td(inline_bar(r$Share))
                                  )
                                })
                              )
                   )
      ),
      
      # Arm table
      section_card("Distribution by Study Arm",
                   tags$table(class = "dest-table",
                              tags$thead(tags$tr(
                                tags$th("Study Arm"), tags$th("Lines"),
                                tags$th(style="text-align:right","Amount"), tags$th("Share")
                              )),
                              tags$tbody(
                                lapply(seq_len(nrow(arm_sum)), function(i) {
                                  r <- arm_sum[i, ]
                                  tags$tr(
                                    tags$td(r$`Study Arm`),
                                    tags$td(r$Lines),
                                    tags$td(class = "dest-amount", fmt_gbp(r$Amount)),
                                    tags$td(inline_bar(r$Share))
                                  )
                                })
                              )
                   )
      ),
      
      step_actions(
        back_id    = "btn_step5_back",
        next_id    = "btn_step5_next",
        next_label = "Review & Approve",
        next_icon  = "circle-check"
      )
    )
  })

  observeEvent(input$btn_step5_back, {
    rv$posting_plan    <- NULL
    rv$plan_generating <- FALSE
    rv$current_step    <- 4
  })

  observeEvent(input$btn_step5_next, {
    if (DB_READY) upsert_study_session(APP_DB_PATH, rv$study_id, current_step = 6L)
    rv$current_step <- 6
  })
  
  # ===========================================================================
  # STEP 6 — Review, Approve & Export
  # ===========================================================================
  step6_ui <- function() {
    plan <- rv$posting_plan
    if (is.null(plan)) {
      return(tags$div("No posting plan available. Return to Step 5."))
    }

    total_amt <- sum(plan$posting_amount, na.rm = TRUE)

    tags$div(
      tags$div(class = "step-header",
               tags$h2("Step 6 — Review, Approve & Export"),
               tags$p("Review the full posting plan, approve, and export.")
      ),
      
      # Status banner
      tags$div(
        class = if (rv$approval$approved) "validation-item validation-item--success"
        else "validation-item validation-item--info",
        style = "margin-bottom:var(--sp-4);",
        tags$span(class = "validation-icon",
                  icon(if (rv$approval$approved) "circle-check" else "circle-info")),
        tags$div(class = "validation-content",
                 if (rv$approval$approved)
                   paste0("Approved by ", rv$approval$by, " at ",
                          format(rv$approval$timestamp, "%d %b %Y %H:%M"))
                 else
                   paste0(format(nrow(plan), big.mark=","), " posting lines — ",
                          fmt_gbp(total_amt), " — Scenario ",
                          rv$study_meta$scenario_id %||% "A", " — Pending approval")
        )
      ),
      
      # Tab views
      tabsetPanel(
        type = "tabs",
        
        # ── Summary ──────────────────────────────────────────────────────────
        tabPanel("Summary",
                 tags$div(style = "padding:var(--sp-4) 0;",
                          tags$div(class = "metrics-row",
                                   metric_card("Lines",      format(nrow(plan), big.mark = ",")),
                                   metric_card("Total",      fmt_gbp(total_amt)),
                                   metric_card("Scenario",   rv$study_meta$scenario_id %||% "A"),
                                   metric_card("MFF Rate",   rv$study_meta$mff_rate %||% 1.08)
                          ),
                          
                          section_card("Destination Summary",
                                       DTOutput("step6_dest_table")
                          ),

                          section_card("By Study Arm",
                                       DTOutput("step6_arm_table")
                          ),
                          
                          # Approval panel
                          if (!rv$approval$approved)
                            tags$div(class = "approval-panel",
                                     tags$h5(icon("pen"), " Approve Posting Plan"),
                                     tags$div(style = "display:grid; grid-template-columns:1fr 1fr; gap:var(--sp-4);",
                                              textInput("approval_name", "Approved By", placeholder = "Your name"),
                                              textAreaInput("approval_comment", "Comment (optional)",
                                                            placeholder = "Any notes for the record...", rows = 2)
                                     ),
                                     actionButton("btn_approve", "Approve Plan",
                                                  icon = icon("check"), class = "btn-success")
                            )
                          else
                            tags$div(class = "validation-item validation-item--success",
                                     tags$span(class="validation-icon", icon("circle-check")),
                                     tags$div(class="validation-content",
                                              "Plan approved. Download below or re-run with different settings.")
                            )
                 )
        ),
        
        # ── Line Detail ───────────────────────────────────────────────────────
        tabPanel("Line Detail",
                 tags$div(style = "padding:var(--sp-4) 0;",
                          section_card("All Posting Lines",
                                       DTOutput("step6_lines_table")
                          )
                 )
        ),
        
        # ── Audit ─────────────────────────────────────────────────────────────
        tabPanel("Audit",
                 tags$div(style = "padding:var(--sp-4) 0;",
                          section_card("Full Audit View",
                                       tags$p(style = "font-size:12px; color:var(--gray-500); margin-bottom:var(--sp-3);",
                                              "Complete provenance for all posting lines. Suitable for compliance filing."),
                                       DTOutput("step6_audit_table")
                          )
                 )
        )
      ),
      
      # Export actions
      tags$div(class = "step-actions",
               actionButton("btn_step6_back", "Back", icon = icon("arrow-left"), class = "btn-secondary"),
               tags$div(style = "flex:1"),
               downloadButton("dl_csv",  "Download CSV",  class = "btn-secondary btn-sm"),
               downloadButton("dl_xlsx", "Download Excel", class = "btn-primary  btn-sm")
      )
    )
  }
  
  # Destination DT
  output$step6_dest_table <- renderDT({
    req(rv$posting_plan)
    summarise_destinations(rv$posting_plan) |>
      mutate(Amount = sapply(Amount, fmt_gbp)) |>
      datatable(rownames = FALSE, options = list(dom = "t", paging = FALSE, searching = FALSE))
  })
  
  output$step6_arm_table <- renderDT({
    req(rv$posting_plan)
    summarise_by_arm(rv$posting_plan) |>
      mutate(Amount = sapply(Amount, fmt_gbp)) |>
      datatable(rownames = FALSE, options = list(dom = "t", paging = FALSE, searching = FALSE))
  })
  
  # Line detail DT
  output$step6_lines_table <- renderDT({
    req(rv$posting_plan)
    plan <- rv$posting_plan
    
    display_cols <- intersect(
      c("row_id","Activity","Visit","Study_Arm","posting_line_type_id",
        "posting_amount","destination_bucket","destination_entity","row_category"),
      names(plan)
    )
    
    datatable(
      plan[, display_cols, drop = FALSE],
      rownames = FALSE,
      filter   = "top",
      options  = list(scrollX = TRUE, pageLength = 25, dom = "ftip")
    ) |>
      formatCurrency("posting_amount", currency = "\u00a3", digits = 2)
  })
  
  # Audit DT
  output$step6_audit_table <- renderDT({
    req(rv$posting_plan)
    plan <- rv$posting_plan
    
    audit_cols <- intersect(
      c("row_id","cpms_id","study_name","Study_Arm","Activity","Visit",
        "Visit_Label","posting_line_type_id","posting_amount",
        "row_category_auto","calc_tag","row_category","is_medic",
        "destination_bucket","destination_entity","activity_occurrence_id",
        "staff_group","cost_code","scenario_id"),
      names(plan)
    )
    
    datatable(
      plan[, audit_cols, drop = FALSE],
      rownames = FALSE,
      options  = list(scrollX = TRUE, pageLength = 25, dom = "ftip",
                      columnDefs = list(list(className = "dt-right", targets = 7)))
    ) |>
      formatCurrency("posting_amount", currency = "\u00a3", digits = 2)
  })
  
  # Approval
  observeEvent(input$btn_approve, {
    if (!nzchar(trimws(input$approval_name %||% ""))) {
      showNotification("Please enter your name to approve.", type = "warning", duration = 4)
      return()
    }
    
    rv$approval <- list(
      approved  = TRUE,
      by        = input$approval_name,
      comment   = input$approval_comment %||% "",
      timestamp = Sys.time()
    )
    
    plan <- rv$posting_plan
    if (!is.null(plan) && DB_READY) {
      plan_id <- paste0("PLAN_", rv$study_id, "_", as.integer(Sys.time()))
      save_posting_plan(
        db_path         = APP_DB_PATH,
        plan_id         = plan_id,
        study_id        = rv$study_id,
        scenario_id     = rv$study_meta$scenario_id  %||% "A",
        ruleset_id      = rv$study_meta$ruleset_id   %||% "COMM_AH_V1",
        mff_rate        = rv$study_meta$mff_rate     %||% 1.08,
        total_amount    = sum(plan$posting_amount, na.rm = TRUE),
        total_lines     = nrow(plan),
        approved_by     = input$approval_name,
        approval_comment= input$approval_comment %||% ""
      )
      upsert_study_session(APP_DB_PATH, rv$study_id, status = "approved", current_step = 6L)
      write_audit(APP_DB_PATH, "PLAN_APPROVED", rv$study_id, plan_id,
                  description = paste0("Approved by ", input$approval_name))
    }
    
    showNotification("Plan approved and saved.", type = "message", duration = 5)
  })
  
  observeEvent(input$btn_step6_back, {
    rv$posting_plan <- NULL
    rv$current_step <- 5
  })
  
  # Downloads
  output$dl_csv <- downloadHandler(
    filename = function() {
      paste0("posting_plan_",
             rv$study_meta$scenario_id %||% "A", "_",
             format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
    },
    content = function(file) {
      req(rv$posting_plan)
      readr::write_csv(rv$posting_plan, file)
    }
  )
  
  output$dl_xlsx <- downloadHandler(
    filename = function() {
      paste0("posting_plan_",
             rv$study_meta$scenario_id %||% "A", "_",
             format(Sys.time(), "%Y%m%d_%H%M%S"), ".xlsx")
    },
    content = function(file) {
      req(rv$posting_plan)
      plan <- rv$posting_plan
      wb   <- openxlsx::createWorkbook()
      
      # Summary sheet
      dest_sum <- summarise_destinations(plan)
      openxlsx::addWorksheet(wb, "Summary")
      openxlsx::writeData(wb, "Summary",
                          data.frame(
                            Field = c("Study","CPMS ID","Scenario","MFF Rate","Total Lines","Total Amount (£)","Status","Approved By","Approval Date"),
                            Value = c(rv$study_meta$study_name %||% "—",
                                      rv$study_meta$cpms_id    %||% "—",
                                      rv$study_meta$scenario_id %||% "A",
                                      rv$study_meta$mff_rate    %||% 1.08,
                                      nrow(plan),
                                      round(sum(plan$posting_amount, na.rm = TRUE), 2),
                                      if (rv$approval$approved) "Approved" else "Draft",
                                      rv$approval$by %||% "—",
                                      if (!is.null(rv$approval$timestamp))
                                        format(rv$approval$timestamp, "%Y-%m-%d %H:%M") else "—")
                          ), startRow = 1)
      
      openxlsx::writeData(wb, "Summary", dest_sum, startRow = 12)
      
      # Posting lines sheet
      openxlsx::addWorksheet(wb, "Posting Lines")
      openxlsx::writeData(wb, "Posting Lines", plan)
      
      # Audit sheet
      openxlsx::addWorksheet(wb, "Audit")
      openxlsx::writeData(wb, "Audit", plan)
      
      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
}

# =============================================================================
# Launch
# =============================================================================
shinyApp(ui, server)