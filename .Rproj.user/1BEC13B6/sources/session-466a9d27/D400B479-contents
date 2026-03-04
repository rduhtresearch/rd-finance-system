# # =============================================================================
# # setup.R — NHS Research Finance Tool
# # Initialises all databases: finance rules, ICT costing, and app state
# # Run once before launching the app: source("setup.R")
# # =============================================================================
# 
# suppressPackageStartupMessages({
#   library(DBI)
#   library(duckdb)
#   library(dplyr)
# })
# 
# SETUP_DIR     <- path.expand("~/nhs_finance_app_data")
# RULES_DB_PATH <- file.path(SETUP_DIR, "finance_rules_AH.duckdb")
# ICT_DB_PATH   <- file.path(SETUP_DIR, "ict_local.duckdb")
# APP_DB_PATH   <- file.path(SETUP_DIR, "app_data.duckdb")
# 
# if (!dir.exists(SETUP_DIR)) {
#   dir.create(SETUP_DIR, recursive = TRUE)
#   message("Created: ", SETUP_DIR)
# }
# 
# # =============================================================================
# # 1. Finance Rules DB
# # =============================================================================
# create_finance_rules_db <- function(db_path) {
#   message("\n=== Finance Rules Database ===")
#   con <- dbConnect(duckdb::duckdb(), dbdir = db_path)
#   on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
# 
#   for (tbl in c("dist_rules", "amount_map", "routing_rules")) dbExecute(con, paste("DROP TABLE IF EXISTS", tbl))
# 
#   dbExecute(con, "
#     CREATE TABLE dist_rules (
#       ruleset_id           VARCHAR NOT NULL,
#       scenario_id          VARCHAR NOT NULL,
#       row_category         VARCHAR NOT NULL,
#       condition_field      VARCHAR,
#       condition_op         VARCHAR,
#       condition_value      VARCHAR,
#       posting_line_type_id VARCHAR NOT NULL,
#       priority             INTEGER NOT NULL
#     )")
# 
#   dist <- data.frame(
#     ruleset_id           = "COMM_AH_V1",
#     scenario_id          = rep("A", 6),
#     row_category         = c("BASELINE","BASELINE","INVESTIGATION","INVESTIGATION","TRAINING_FEE","CONSULTANT_FEE"),
#     condition_field      = c(NA,"is_medic",NA,"is_medic",NA,NA),
#     condition_op         = c(NA,"=",NA,"=",NA,NA),
#     condition_value      = c(NA,"FALSE",NA,"TRUE",NA,NA),
#     posting_line_type_id = c("BASE_STAFF","BASE_MEDIC","INV_STAFF","INV_MEDIC","TRAINING","CONSULT"),
#     priority             = 1:6,
#     stringsAsFactors     = FALSE
#   )
#   dbWriteTable(con, "dist_rules", dist, append = TRUE)
#   message("  dist_rules: ", nrow(dist), " rules")
# 
#   dbExecute(con, "
#     CREATE TABLE amount_map (
#       posting_line_type_id    VARCHAR PRIMARY KEY,
#       base_mult               DOUBLE NOT NULL,
#       split_mult              DOUBLE NOT NULL,
#       applies_to_row_category VARCHAR
#     )")
# 
#   amt <- data.frame(
#     posting_line_type_id    = c("BASE_STAFF","BASE_MEDIC","INV_STAFF","INV_MEDIC","TRAINING","CONSULT"),
#     base_mult               = c(1.0, 1.0, 1.0, 1.0, 1.0, 1.0),
#     split_mult              = c(0.70, 0.85, 0.60, 0.75, 1.00, 1.00),
#     applies_to_row_category = c("BASELINE","BASELINE","INVESTIGATION","INVESTIGATION","TRAINING_FEE","CONSULTANT_FEE"),
#     stringsAsFactors        = FALSE
#   )
#   dbWriteTable(con, "amount_map", amt, append = TRUE)
#   message("  amount_map: ", nrow(amt), " mappings")
# 
#   dbExecute(con, "
#     CREATE TABLE routing_rules (
#       ruleset_id           VARCHAR NOT NULL,
#       scenario_id          VARCHAR NOT NULL,
#       posting_line_type_id VARCHAR NOT NULL,
#       condition_field      VARCHAR,
#       condition_op         VARCHAR,
#       condition_value      VARCHAR,
#       destination_bucket   VARCHAR NOT NULL,
#       priority             INTEGER NOT NULL
#     )")
# 
#   rr <- data.frame(
#     ruleset_id           = "COMM_AH_V1",
#     scenario_id          = rep("A", 6),
#     posting_line_type_id = c("BASE_STAFF","BASE_MEDIC","INV_STAFF","INV_MEDIC","TRAINING","CONSULT"),
#     condition_field      = rep(NA_character_, 6),
#     condition_op         = rep(NA_character_, 6),
#     condition_value      = rep(NA_character_, 6),
#     destination_bucket   = c("DEST_PROVIDER","DEST_RD","DEST_PROVIDER","DEST_RD","DEST_TRUST_OH","DEST_RD"),
#     priority             = 1:6,
#     stringsAsFactors     = FALSE
#   )
#   dbWriteTable(con, "routing_rules", rr, append = TRUE)
#   message("  routing_rules: ", nrow(rr), " rules")
#   message("  Ready: ", db_path)
# }
# 
# # =============================================================================
# # 2. ICT Costing DB
# # =============================================================================
# create_ict_db <- function(db_path) {
#   message("\n=== ICT Costing Database ===")
#   con <- dbConnect(duckdb::duckdb(), dbdir = db_path)
#   on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
# 
#   dbExecute(con, "DROP TABLE IF EXISTS ict_costing_tbl")
#   dbExecute(con, "
#     CREATE TABLE ict_costing_tbl (
#       CPMS_ID                VARCHAR NOT NULL,
#       Study                  VARCHAR,
#       Visit_Number           VARCHAR NOT NULL,
#       Study_Arm              VARCHAR NOT NULL,
#       Visit_Label            VARCHAR,
#       Activity_Name          VARCHAR,
#       ICT_Cost               DOUBLE  NOT NULL,
#       activity_occurrence_id INTEGER,
#       staff_group            INTEGER
#     )")
#
#   dbExecute(con, "
#     CREATE TABLE IF NOT EXISTS contract_cost_tbl (
#       CPMS_ID        VARCHAR NOT NULL,
#       Visit_Number   VARCHAR NOT NULL,
#       Study_Arm      VARCHAR NOT NULL,
#       Activity_Name  VARCHAR,
#       staff_group    INTEGER,
#       contract_cost  DOUBLE  NOT NULL,
#       saved_at       TIMESTAMP DEFAULT current_timestamp
#     )")
#
#   message("  Ready: ", db_path)
# }
# 
# # =============================================================================
# # 3. App State DB
# # =============================================================================
# create_app_db <- function(db_path) {
#   message("\n=== App State Database ===")
#   con <- dbConnect(duckdb::duckdb(), dbdir = db_path)
#   on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
# 
#   tbls <- c("study_sessions","study_overrides","posting_plans_store","audit_log","mff_rates","organisation_master")
#   for (t in tbls) dbExecute(con, paste("DROP TABLE IF EXISTS", t))
# 
#   dbExecute(con, "
#     CREATE TABLE study_sessions (
#       study_id     VARCHAR PRIMARY KEY,
#       study_name   VARCHAR,
#       cpms_id      VARCHAR,
#       scenario_id  VARCHAR DEFAULT 'A',
#       mff_rate     DOUBLE  DEFAULT 1.08,
#       provider_org VARCHAR,
#       pi_org       VARCHAR,
#       ruleset_id   VARCHAR DEFAULT 'COMM_AH_V1',
#       current_step INTEGER DEFAULT 1,
#       file_name    VARCHAR,
#       status       VARCHAR DEFAULT 'draft',
#       created_at   TIMESTAMP,
#       updated_at   TIMESTAMP
#     )")
# 
#   dbExecute(con, "
#     CREATE TABLE study_overrides (
#       override_id VARCHAR PRIMARY KEY,
#       study_id    VARCHAR NOT NULL,
#       row_id      INTEGER NOT NULL,
#       activity    VARCHAR,
#       sheet_name  VARCHAR,
#       calc_tag    VARCHAR,
#       applied_at  TIMESTAMP
#     )")
# 
#   dbExecute(con, "
#     CREATE TABLE posting_plans_store (
#       plan_id          VARCHAR PRIMARY KEY,
#       study_id         VARCHAR NOT NULL,
#       scenario_id      VARCHAR,
#       ruleset_id       VARCHAR,
#       mff_rate         DOUBLE,
#       total_amount     DOUBLE,
#       total_lines      INTEGER,
#       status           VARCHAR DEFAULT 'draft',
#       generated_at     TIMESTAMP,
#       approved_at      TIMESTAMP,
#       approved_by      VARCHAR,
#       approval_comment VARCHAR
#     )")
# 
#   dbExecute(con, "
#     CREATE TABLE audit_log (
#       event_id    VARCHAR PRIMARY KEY,
#       event_type  VARCHAR NOT NULL,
#       study_id    VARCHAR,
#       plan_id     VARCHAR,
#       description VARCHAR,
#       created_at  TIMESTAMP
#     )")
# 
#   dbExecute(con, "
#     CREATE TABLE mff_rates (
#       rate_id        INTEGER PRIMARY KEY,
#       effective_date DATE   NOT NULL,
#       rate           DOUBLE NOT NULL,
#       note           VARCHAR
#     )")
# 
#   mff <- data.frame(
#     rate_id        = 1:2,
#     effective_date = c("2024-04-01", "2025-04-01"),
#     rate           = c(1.08, 1.09),
#     note           = c("FY 2024/25", "FY 2025/26"),
#     stringsAsFactors = FALSE
#   )
#   dbWriteTable(con, "mff_rates", mff, append = TRUE)
# 
#   dbExecute(con, "
#     CREATE TABLE organisation_master (
#       org_id   VARCHAR PRIMARY KEY,
#       org_name VARCHAR NOT NULL,
#       org_type VARCHAR
#     )")
# 
#   orgs <- data.frame(
#     org_id   = paste0("ORG00", 1:6),
#     org_name = c("University College London Hospitals",
#                  "Oxford University Hospitals",
#                  "Cambridge University Hospitals",
#                  "King's College Hospital",
#                  "Imperial College Healthcare",
#                  "Manchester University NHS Foundation Trust"),
#     org_type = rep("Provider", 6),
#     stringsAsFactors = FALSE
#   )
#   dbWriteTable(con, "organisation_master", orgs, append = TRUE)
# 
#   message("  Ready: ", db_path)
# }
# 
# # =============================================================================
# # Run
# # =============================================================================
# message("Starting NHS Finance Tool Setup...")
# 
# create_finance_rules_db(RULES_DB_PATH)
# create_ict_db(ICT_DB_PATH)
# create_app_db(APP_DB_PATH)
# 
# message("\n=== Setup Complete ===")
# message("  Finance Rules DB : ", RULES_DB_PATH)
# message("  ICT Costing DB   : ", ICT_DB_PATH)
# message("  App State DB     : ", APP_DB_PATH)
# message("\nLaunch the app: shiny::runApp('app.R')")

