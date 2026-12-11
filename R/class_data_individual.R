#' IPHRA Individual Data Class
#'
#' The `IndividualData` R6 class extends the base [Data] class to represent
#' person-level survey data. Each record corresponds to one individual
#' enumerated within a household roster.
#'
#' @description
#' This subclass enforces domain-specific validation and schema rules for
#' individual data, including:
#' * Required fields for `uuid` (unique person ID), `hh_uuid` (household linkage), `sex`, and `age`
#' * Optional fields for estimated or exact date of birth, age in months/days,
#'   and household joining status
#' * Schema-based validation of column types and value domains
#' * Optional linkage back to a Household dataset
#'
#' @section Accessible fields:
#' * `household_link`: Optional linkage back to a HouseholdData object
#' * `optional_columns`: Character vector of optional columns for individual data
#'
#' @seealso [Data], [HouseholdData]
#' @export
IndividualData <- R6::R6Class(
  classname = "IndividualData",
  inherit   = Data,

  public = list(

    #' @description
    #' Creates a new IndividualData object with person-level survey data
    #'
    #' @param data Data frame containing individual-level survey data
    #' @param dataset_name Character name for the dataset (default: "IndividualData")
    #' @param metadata Optional list of metadata attributes
    #' @param variable_map Optional named list mapping variable roles to column names.
    #'   Common roles: uuid (person_id), hh_uuid, sex, age, est_dob, exact_dob, age_months, age_days, joined_hh
    #' @param uuid Character name of the person-level unique ID column (defaults to "person_id")
    #' @param hh_uuid Character name of the household linkage column (defaults to "hh_uuid")
    #'
    #' @return A new IndividualData R6 object
    #'
    #' @details
    #' Initialization process:
    #' 1. Merges user variable_map with defaults (uuid defaults to "person_id")
    #' 2. Calls parent Data class initializer
    #' 3. Establishes required columns: uuid, hh_uuid, sex, age
    #' 4. Establishes optional columns: est_dob, exact_dob, age_months, age_days, joined_hh
    #' 5. Loads and merges individual-specific variable schema
    #' 6. Loads default indicator and dependency schemas
    #' 7. Auto-maps schema variables based on column names
    initialize = function(data,
                          dataset_name = "IndividualData",
                          uuid = NULL,
                          hh_uuid = NULL) {

      private$..phr_try({

        # Default mapping for individual-level data
        default_map <- list(
          uuid        = "person_id",        # unique individual ID
          hh_uuid     = "hh_uuid"     # household linkage
        )

        # Step 1: Super-initialize
        result <- phrutils::phr_try_step(
          {
            # Call parent (Data) initializer — uuid now refers to individual identifier
            super$initialize(
              data         = data,
              dataset_name = dataset_name,
              uuid         = if (is.null(uuid)) {default_map$uuid} else {uuid}
            )
          },
        step = private$..phr_txt("Super initialize of IndividualData"),
        hint = private$..phr_txt("Check initialization in parent Data or Asset classes.")
        )
        if (phrutils::phr_failed(result)) {
          return(result)
        }

        private$..touch(
          log = TRUE, touch = FALSE, display = FALSE,
          name = paste0(private$..dataset_name, "$initialize"),
          message = private$..phr_txt("Starting initialize for {dataset_name} as IndividualData object.")
        )

        # Step 2: Map schema vars
        result <- phrutils::phr_try_step(
          {
            # Re-map schema variables now that the individual schema is loaded.
            # Data$initialize() already mapped against the (still empty) parent
            # schema, so roles such as hh_uuid would otherwise stay unmapped until
            # the first standardize() call.
            private$..map_schema_vars(stage = "raw")
          },
          step = private$..phr_txt("Map schema vars for IndividualData"),
          hint = private$..phr_txt("Check variable schema, variable or value maps.")
        )
        if (phrutils::phr_failed(result)) {
          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = paste0(private$..dataset_name, "$initialize$map_schema_vars"),
            message = result$error,
            level = "error"
          )
          return(result)
        }


        # Step 3: Set required columns
        result <- phrutils::phr_try_step(
          {
            # ---- Required & optional columns
            # Merge individual-required columns into Data$required_columns
            # (ensure we store *column names*, not roles)
            ind_required <- c(
              private$..variable_map$uuid,     # unique person identifier
              # household linkage (duplicates allowed): explicit arg > mapped column > default
              if (!is.null(hh_uuid)) {
                hh_uuid
              } else {
                private$..variable_map$hh_uuid %||% default_map$hh_uuid
              },
              private$..variable_map$sex,
              private$..variable_map$age_years
            )
            ind_required <- unique(ind_required[!is.na(ind_required) & ind_required != ""])

            self$set(field = "..required_columns", value = unique(c(private$..required_columns, ind_required)))

          },
          step = private$..phr_txt("Set required columns for IndividualData"),
          hint = private$..phr_txt("Check for presence of required variables: {ind_required}.")
        )
        if (phrutils::phr_failed(result)) {
          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = paste0(private$..dataset_name, "$initialize$required_columns"),
            message = result$error,
            level = "error"
          )
          return(result)
        }

        # Step 3: Set optional columns
        result <- phrutils::phr_try_step(
          {
            # Optional (mapped) columns
            self$set(field = "..optional_columns", value = c(
              private$..optional_columns,
              private$..variable_map$est_dob,
              private$..variable_map$exact_dob,
              private$..variable_map$age_months,
              private$..variable_map$age_days
            ))
          },
          step = private$..phr_txt("Setting optional columns for IndividualData"),
          hint = private$..phr_txt("Check for presence of optional variables")
        )
        if (phrutils::phr_failed(result)) {
          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = paste0(private$..dataset_name, "$initialize$optional_columns"),
            message = result$error,
            level = "error"
          )
          return(result)
        }

        private$..touch(
          log = TRUE,
          touch = FALSE,
          display = FALSE,
          name = paste0(private$..dataset_name, "$initialize"),
          message = private$..phr_txt("Initialization for {dataset_name} as IndividualData object completed successfully.")
        )
      }, on_error = "abort", origin = "IndividualData$initialize")
    }

  ),

  private = list(

    # Additional fields

    ..household_link   = NULL,  # linkage back to HouseholdData (optional)
    ..optional_columns = NULL,

    # @field ..default_variable_schema_filename Default file name for variable schema xlsx file
    # Should be a two element character vector with the folder and filename.
    # @keywords internal
    ..default_variable_schema_filename = c(
      "resources",
      "variable_schema_data_individual_roster_template.xlsx",
      package = "phr"
    ),

    # @field ..default_dependency_schema_filename Default file name for dependency schema xlsx file
    # Should be a two element character vector with the folder and filename.
    # @keywords internal
    ..default_dependency_schema_filename = c(
      "resources",
      "dependency_schema_data_individual_roster_template.xlsx",
      package = "phr"
    ),

    # @field ..value_label Named list of presentation-ready value labels
    #  for categorical variables (populated by ..map_schema_labels()).
    # @keywords internal
    ..default_indicator_schema_filename = c(
      "resources",
      "indicator_schema_data_individual_roster_template.xlsx",
      package = "phr"
    ),

    # Post-Validation Hook for Individual Data
    #
    # @description
    # Hook method called after core validation completes. Performs individual-specific validation checks.
    #
    # @param df Data frame that was validated. If NULL, uses raw data from self$get_data("raw")
    #
    # @return Logical indicating validation success (TRUE if no issues, FALSE if warnings occurred)
    #
    # @details
    # Performs individual-specific checks:
    # * Household linkage validation (informational - duplicate hh_uuid expected for multi-member households)
    # * Age validation (checks for negative ages)
    # * Optional household link integrity check if household_link field is set
    ..post_validate = function(df = NULL) {

      nm <- private$..dataset_name

      # Track whether any issues occurred
      had_issues <- FALSE

      private$..phr_try({

        if (is.null(df)) df <- self$get_data("raw")

        # Household linkage may duplicate — informational only
        hh_uuid_col <- private$..variable_map$hh_uuid
        if (!is.null(hh_uuid_col) && hh_uuid_col %in% names(df)) {
          dup_hh <- df[[hh_uuid_col]][duplicated(df[[hh_uuid_col]])]
          if (length(dup_hh) > 0) {
            private$..touch(
              log = TRUE, touch = FALSE, display = FALSE,
              name = paste0(nm, "$..post_validate"),
              message = private$..phr_txt(
                "Duplicate household linkages detected (expected for multi-member households)."
              )
            )
          }
        }

        # Check that age is non-negative
        age_col <- private$..variable_map$age
        if (!is.null(age_col) && age_col %in% names(df)) {
          if (any(df[[age_col]] < 0, na.rm = TRUE)) {
            phrutils::phr_warning(nm, private$..phr_txt("Negative ages detected."))
            had_issues <- TRUE
          }
        }

        # Optional link integrity check
        if (!is.null(private$..household_link)) {
          private$..touch(
            log = TRUE, touch = FALSE, display = FALSE,
            name = paste0(nm, "$..post_validate"),
            message = private$..phr_txt("Validating linked HouseholdData (placeholder).")
          )
        }

        private$..touch(
          log = TRUE, touch = FALSE, display = FALSE,
          name = paste0(nm, "$..post_validate"),
          message = private$..phr_txt("Post-validation for {nm} complete; issues found: {had_issues}.")
        )

      }, on_error = "warn", origin = paste0(private$..dataset_name, "$post_validate"))

      # Return TRUE (good) or FALSE (warnings occurred)
      return(!had_issues)
    },

    ..analytics_registry = function() {

      # registry <- super$..analytics_registry()

      c(
        list(
          demographics = function(data,
                         stage,
                         analysis_config,
                         parent) {

            DemographicsDataAnalytics$new(
              data = data,
              dap = analysis_config,
              parent_data_object = parent,
              dataset_name = paste0(private$..dataset_name, "_DemographicsDataAnalytics"),
              data_stage_name = stage,
              data_hash = parent$get(field = "..metadata", role = "hash_id"),
              variable_map = parent$get(field = "..variable_map"),
              value_map = parent$get(field = "..value_map"),
              variable_label = parent$get(field = "..variable_label"),
              value_label = parent$get(field = "..value_label")
            )
          }
        )
      )
    }

  )
)
