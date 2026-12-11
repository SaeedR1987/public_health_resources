#' QualDataAnalysisPlanLog: Qualitative Data Analysis Plan Log Class
#'
#' @description
#' A specialized Log class holding the qualitative data analysis plan (qual
#' DAP). The plan is stored in long form: one row per variable (and per
#' canonical value for closed-ended variables), carrying the dataset column
#' name and labels together with up to three framework codes
#' (\code{primary_code}, \code{secondary_code}, \code{tertiary_code}).
#'
#' @details
#' Required columns:
#' * variable: canonical variable (role) name from the Data variable map
#' * column_name: matching column name in the dataset
#' * variable_label: presentation label of the variable
#' * value: canonical value (NA for open-ended / non-categorical variables)
#' * value_label: presentation label of the value
#' * primary_code, secondary_code, tertiary_code: framework codes. Allowed
#'   values are the sub-pillars (and pillars) of the framework passed to
#'   \code{set_allowed_codes()} / \code{initialize()}.
#'
#' Default codes can be drawn from a \emph{qual DAP schema} (see
#' \code{inst/resources/qual_dap_schema_template.xlsx}) with columns
#' \code{variable}, \code{primary_code}, \code{secondary_code} and
#' \code{tertiary_code}, matched against the variable names in the Data
#' variable map.
#'
#' @keywords internal
QualDataAnalysisPlanLog <- R6::R6Class(
  classname = "QualDataAnalysisPlanLog",
  inherit = Log,

  public = list(

    #' @description
    #' Creates a new QualDataAnalysisPlanLog.
    #'
    #' @param log_df Optional data.frame of existing plan entries
    #' @param log_name Character name for the log
    #' @param required_columns Character vector; defaults to the qual DAP columns
    #' @param schema List; defaults to the qual DAP schema
    #' @param allowed_codes Optional character vector of allowed framework codes
    #'   for the three code columns
    #'
    #' @return A new QualDataAnalysisPlanLog R6 object
    initialize = function(log_df = NULL,
                          log_name = "Qual Data Analysis Plan",
                          required_columns = NULL,
                          schema = NULL,
                          allowed_codes = NULL) {

      required_columns <- required_columns %||% c(
        "variable",
        "column_name",
        "variable_label",
        "value",
        "value_label",
        "primary_code",
        "secondary_code",
        "tertiary_code"
      )

      schema <- schema %||% list(
        types = stats::setNames(
          as.list(rep("character", length(required_columns))),
          required_columns
        ),
        allowed_values = list()
      )

      super$initialize(
        log_df = log_df,
        log_name = log_name,
        required_columns = required_columns,
        schema = schema
      )

      if (!is.null(allowed_codes)) {
        self$set_allowed_codes(allowed_codes)
      }

      private$..touch(
        log = TRUE, touch = FALSE, display = FALSE,
        name = paste0(log_name, "$initialize"),
        message = private$..phr_txt("QualDataAnalysisPlanLog {log_name} initialized.")
      )
    },

    #' @description
    #' Set the allowed values for the primary, secondary and tertiary code
    #' columns (typically the framework sub-pillars).
    #'
    #' @param codes Character vector of allowed codes; NA is always allowed.
    #' @return Invisibly returns self.
    set_allowed_codes = function(codes) {
      private$..phr_try({
        codes <- unique(as.character(stats::na.omit(codes)))
        schema <- private$..schema %||% list()
        allowed <- schema$allowed_values %||% list()
        for (col in private$..code_columns) {
          allowed[[col]] <- c(NA_character_, codes)
        }
        schema$allowed_values <- allowed
        self$set(field = "..schema", value = schema)
        self$set(field = "..allowed_codes", value = codes)
        private$..touch(
          log = TRUE, touch = FALSE, display = FALSE,
          name = paste0(private$..log_name, "$set_allowed_codes"),
          message = private$..phr_txt("Set {length(codes)} allowed framework code(s).")
        )
      },
      on_error = "abort",
      origin = paste0(private$..log_name, "$set_allowed_codes"))
      invisible(self)
    },

    #' @description
    #' Build the long-form plan from a Data object's maps and labels, and fill
    #' default codes from a qual DAP schema.
    #'
    #' @param variable_map Named list: variable name -> dataset column name
    #' @param variable_label Named list: variable name -> label
    #' @param value_label Named list: variable name -> named vector of value
    #'   labels (names are canonical values)
    #' @param value_map Named list: variable name -> named list of canonical
    #'   value -> dataset value(s)
    #' @param data Optional data frame; variables whose column is absent from it
    #'   are dropped
    #' @param qual_dap_schema Optional data.frame with columns \code{variable},
    #'   \code{primary_code}, \code{secondary_code}, \code{tertiary_code}
    #' @return Invisibly returns self.
    populate_from_data = function(variable_map = NULL,
                                  variable_label = NULL,
                                  value_label = NULL,
                                  value_map = NULL,
                                  data = NULL,
                                  qual_dap_schema = NULL) {
      private$..phr_try({
        variable_map <- variable_map %||% list()
        rows <- list()

        for (var in names(variable_map)) {
          col <- as.character(variable_map[[var]])[1]
          if (is.na(col) || !nzchar(col)) next
          if (!is.null(data) && !col %in% names(data)) next

          var_lab <- variable_label[[var]] %||% var
          vals <- names(value_label[[var]] %||% value_map[[var]])

          if (length(vals) == 0) {
            vals <- NA_character_
            val_labs <- NA_character_
          } else {
            val_labs <- vapply(vals, function(v) {
              as.character((value_label[[var]] %||% list())[[v]] %||% v)[1]
            }, character(1))
          }

          rows[[length(rows) + 1L]] <- tibble::tibble(
            variable = var,
            column_name = col,
            variable_label = as.character(var_lab)[1],
            value = as.character(vals),
            value_label = unname(as.character(val_labs)),
            primary_code = NA_character_,
            secondary_code = NA_character_,
            tertiary_code = NA_character_
          )
        }

        df <- if (length(rows) == 0) {
          private$..empty_log_template()
        } else {
          dplyr::bind_rows(rows)
        }

        df <- private$..apply_default_codes(df, qual_dap_schema)
        self$set(field = "..log_df", value = df)

        private$..touch(
          log = TRUE, touch = FALSE, display = FALSE,
          name = paste0(private$..log_name, "$populate_from_data"),
          message = private$..phr_txt("Populated qual DAP with {nrow(df)} row(s) for {length(unique(df$variable))} variable(s).")
        )
      },
      on_error = "abort",
      origin = paste0(private$..log_name, "$populate_from_data"))
      invisible(self)
    },

    #' @description
    #' Set the framework codes for all rows of a variable.
    #'
    #' @param variable Character variable name present in the plan
    #' @param primary_code,secondary_code,tertiary_code Framework codes (NA to clear)
    #' @return Invisibly returns self.
    set_codes = function(variable,
                         primary_code = NA_character_,
                         secondary_code = NA_character_,
                         tertiary_code = NA_character_) {
      private$..phr_try({
        df <- private$..log_df
        idx <- which(df$variable == variable)
        if (length(idx) == 0) {
          phrutils::phr_error(
            private$..log_name,
            private$..phr_txt("Variable '{variable}' not found in the qual data analysis plan.")
          )
        }

        new_codes <- list(
          primary_code = primary_code,
          secondary_code = secondary_code,
          tertiary_code = tertiary_code
        )
        allowed <- private$..allowed_codes
        for (col in names(new_codes)) {
          code <- as.character(new_codes[[col]])[1]
          if (!is.na(code) && length(allowed) > 0 && !code %in% allowed) {
            phrutils::phr_error(
              private$..log_name,
              private$..phr_txt("Code '{code}' is not an allowed framework code.")
            )
          }
          df[[col]][idx] <- code
        }
        self$set(field = "..log_df", value = df)
      },
      on_error = "abort",
      origin = paste0(private$..log_name, "$set_codes"))
      invisible(self)
    }
  ),

  private = list(

    ..allowed_codes = character(0),
    ..code_columns = c("primary_code", "secondary_code", "tertiary_code"),

    ..additional_get_fields = function() {
      c(super$..additional_get_fields(), "..allowed_codes")
    },

    ..additional_set_fields = function() {
      c(super$..additional_set_fields(), "..allowed_codes")
    },

    ..additional_call_fields = function() {
      c(
        super$..additional_call_fields(),
        "set_allowed_codes", "populate_from_data", "set_codes"
      )
    },

    # Fill the code columns from a qual DAP schema keyed on variable name.
    ..apply_default_codes = function(df, qual_dap_schema) {
      if (is.null(qual_dap_schema) || !is.data.frame(qual_dap_schema) ||
          nrow(qual_dap_schema) == 0 || !"variable" %in% names(qual_dap_schema)) {
        return(df)
      }
      for (col in private$..code_columns) {
        if (!col %in% names(qual_dap_schema)) next
        lookup <- stats::setNames(
          as.character(qual_dap_schema[[col]]),
          as.character(qual_dap_schema$variable)
        )
        lookup <- lookup[!duplicated(names(lookup))]
        hit <- unname(lookup[df$variable])
        hit[!nzchar(trimws(hit))] <- NA_character_
        df[[col]] <- hit
      }
      df
    }
  )
)
