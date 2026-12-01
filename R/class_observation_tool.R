# --------------------------------------------------------------------------------
# R6 Class: ObservationTool (Subclass of Tool)
# --------------------------------------------------------------------------------
#
# This module provides the ObservationTool R6 class for managing observation/checklist
# XLSForms used in Kobo, ODK, and other data collection applications.
#
# ObservationTool extends the base Tool class with functionality specific to
# observation surveys, including checklist item extraction and observation type
# classification.
#
# XLSForm Reference: https://xlsform.org/en/
# --------------------------------------------------------------------------------

#' @title ObservationTool R6 Class
#' @description
#' Subclass of Tool for managing observation/checklist XLSForms.
#' Observation tools are typically used for:
#' - Water point observations
#' - Latrine/sanitation facility observations
#' - Health facility observations
#' - Market observations
#' - Community observations
#'
#' @export
ObservationTool <- R6::R6Class(
"ObservationTool",
inherit = Tool,
public = list(

  #' @description
  #' Initialize a new ObservationTool object.
  #'
  #' On initialization, the master survey and choices are loaded from the
  #' bundled \code{iphra_observation_tool_dummy.xlsx} template stored in the
  #' package \code{inst/resources} folder.  Any explicitly supplied
  #' \code{survey}, \code{choices}, or \code{settings} arguments override
  #' the defaults.
  #'
  #' @param name Optional name for the tool.
  #' @param survey Optional data.frame to use as the master survey (overrides default).
  #' @param choices Optional data.frame to use as the master choices (overrides default).
  #' @param settings Optional data.frame to use as settings (overrides default).
  #' @param observation_type Type of observation (e.g., "water_point", "latrine").
  #' @return A new ObservationTool object.
  initialize = function(name = NULL,
                        survey = NULL,
                        choices = NULL,
                        settings = NULL,
                        observation_type = "general") {
    origin <- "ObservationTool$initialize"
    super$initialize(
      name = name %||% "Observation Tool",
      survey = survey,
      choices = choices,
      settings = settings
    )

    self$set(field = "..tool_type", value = "observation")
    self$set(field = "..observation_type", value = observation_type)

    # Load the bundled default observation tool template if no overrides given
    if (is.null(survey) && is.null(choices)) {
      result <- private$..phr_try_step(
        {
          default_path <- system.file(
            "resources", "iphra_observation_tool_dummy.xlsx",
            package = "phr"
          )
          if (nchar(default_path) > 0) {
            private$..load_default_tool(default_path)
          }
        },
        step = private$..phr_txt("Loading default observation tool")
      )
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = origin, display = TRUE, message = result$error, level = "error")
        phrutils::phr_error(message = result$error, origin = origin, hint = result$hint)
      }
    }

    private$..touch(
      log = TRUE,
      touch = FALSE,
      name = origin,
      message = paste0(
        "Completed initialization of ObservationTool (", nrow(private$..survey), " survey row(s), ",
        nrow(private$..choices), " choice row(s))."
      )
    )
    invisible(self)
  }
),

private = list(
  # @field observation_type Type of observation.
  ..observation_type = NULL,

  ..additional_get_fields = function() {
    unique(c(super$..additional_get_fields(), "..tool_type", "..observation_type"))
  },

  ..additional_set_fields = function() {
    unique(c(super$..additional_set_fields(), "..tool_type", "..observation_type"))
  }
)
)

