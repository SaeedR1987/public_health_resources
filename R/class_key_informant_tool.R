# --------------------------------------------------------------------------------
# R6 Class: KeyInformantTool (Subclass of Tool)
# --------------------------------------------------------------------------------
#
# This module provides the KeyInformantTool R6 class for managing key informant
# interview (KII) XLSForms used in Kobo, ODK, and other data collection applications.
#
# KeyInformantTool extends the base Tool class with functionality specific to
# KII surveys, including KII type classification.
#
# XLSForm Reference: https://xlsform.org/en/
# --------------------------------------------------------------------------------

#' @title KeyInformantTool R6 Class
#' @description
#' Subclass of Tool for managing key informant interview (KII) XLSForms.
#' KII tools are typically used for:
#' - Community-level key informant interviews
#' - Service provider interviews
#' - Market vendor interviews
#' - Sector-specific expert interviews
#'
#' @export
KeyInformantTool <- R6::R6Class(
"KeyInformantTool",
inherit = Tool,
public = list(

  #' @description
  #' Initialize a new KeyInformantTool object.
  #'
  #' On initialization, the master survey and choices are loaded from the
  #' bundled \code{iphra_kii_tool_dummy.xlsx} template stored in the package
  #' \code{inst/resources} folder.  Any explicitly supplied \code{survey},
  #' \code{choices}, or \code{settings} arguments override the defaults.
  #'
  #' @param name Optional name for the tool.
  #' @param survey Optional data.frame to use as the master survey (overrides default).
  #' @param choices Optional data.frame to use as the master choices (overrides default).
  #' @param settings Optional data.frame to use as settings (overrides default).
  #' @param kii_type Type of KII (e.g., "community", "health", "fsl", "wash").
  #' @return A new KeyInformantTool object.
  initialize = function(name = NULL,
                        survey = NULL,
                        choices = NULL,
                        settings = NULL,
                        kii_type = "general") {
    origin <- "KeyInformantTool$initialize"
    super$initialize(
      name = name %||% "Key Informant Interview Tool",
      survey = survey,
      choices = choices,
      settings = settings
    )

    self$set(field = "..tool_type", value = "key_informant")
    self$set(field = "..kii_type", value = kii_type)

    # Load the bundled default KII tool template if no overrides given
    if (is.null(survey) && is.null(choices)) {
      result <- private$..phr_try_step(
        {
          default_path <- system.file(
            "resources", "iphra_kii_tool_dummy.xlsx",
            package = "phr"
          )
          if (nchar(default_path) > 0) {
            private$..load_default_tool(default_path)
          }
        },
        step = "Loading default key informant tool"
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
        "Completed initialization of KeyInformantTool (", nrow(private$..survey), " survey row(s), ",
        nrow(private$..choices), " choice row(s))."
      )
    )
    invisible(self)
  }
),

private = list(
  # @field kii_type Type of KII.
  ..kii_type = NULL,

  ..additional_get_fields = function() {
    unique(c(super$..additional_get_fields(), "..tool_type", "..kii_type"))
  },

  ..additional_set_fields = function() {
    unique(c(super$..additional_set_fields(), "..tool_type", "..kii_type"))
  }
)
)
