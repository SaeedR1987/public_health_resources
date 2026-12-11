#' KeyInformantData Class
#'
#' @description
#' A \code{Data} subclass for qualitative key informant interview data.
#' Loads key-informant specific variable, dependency and indicator schemas and
#' generates \code{QualDataAnalytics} objects through its analytics registry.
#'
#' @seealso [Data], [QualDataAnalytics], [ObservationData]
#' @export
KeyInformantData <- R6::R6Class(
  classname = "KeyInformantData",
  inherit = Data,

  public = list(

    #' @description
    #' Initialize a new KeyInformantData object.
    #'
    #' @param data A data frame of key informant interview records
    #' @param dataset_name A name for this dataset
    #' @param uuid Character name of the unique ID column (default "uuid")
    #' @return A new KeyInformantData object
    initialize = function(data,
                          dataset_name = "KeyInformantData",
                          uuid = "uuid") {
      private$..phr_try({
        super$initialize(data = data, dataset_name = dataset_name, uuid = uuid)
        # Re-map now that the key informant schema is loaded.
        private$..map_schema_vars(stage = "raw")
        private$..map_schema_labels()
      },
      on_error = "abort",
      origin = "KeyInformantData$initialize")
    },

    #' @description
    #' Generate a \code{QualDataAnalytics} object for this dataset.
    #'
    #' @param stage The data stage to use ("standardized" or "clean")
    #' @param type Analytics type from the registry (default "qualitative")
    #' @param analysis_config Optional data analysis plan (data frame or
    #'   \code{QuantDataAnalysisPlanLog}) of closed-ended indicators
    #' @param framework A \code{Framework} object (required for "qualitative")
    #' @return A QualDataAnalytics object or NULL
    generate_data_analytics = function(
      stage = c("standardized", "clean"),
      type = "qualitative",
      analysis_config = NULL,
      framework = NULL
    ) {
      stage <- match.arg(stage)
      private$..qual_framework <- framework
      on.exit(private$..qual_framework <- NULL, add = TRUE)
      super$generate_data_analytics(
        stage = stage,
        type = type,
        analysis_config = analysis_config
      )
    }
  ),

  private = list(

    ..qual_framework = NULL,

    ..default_variable_schema_filename = c(
      "resources",
      "variable_schema_data_key_informant_template.xlsx",
      package = "phr"
    ),

    ..default_dependency_schema_filename = c(
      "resources",
      "dependency_schema_data_key_informant_template.xlsx",
      package = "phr"
    ),

    ..default_indicator_schema_filename = c(
      "resources",
      "indicator_schema_data_key_informant_template.xlsx",
      package = "phr"
    ),

    ..analytics_registry = function() {
      registry <- super$..analytics_registry()
      framework <- private$..qual_framework

      c(
        registry,
        list(
          qualitative = function(data, stage, analysis_config, parent) {
            QualDataAnalytics$new(
              data = data,
              framework = framework,
              dap = analysis_config,
              parent_data_object = parent,
              dataset_name = paste0(private$..dataset_name, "_QualDataAnalytics"),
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
