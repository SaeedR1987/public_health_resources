#' Report R6 Class
#'
#' @description
#' Subclass of \code{\link{Document}} that holds a \code{\link{Protocol}}
#' object, one or more \code{\link{Data}} objects, and one or more
#' \code{\link{DataAnalytics}} objects. Objects are added and removed with
#' \code{add()} and \code{remove()}, which validate against the allowable
#' object registries.
#'
#' @importFrom R6 R6Class
#' @export
Report <- R6::R6Class(
  "Report",
  inherit = Document,
  public = list(
    #' @description
    #' Creates a new Report object.
    #' @param protocol Optional \code{\link{Protocol}} object.
    #' @param datasets Optional (named) list of \code{\link{Data}} objects.
    #' @param data_analytics Optional (named) list of
    #'   \code{\link{DataAnalytics}} objects.
    #' @return A new Report object.
    initialize = function(protocol = NULL,
                          datasets = list(),
                          data_analytics = list()) {
      origin <- "Report$initialize"
      super$initialize()
      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = origin,
        message = "Starting initialization of Report."
      )

      if (!is.null(protocol)) {
        self$add(field = "..protocol", object = protocol)
      }
      private$..add_many("..datasets", datasets)
      private$..add_many("..data_analytics", data_analytics)

      private$..touch(
        log = TRUE,
        touch = FALSE,
        name = origin,
        message = paste0(
          "Report initialized with ", length(private$..datasets),
          " dataset(s) and ", length(private$..data_analytics),
          " data analytics object(s)."
        )
      )
      invisible(self)
    },

    #' @description
    #' Add an object to one of the Report's private fields, after checking it
    #' against the corresponding registry.
    #' @param field One of \code{"..protocol"}, \code{"..datasets"} or
    #'   \code{"..data_analytics"}.
    #' @param object The object to add.
    #' @param name Optional name for list fields. Defaults to the object's
    #'   class plus an index. Ignored for \code{"..protocol"}.
    #' @param overwrite Logical; allow replacing an existing entry of the same
    #'   name (or the existing protocol).
    #' @return The Report object, invisibly.
    add = function(field, object, name = NULL, overwrite = FALSE) {
      origin <- "Report$add"
      field <- private$..validate_field(field, origin)
      private$..validate_object(field, object, origin)

      if (field == "..protocol") {
        if (!is.null(private$..protocol) && !isTRUE(overwrite)) {
          phrutils::phr_error(
            message = "A protocol is already set.",
            origin = origin,
            hint = "Use overwrite = TRUE to replace it."
          )
        }
        private$..protocol <- object
      } else {
        current <- private[[field]]
        if (is.null(name)) {
          name <- paste0(class(object)[1], "_", length(current) + 1)
        }
        if (!is.character(name) || length(name) != 1 || is.na(name) || !nzchar(name)) {
          phrutils::phr_error(
            message = "`name` must be a single non-empty string.",
            origin = origin
          )
        }
        if (name %in% names(current) && !isTRUE(overwrite)) {
          phrutils::phr_error(
            message = paste0("'", name, "' already exists in ", field, "."),
            origin = origin,
            hint = "Use a different name or overwrite = TRUE."
          )
        }
        current[[name]] <- object
        private[[field]] <- current
      }

      private$..touch(
        log = TRUE,
        touch = TRUE,
        name = origin,
        message = paste0("Added ", class(object)[1], " to ", field, ".")
      )
      invisible(self)
    },

    #' @description
    #' Remove an object from one of the Report's private fields.
    #' @param field One of \code{"..protocol"}, \code{"..datasets"} or
    #'   \code{"..data_analytics"}.
    #' @param name Name of the entry to remove. Not used for
    #'   \code{"..protocol"}.
    #' @return The Report object, invisibly.
    remove = function(field, name = NULL) {
      origin <- "Report$remove"
      field <- private$..validate_field(field, origin)

      if (field == "..protocol") {
        private$..protocol <- NULL
      } else {
        current <- private[[field]]
        if (!is.character(name) || length(name) != 1 || !name %in% names(current)) {
          phrutils::phr_error(
            message = paste0("'", paste(name, collapse = ", "), "' not found in ", field, "."),
            origin = origin,
            hint = paste0("Available: ", paste(names(current), collapse = ", "))
          )
        }
        current[[name]] <- NULL
        private[[field]] <- current
      }

      private$..touch(
        log = TRUE,
        touch = TRUE,
        name = origin,
        message = paste0("Removed ", if (is.null(name)) "protocol" else name, " from ", field, ".")
      )
      invisible(self)
    },

    #' @description Get Quarto parameters for rendering. Extends the Document
    #'   parameters with the Report's protocol parameters (if a protocol is
    #'   set) and counts of datasets and data analytics objects.
    #' @return A named list of parameters to pass to Quarto rendering.
    get_quarto_params = function() {
      params <- super$get_quarto_params()

      c(
        params,
        list()
      )

    }
  ),

  private = list(
    # @field ..document_registry Document types a Report can generate.
    # @keywords internal
    ..document_registry = function() {
      utils::modifyList(
        super$..document_registry(),
        list(
          report = list(template = "quarto_doc_template.qmd", package = "phr", format = "docx")
        )
      )
    },

    # @field ..protocol A Protocol object.
    ..protocol = NULL,

    # @field ..datasets Named list of Data objects.
    ..datasets = list(),

    # @field ..data_analytics Named list of DataAnalytics objects.
    ..data_analytics = list(),

    # @field ..protocol_registry Class names allowable for ..protocol.
    # @keywords internal
    ..protocol_registry = function() {
      c("Protocol")
    },

    # @field ..data_registry Class names allowable for ..datasets.
    # @keywords internal
    ..data_registry = function() {
      c("Data")
    },

    # @field ..data_analytics_registry Class names allowable for
    # ..data_analytics.
    # @keywords internal
    ..data_analytics_registry = function() {
      c("DataAnalytics")
    },

    ..registry_for = function(field) {
      switch(
        field,
        "..protocol" = private$..protocol_registry(),
        "..datasets" = private$..data_registry(),
        "..data_analytics" = private$..data_analytics_registry()
      )
    },

    ..validate_field = function(field, origin) {
      allowed <- c("..protocol", "..datasets", "..data_analytics")
      if (!is.character(field) || length(field) != 1 || !field %in% allowed) {
        phrutils::phr_error(
          message = paste0("Invalid field '", paste(field, collapse = ", "), "'."),
          origin = origin,
          hint = paste0("Use one of: ", paste(allowed, collapse = ", "))
        )
      }
      field
    },

    ..validate_object = function(field, object, origin) {
      allowed <- private$..registry_for(field)
      if (!inherits(object, allowed)) {
        phrutils::phr_error(
          message = paste0(
            "Object of class '", class(object)[1], "' is not allowed in ", field, "."
          ),
          origin = origin,
          hint = paste0("Allowed classes: ", paste(allowed, collapse = ", "))
        )
      }
      invisible(TRUE)
    },

    ..add_many = function(field, objects) {
      if (length(objects) == 0) return(invisible(NULL))
      nms <- names(objects)
      for (i in seq_along(objects)) {
        nm <- if (is.null(nms) || !nzchar(nms[i])) NULL else nms[i]
        self$add(field = field, object = objects[[i]], name = nm)
      }
      invisible(NULL)
    }
  )
)
