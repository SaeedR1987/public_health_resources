#' IntegratedAnalysis: Integrated Quantitative and Qualitative Analysis Class
#'
#' @description
#' An \code{Asset} subclass that brings together several \code{Data} objects,
#' their analytics objects (\code{DataAnalytics} and/or
#' \code{QualDataAnalytics}) and a single \code{Protocol} to support an
#' integrated, framework-based analysis.
#'
#' Two tables are built:
#' \itemize{
#'   \item \strong{Qualitative analysis table} (\code{build_qualitative_table()},
#'     run on initialization). For every framework sub-pillar referenced in the
#'     qualitative data analysis plans (\code{primary_code},
#'     \code{secondary_code}, \code{tertiary_code}) of the held
#'     \code{QualDataAnalytics} objects, two rows are created. Columns are
#'     \code{Pillar}, \code{SubPillar}, \code{Code} (blank), one column per
#'     record of each qualitative dataset (named
#'     \code{<dataset_name>_<record index>}) and \code{Summary}. The first row
#'     of each sub-pillar holds the responses of every question coded against
#'     that sub-pillar (semicolon separated); the second row is left blank for
#'     the user's qualitative coding.
#'   \item \strong{Integrated table} (\code{build_integrated_table()}). One row
#'     per sub-pillar with columns \code{Pillar}, \code{SubPillar},
#'     \code{Indicator}, \code{Value}, \code{Quant_Severity},
#'     \code{Qual_Summary}, \code{Qual_Severity}, \code{Summary} and
#'     \code{Overall_Severity}. \code{Indicator} and \code{Value} are filled
#'     from \code{DataAnalytics} analysis results using the integrated
#'     indicator schema (indicator to pillar/sub-pillar mapping);
#'     \code{Qual_Summary} is taken from the qualitative table's
#'     \code{Summary} column. Severity columns are factors restricted to
#'     \code{Low}, \code{Moderate}, \code{Acute} and \code{Very Acute};
#'     \code{set_integrated_cell()} validates entries and
#'     \code{export_tables()} adds Excel drop-down validation.
#' }
#'
#' Sub-pillar names are not unique across framework pillars (e.g.
#' \code{Quantity}). An ambiguous code is assigned to the pillar containing
#' most of the other codes of the same question; codes may also be written
#' explicitly as \code{"Pillar::SubPillar"}.
#'
#' Extra blank rows can be added below (or the last row removed from) a
#' sub-pillar with \code{add_qual_table_row()}/\code{remove_qual_table_row()}
#' and \code{add_integrated_table_row()}/\code{remove_integrated_table_row()};
#' the top row of a sub-pillar can never be removed, and added rows are kept
#' when the tables are rebuilt.
#'
#' @seealso [QualDataAnalytics], [DataAnalytics], [Protocol], [Framework]
#' @export
IntegratedAnalysis <- R6::R6Class(
  classname = "IntegratedAnalysis",
  inherit = Asset,

  public = list(

    #' @description
    #' Initialize a new IntegratedAnalysis object.
    #'
    #' @param datasets A list of \code{Data} (or subclass) objects. A single
    #'   object is also accepted.
    #' @param analytics A list of \code{DataAnalytics} and/or
    #'   \code{QualDataAnalytics} (or subclass) objects. A single object is
    #'   also accepted.
    #' @param protocol A single \code{Protocol} (or subclass) object, or NULL.
    #' @param indicator_schema Optional data frame with columns
    #'   \code{indicator_name}, \code{pillar} and \code{sub_pillar} overriding
    #'   the default \code{integrated_indicator_schema_template.xlsx}.
    #' @param name Name of the object.
    #' @return A new IntegratedAnalysis object.
    initialize = function(
      datasets = list(),
      analytics = list(),
      protocol = NULL,
      indicator_schema = NULL,
      name = "IntegratedAnalysis"
    ) {
      super$initialize(name = name)
      origin <- "IntegratedAnalysis$initialize"

      private$..phr_try({
        datasets <- private$..as_object_list(datasets)
        analytics <- private$..as_object_list(analytics)

        ok_data <- vapply(datasets, function(x) inherits(x, "Data"), logical(1))
        if (!all(ok_data)) {
          phrutils::phr_error(
            message = "All elements of `datasets` must be Data (or subclass) objects.",
            origin = origin
          )
        }
        ok_an <- vapply(
          analytics,
          function(x) inherits(x, c("DataAnalytics", "QualDataAnalytics")),
          logical(1)
        )
        if (!all(ok_an)) {
          phrutils::phr_error(
            message = "All elements of `analytics` must be DataAnalytics or QualDataAnalytics (or subclass) objects.",
            origin = origin
          )
        }
        if (!is.null(protocol) && !inherits(protocol, "Protocol")) {
          phrutils::phr_error(
            message = "`protocol` must be a Protocol (or subclass) object.",
            origin = origin
          )
        }
        if (!is.null(indicator_schema)) {
          private$..check_indicator_schema(indicator_schema, origin)
        }

        private$..datasets <- datasets
        private$..analytics <- analytics
        private$..protocol <- protocol
        private$..indicator_schema <- if (is.null(indicator_schema)) {
          private$..load_indicator_schema()
        } else {
          tibble::as_tibble(indicator_schema)
        }

        self$build_qualitative_table()

        private$..touch(
          log = TRUE, touch = FALSE, display = FALSE,
          name = origin,
          message = private$..phr_txt("IntegratedAnalysis {name} initialized.")
        )
      },
      on_error = "abort",
      origin = origin)

      invisible(self)
    },

    #' @description
    #' Build the qualitative analysis table from the qualitative data analysis
    #' plans and records of the held \code{QualDataAnalytics} objects and store
    #' it in \code{private$..qualitative_analysis_table}. User entries
    #' (\code{Code}, \code{Summary} and the coding rows) of a previously built
    #' table are kept for sub-pillars that remain.
    #'
    #' @return Invisibly returns self.
    build_qualitative_table = function() {
      private$..phr_try({
        new_tbl <- private$..make_qualitative_table()
        private$..qualitative_analysis_table <- private$..keep_qual_entries(
          new_tbl, private$..qualitative_analysis_table
        )
      },
      on_error = "abort",
      origin = "IntegratedAnalysis$build_qualitative_table")
      invisible(self)
    },

    #' @description
    #' Build the integrated table (one row per framework sub-pillar) and store
    #' it in \code{private$..integrated_table}. \code{Indicator}/\code{Value}
    #' come from the analysis results of the held \code{DataAnalytics} objects
    #' (weighted results preferred, unweighted as fallback) matched through the
    #' integrated indicator schema; \code{Qual_Summary} comes from the
    #' qualitative table's \code{Summary}. User entries (\code{Summary} and the
    #' severity columns) of a previously built table are kept.
    #'
    #' @return Invisibly returns self.
    build_integrated_table = function() {
      private$..phr_try({
        new_tbl <- private$..make_integrated_table()
        private$..integrated_table <- private$..keep_integrated_entries(
          new_tbl, private$..integrated_table
        )
      },
      on_error = "abort",
      origin = "IntegratedAnalysis$build_integrated_table")
      invisible(self)
    },

    #' @description
    #' Set a cell of the qualitative analysis table.
    #'
    #' @param sub_pillar Sub-pillar of the row.
    #' @param column Column name (e.g. \code{"Code"}, \code{"Summary"} or a
    #'   record column).
    #' @param value Character value.
    #' @param row Which row of the sub-pillar to set (1 = responses,
    #'   2 = first coding row, higher values = rows added with
    #'   \code{add_qual_table_row()}). Defaults to 2.
    #' @param pillar Optional pillar, required when the sub-pillar is ambiguous.
    #' @return Invisibly returns self.
    set_qualitative_cell = function(sub_pillar, column, value, row = 2, pillar = NULL) {
      origin <- "IntegratedAnalysis$set_qualitative_cell"
      private$..phr_try({
        tbl <- private$..qualitative_analysis_table
        protected <- c("Pillar", "SubPillar")
        if (!column %in% setdiff(names(tbl), protected)) {
          phrutils::phr_error(
            message = paste0("Unknown or protected column '", column, "'."),
            origin = origin
          )
        }
        idx <- private$..find_rows(tbl, sub_pillar, pillar, origin)
        if (length(row) != 1 || !row %in% seq_along(idx)) {
          phrutils::phr_error(
            message = paste0("`row` must be between 1 and ", length(idx), " for sub-pillar '", sub_pillar, "'."),
            origin = origin
          )
        }
        tbl[[column]][idx[row]] <- as.character(value)
        private$..qualitative_analysis_table <- tbl
      },
      on_error = "abort",
      origin = origin)
      invisible(self)
    },

    #' @description
    #' Set a user-defined cell of the integrated table. Severity columns only
    #' accept \code{Low}, \code{Moderate}, \code{Acute} or \code{Very Acute}
    #' (or NA).
    #'
    #' @param sub_pillar Sub-pillar of the row.
    #' @param column One of \code{"Quant_Severity"}, \code{"Qual_Severity"},
    #'   \code{"Overall_Severity"}, \code{"Summary"} or \code{"Qual_Summary"}.
    #' @param value Value to set.
    #' @param pillar Optional pillar, required when the sub-pillar is ambiguous.
    #' @param row Optional row of the sub-pillar to set (1 = built row, higher
    #'   values = rows added with \code{add_integrated_table_row()}). NULL
    #'   (default) sets all rows of the sub-pillar.
    #' @return Invisibly returns self.
    set_integrated_cell = function(sub_pillar, column, value, pillar = NULL, row = NULL) {
      origin <- "IntegratedAnalysis$set_integrated_cell"
      private$..phr_try({
        tbl <- private$..integrated_table
        if (is.null(tbl)) {
          phrutils::phr_error(
            message = "Integrated table not built yet.",
            origin = origin,
            hint = "Call build_integrated_table() first."
          )
        }
        editable <- c(private$..severity_columns, "Summary", "Qual_Summary")
        if (!column %in% editable) {
          phrutils::phr_error(
            message = paste0(
              "Column '", column, "' is not editable. Editable columns: ",
              paste(editable, collapse = ", "), "."
            ),
            origin = origin
          )
        }
        if (column %in% private$..severity_columns &&
            !(is.na(value) || value %in% private$..severity_levels)) {
          phrutils::phr_error(
            message = paste0(
              "Invalid severity '", value, "'. Allowed values: ",
              paste(private$..severity_levels, collapse = ", "), "."
            ),
            origin = origin
          )
        }
        idx <- private$..find_rows(tbl, sub_pillar, pillar, origin)
        if (!is.null(row)) {
          if (length(row) != 1 || !row %in% seq_along(idx)) {
            phrutils::phr_error(
              message = paste0("`row` must be between 1 and ", length(idx), " for sub-pillar '", sub_pillar, "'."),
              origin = origin
            )
          }
          idx <- idx[row]
        }
        if (column %in% private$..severity_columns) {
          tbl[[column]][idx] <- factor(value, levels = private$..severity_levels)
        } else {
          tbl[[column]][idx] <- as.character(value)
        }
        private$..integrated_table <- tbl
      },
      on_error = "abort",
      origin = origin)
      invisible(self)
    },

    #' @description
    #' Add a blank row below the last row of a sub-pillar in the qualitative
    #' analysis table (e.g. an extra coding row). \code{Pillar} and
    #' \code{SubPillar} are filled; all other cells are blank.
    #'
    #' @param sub_pillar Sub-pillar to add a row to.
    #' @param pillar Optional pillar, required when the sub-pillar is ambiguous.
    #' @return Invisibly returns self.
    add_qual_table_row = function(sub_pillar, pillar = NULL) {
      origin <- "IntegratedAnalysis$add_qual_table_row"
      private$..phr_try({
        private$..qualitative_analysis_table <- private$..add_blank_row(
          private$..qualitative_analysis_table, sub_pillar, pillar, origin
        )
      },
      on_error = "abort",
      origin = origin)
      invisible(self)
    },

    #' @description
    #' Remove the last row of a sub-pillar in the qualitative analysis table.
    #' The top row of a sub-pillar (holding the responses from the data
    #' objects) can never be removed.
    #'
    #' @param sub_pillar Sub-pillar to remove a row from.
    #' @param pillar Optional pillar, required when the sub-pillar is ambiguous.
    #' @return Invisibly returns self.
    remove_qual_table_row = function(sub_pillar, pillar = NULL) {
      origin <- "IntegratedAnalysis$remove_qual_table_row"
      private$..phr_try({
        private$..qualitative_analysis_table <- private$..remove_last_row(
          private$..qualitative_analysis_table, sub_pillar, pillar, origin
        )
      },
      on_error = "abort",
      origin = origin)
      invisible(self)
    },

    #' @description
    #' Add a blank row below the last row of a sub-pillar in the integrated
    #' table. \code{Pillar} and \code{SubPillar} are filled; all other cells
    #' are blank.
    #'
    #' @param sub_pillar Sub-pillar to add a row to.
    #' @param pillar Optional pillar, required when the sub-pillar is ambiguous.
    #' @return Invisibly returns self.
    add_integrated_table_row = function(sub_pillar, pillar = NULL) {
      origin <- "IntegratedAnalysis$add_integrated_table_row"
      private$..phr_try({
        private$..require_integrated_table(origin)
        private$..integrated_table <- private$..add_blank_row(
          private$..integrated_table, sub_pillar, pillar, origin
        )
      },
      on_error = "abort",
      origin = origin)
      invisible(self)
    },

    #' @description
    #' Remove the last row of a sub-pillar in the integrated table. The top
    #' row of a sub-pillar (holding the built indicator and qualitative
    #' content) can never be removed.
    #'
    #' @param sub_pillar Sub-pillar to remove a row from.
    #' @param pillar Optional pillar, required when the sub-pillar is ambiguous.
    #' @return Invisibly returns self.
    remove_integrated_table_row = function(sub_pillar, pillar = NULL) {
      origin <- "IntegratedAnalysis$remove_integrated_table_row"
      private$..phr_try({
        private$..require_integrated_table(origin)
        private$..integrated_table <- private$..remove_last_row(
          private$..integrated_table, sub_pillar, pillar, origin
        )
      },
      on_error = "abort",
      origin = origin)
      invisible(self)
    },

    #' @description
    #' Export the qualitative analysis table and the integrated table to an
    #' xlsx workbook. Severity columns of the integrated table get drop-down
    #' (list) cell validation with the allowed severity values.
    #'
    #' @param path File path of the xlsx workbook.
    #' @return Invisibly returns \code{path}.
    export_tables = function(path) {
      origin <- "IntegratedAnalysis$export_tables"
      private$..phr_try({
        wb <- openxlsx::createWorkbook()

        qual <- private$..qualitative_analysis_table
        if (!is.null(qual)) {
          openxlsx::addWorksheet(wb, "qualitative_analysis")
          openxlsx::writeData(wb, "qualitative_analysis", as.data.frame(qual))
        }

        integ <- private$..integrated_table
        if (!is.null(integ)) {
          openxlsx::addWorksheet(wb, "integrated_analysis")
          out <- as.data.frame(lapply(integ, function(x) {
            if (is.factor(x)) as.character(x) else x
          }), stringsAsFactors = FALSE, check.names = FALSE)
          openxlsx::writeData(wb, "integrated_analysis", out)
          n_rows <- max(nrow(out), 1)
          for (col in private$..severity_columns) {
            openxlsx::dataValidation(
              wb, "integrated_analysis",
              cols = match(col, names(out)),
              rows = seq_len(n_rows) + 1,
              type = "list",
              value = paste0('"', paste(private$..severity_levels, collapse = ","), '"')
            )
          }
        }

        openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
      },
      on_error = "abort",
      origin = origin)
      invisible(path)
    }
  ),

  private = list(

    ..datasets = NULL,
    ..analytics = NULL,
    ..protocol = NULL,
    ..indicator_schema = NULL,
    ..qualitative_analysis_table = NULL,
    ..integrated_table = NULL,
    ..severity_levels = c("Low", "Moderate", "Acute", "Very Acute"),
    ..severity_columns = c("Quant_Severity", "Qual_Severity", "Overall_Severity"),

    ..additional_get_fields = function() {
      c(
        super$..additional_get_fields(),
        "..datasets", "..analytics", "..protocol", "..indicator_schema",
        "..qualitative_analysis_table", "..integrated_table",
        "..severity_levels"
      )
    },

    ..additional_set_fields = function() {
      c(
        super$..additional_set_fields(),
        "..indicator_schema", "..qualitative_analysis_table"
      )
    },

    ..additional_call_fields = function() {
      c(
        super$..additional_call_fields(),
        "build_qualitative_table", "build_integrated_table",
        "set_qualitative_cell", "set_integrated_cell", "export_tables",
        "add_qual_table_row", "remove_qual_table_row",
        "add_integrated_table_row", "remove_integrated_table_row"
      )
    },

    ..require_integrated_table = function(origin) {
      if (is.null(private$..integrated_table)) {
        phrutils::phr_error(
          message = "Integrated table not built yet.",
          origin = origin,
          hint = "Call build_integrated_table() first."
        )
      }
    },

    # A one-row copy of `tbl` with every cell NA (column types kept) except
    # Pillar and SubPillar.
    ..blank_row = function(tbl, pillar, sub_pillar) {
      row <- tbl[1, ]
      for (col in names(row)) row[[col]][1] <- NA
      row$Pillar <- pillar
      row$SubPillar <- sub_pillar
      row
    },

    ..insert_after = function(tbl, pos, rows) {
      dplyr::bind_rows(tbl[seq_len(pos), ], rows, tbl[-seq_len(pos), ])
    },

    ..add_blank_row = function(tbl, sub_pillar, pillar, origin) {
      idx <- private$..find_rows(tbl, sub_pillar, pillar, origin)
      last <- max(idx)
      private$..insert_after(
        tbl, last, private$..blank_row(tbl, tbl$Pillar[last], tbl$SubPillar[last])
      )
    },

    ..remove_last_row = function(tbl, sub_pillar, pillar, origin) {
      idx <- private$..find_rows(tbl, sub_pillar, pillar, origin)
      # The top row of a sub-pillar holds the content from the data objects
      # and is never removed.
      if (length(idx) <= 1) {
        phrutils::phr_error(
          message = paste0(
            "Cannot remove the top row of sub-pillar '", sub_pillar,
            "'; only rows below it can be removed."
          ),
          origin = origin
        )
      }
      tbl[-max(idx), ]
    },

    # Re-insert user-added rows of `old_tbl` (rows beyond those in `new_tbl`
    # for a sub-pillar) below the last row of that sub-pillar in `new_tbl`.
    ..restore_added_rows = function(new_tbl, old_tbl) {
      if (is.null(old_tbl) || nrow(old_tbl) == 0 || nrow(new_tbl) == 0) return(new_tbl)
      old_pair <- paste(old_tbl$Pillar, old_tbl$SubPillar, sep = "\r")
      extra <- which(
        !private$..row_keys(old_tbl) %in% private$..row_keys(new_tbl) &
          old_pair %in% paste(new_tbl$Pillar, new_tbl$SubPillar, sep = "\r")
      )
      for (i in extra) {
        row <- private$..blank_row(new_tbl, old_tbl$Pillar[i], old_tbl$SubPillar[i])
        for (col in intersect(names(row), names(old_tbl))) {
          row[[col]][1] <- old_tbl[[col]][i]
        }
        pos <- max(which(paste(new_tbl$Pillar, new_tbl$SubPillar, sep = "\r") == old_pair[i]))
        new_tbl <- private$..insert_after(new_tbl, pos, row)
      }
      new_tbl
    },

    ..as_object_list = function(x) {
      if (is.null(x)) return(list())
      if (inherits(x, "R6")) return(list(x))
      as.list(x)
    },

    ..check_indicator_schema = function(schema, origin) {
      req <- c("indicator_name", "pillar", "sub_pillar")
      if (!is.data.frame(schema) || !all(req %in% names(schema))) {
        phrutils::phr_error(
          message = paste0(
            "`indicator_schema` must be a data frame with columns: ",
            paste(req, collapse = ", "), "."
          ),
          origin = origin
        )
      }
    },

    ..load_indicator_schema = function() {
      path <- system.file("resources", "integrated_indicator_schema_template.xlsx", package = "phr")
      if (!nzchar(path)) {
        return(tibble::tibble(
          indicator_name = character(), pillar = character(), sub_pillar = character()
        ))
      }
      readxl::read_excel(path, col_types = "text")
    },

    # The Framework used for pillar/sub-pillar lookup: the protocol's framework
    # first, then the framework of the first QualDataAnalytics object.
    ..resolve_framework = function() {
      fw <- if (!is.null(private$..protocol)) private$..protocol$framework else NULL
      if (inherits(fw, "Framework") && is.data.frame(fw$master_objectives_schema)) {
        return(fw)
      }
      for (a in private$..analytics) {
        if (inherits(a, "QualDataAnalytics")) {
          fw <- a$get(field = "..framework")
          if (inherits(fw, "Framework") && is.data.frame(fw$master_objectives_schema)) {
            return(fw)
          }
        }
      }
      NULL
    },

    # Unique pillar/sub-pillar pairs of the framework (adjusted schema when
    # available, otherwise master), in framework order.
    ..framework_pairs = function(adjusted = FALSE) {
      empty <- tibble::tibble(Pillar = character(), SubPillar = character())
      fw <- private$..resolve_framework()
      if (is.null(fw)) return(empty)
      sch <- fw$master_objectives_schema
      if (adjusted && is.data.frame(fw$modified_objectives_schema) &&
          nrow(fw$modified_objectives_schema) > 0) {
        sch <- fw$modified_objectives_schema
      }
      if (!all(c("pillar", "sub_pillar") %in% names(sch))) return(empty)
      out <- tibble::tibble(
        Pillar = as.character(sch$pillar),
        SubPillar = as.character(sch$sub_pillar)
      )
      out <- out[!is.na(out$Pillar) & !is.na(out$SubPillar), ]
      dplyr::distinct(out)
    },

    # Resolve each code of one question to a (Pillar, SubPillar) pair.
    ..resolve_codes = function(codes, fw_pairs) {
      rows <- lapply(codes, function(code) {
        if (grepl("::", code, fixed = TRUE)) {
          parts <- trimws(strsplit(code, "::", fixed = TRUE)[[1]])
          return(tibble::tibble(Pillar = parts[1], SubPillar = parts[2]))
        }
        cand <- unique(fw_pairs$Pillar[fw_pairs$SubPillar == code])
        if (length(cand) == 0) {
          pillar <- if (code %in% fw_pairs$Pillar) code else NA_character_
        } else if (length(cand) == 1) {
          pillar <- cand
        } else {
          others <- setdiff(codes, code)
          score <- vapply(cand, function(p) {
            sum(others %in% c(p, fw_pairs$SubPillar[fw_pairs$Pillar == p]))
          }, numeric(1))
          pillar <- cand[which.max(score)]
        }
        tibble::tibble(Pillar = pillar, SubPillar = code)
      })
      dplyr::bind_rows(rows)
    },

    # Format one response, translating (space separated) values to labels.
    ..format_response = function(x, value_lookup) {
      if (is.null(x) || length(x) == 0 || is.na(x)) return(NA_character_)
      x <- trimws(as.character(x))
      if (!nzchar(x)) return(NA_character_)
      if (length(value_lookup) == 0) return(x)
      tokens <- strsplit(x, "\\s+")[[1]]
      if (all(tokens %in% names(value_lookup))) {
        return(paste(unname(value_lookup[tokens]), collapse = ", "))
      }
      x
    },

    ..make_qualitative_table = function() {
      fw_pairs <- private$..framework_pairs()
      qas <- Filter(function(a) inherits(a, "QualDataAnalytics"), private$..analytics)
      code_cols <- c("primary_code", "secondary_code", "tertiary_code")

      used_names <- character(0)
      mappings <- list()
      record_cols <- list()

      for (k in seq_along(qas)) {
        qa <- qas[[k]]
        nm <- qa$get(field = "..dataset_name") %||% paste0("qual_data_", k)
        nm <- utils::tail(make.unique(c(used_names, nm), sep = "_"), 1)
        used_names <- c(used_names, nm)

        data <- qa$get(field = "..data")
        n_rec <- if (is.data.frame(data)) nrow(data) else 0
        cols <- if (n_rec > 0) paste0(nm, "_", seq_len(n_rec)) else character(0)
        record_cols[[k]] <- cols

        dap <- qa$get(field = "..qual_dap")$get(field = "..log_df")
        if (is.null(dap) || nrow(dap) == 0 || n_rec == 0) next

        for (v in unique(dap$variable)) {
          vrows <- dap[dap$variable == v, , drop = FALSE]
          codes <- unique(unlist(vrows[intersect(code_cols, names(vrows))]))
          codes <- codes[!is.na(codes) & nzchar(trimws(codes))]
          if (length(codes) == 0) next
          col <- stats::na.omit(vrows$column_name)[1]
          if (is.na(col) || !col %in% names(data)) next

          lk <- vrows[!is.na(vrows$value) & nzchar(vrows$value), , drop = FALSE]
          value_lookup <- if (nrow(lk) > 0) {
            stats::setNames(
              ifelse(is.na(lk$value_label), lk$value, lk$value_label),
              lk$value
            )
          } else {
            character(0)
          }
          responses <- vapply(
            data[[col]],
            private$..format_response,
            character(1),
            value_lookup = value_lookup
          )

          pairs <- private$..resolve_codes(trimws(codes), fw_pairs)
          for (p in seq_len(nrow(pairs))) {
            mappings[[length(mappings) + 1]] <- list(
              Pillar = pairs$Pillar[p],
              SubPillar = pairs$SubPillar[p],
              columns = cols,
              responses = unname(responses)
            )
          }
        }
      }

      all_cols <- unlist(record_cols)
      template <- c("Pillar", "SubPillar", "Code", all_cols, "Summary")
      if (length(mappings) == 0) {
        out <- tibble::as_tibble(
          stats::setNames(
            replicate(length(template), character(0), simplify = FALSE),
            template
          )
        )
        return(out)
      }

      keys <- dplyr::distinct(tibble::tibble(
        Pillar = vapply(mappings, `[[`, character(1), "Pillar"),
        SubPillar = vapply(mappings, `[[`, character(1), "SubPillar")
      ))
      fw_order <- match(
        paste(keys$Pillar, keys$SubPillar, sep = "\r"),
        paste(fw_pairs$Pillar, fw_pairs$SubPillar, sep = "\r")
      )
      keys <- keys[order(is.na(fw_order), fw_order), ]

      n <- nrow(keys) * 2
      out <- tibble::tibble(
        Pillar = rep(keys$Pillar, each = 2),
        SubPillar = rep(keys$SubPillar, each = 2),
        Code = NA_character_
      )
      for (col in all_cols) out[[col]] <- rep(NA_character_, n)
      out$Summary <- NA_character_

      for (i in seq_len(nrow(keys))) {
        row1 <- 2 * i - 1
        hits <- Filter(function(m) {
          identical(m$Pillar, keys$Pillar[i]) && identical(m$SubPillar, keys$SubPillar[i])
        }, mappings)
        for (m in hits) {
          for (j in seq_along(m$columns)) {
            r <- m$responses[j]
            if (is.na(r)) next
            cur <- out[[m$columns[j]]][row1]
            out[[m$columns[j]]][row1] <- if (is.na(cur)) r else paste(cur, r, sep = "; ")
          }
        }
      }
      out
    },

    ..row_keys = function(tbl) {
      base <- paste(tbl$Pillar, tbl$SubPillar, sep = "\r")
      paste(base, stats::ave(seq_along(base), base, FUN = seq_along), sep = "\r")
    },

    ..keep_qual_entries = function(new_tbl, old_tbl) {
      if (is.null(old_tbl) || nrow(old_tbl) == 0 || nrow(new_tbl) == 0) return(new_tbl)
      idx <- match(private$..row_keys(new_tbl), private$..row_keys(old_tbl))
      record_cols <- setdiff(names(new_tbl), c("Pillar", "SubPillar", "Code", "Summary"))
      for (col in intersect(c("Code", "Summary"), names(old_tbl))) {
        keep <- !is.na(idx)
        new_tbl[[col]][keep] <- old_tbl[[col]][idx[keep]]
      }
      coding_rows <- which(!is.na(idx) & seq_len(nrow(new_tbl)) %% 2 == 0)
      for (col in intersect(record_cols, names(old_tbl))) {
        new_tbl[[col]][coding_rows] <- old_tbl[[col]][idx[coding_rows]]
      }
      private$..restore_added_rows(new_tbl, old_tbl)
    },

    # Collect results tibbles of all DataAnalytics objects (weighted results
    # preferred, unweighted results as fallback).
    ..quant_results = function() {
      collect <- function(res) {
        if (is.null(res) || !is.list(res)) return(list())
        if (is.data.frame(res$survey_design) && nrow(res$survey_design) > 0) {
          return(list(res$survey_design))
        }
        if (is.data.frame(res$base) && nrow(res$base) > 0) {
          return(list(res$base))
        }
        if (is.data.frame(res)) return(list())
        unlist(lapply(res, collect), recursive = FALSE)
      }
      out <- list()
      for (a in private$..analytics) {
        if (!inherits(a, "DataAnalytics")) next
        out <- c(out, collect(a$get(field = "..analysis_results")))
      }
      out <- lapply(out, function(df) {
        tibble::tibble(
          indicator_name = as.character(df$indicator_name),
          point.estimate = suppressWarnings(as.numeric(df$point.estimate)),
          group_name = if ("group_name" %in% names(df)) as.character(df$group_name) else NA_character_,
          indicator_unit = if ("indicator_unit" %in% names(df)) as.character(df$indicator_unit) else NA_character_
        )
      })
      dplyr::bind_rows(
        tibble::tibble(
          indicator_name = character(), point.estimate = numeric(),
          group_name = character(), indicator_unit = character()
        ),
        out
      )
    },

    ..format_indicator_value = function(res) {
      vals <- vapply(seq_len(nrow(res)), function(i) {
        est <- if (is.na(res$point.estimate[i])) "NA" else format(round(res$point.estimate[i], 2))
        unit <- res$indicator_unit[i]
        if (!is.na(unit) && nzchar(unit)) est <- paste(est, unit)
        grp <- res$group_name[i]
        if (!is.na(grp) && nzchar(grp)) est <- paste0(grp, ": ", est)
        est
      }, character(1))
      paste(vals, collapse = ", ")
    },

    ..make_integrated_table = function() {
      schema <- private$..indicator_schema
      schema <- tibble::tibble(
        indicator_name = as.character(schema$indicator_name),
        Pillar = as.character(schema$pillar),
        SubPillar = as.character(schema$sub_pillar)
      )
      qual <- private$..qualitative_analysis_table
      qual_pairs <- if (!is.null(qual) && nrow(qual) > 0) {
        dplyr::distinct(qual[, c("Pillar", "SubPillar")])
      } else {
        NULL
      }
      results <- private$..quant_results()
      matched <- schema[schema$indicator_name %in% results$indicator_name, ]

      keys <- dplyr::bind_rows(
        private$..framework_pairs(adjusted = TRUE),
        qual_pairs,
        matched[, c("Pillar", "SubPillar")]
      )
      keys <- dplyr::distinct(keys[!is.na(keys$SubPillar), ])

      n <- nrow(keys)
      sev <- factor(rep(NA_character_, n), levels = private$..severity_levels)
      out <- tibble::tibble(
        Pillar = keys$Pillar,
        SubPillar = keys$SubPillar,
        Indicator = rep(NA_character_, n),
        Value = rep(NA_character_, n),
        Quant_Severity = sev,
        Qual_Summary = rep(NA_character_, n),
        Qual_Severity = sev,
        Summary = rep(NA_character_, n),
        Overall_Severity = sev
      )

      same_key <- function(a_p, a_s, b_p, b_s) {
        a_s == b_s & ((is.na(a_p) & is.na(b_p)) | (!is.na(a_p) & !is.na(b_p) & a_p == b_p))
      }

      for (i in seq_len(n)) {
        inds <- unique(matched$indicator_name[
          same_key(matched$Pillar, matched$SubPillar, out$Pillar[i], out$SubPillar[i])
        ])
        if (length(inds) > 0) {
          out$Indicator[i] <- paste(inds, collapse = "; ")
          out$Value[i] <- paste(vapply(inds, function(ind) {
            private$..format_indicator_value(results[results$indicator_name == ind, ])
          }, character(1)), collapse = "; ")
        }
        if (!is.null(qual) && nrow(qual) > 0) {
          s <- qual$Summary[same_key(qual$Pillar, qual$SubPillar, out$Pillar[i], out$SubPillar[i])]
          s <- s[!is.na(s) & nzchar(trimws(s))]
          if (length(s) > 0) out$Qual_Summary[i] <- paste(s, collapse = "; ")
        }
      }
      out
    },

    ..keep_integrated_entries = function(new_tbl, old_tbl) {
      if (is.null(old_tbl) || nrow(old_tbl) == 0 || nrow(new_tbl) == 0) return(new_tbl)
      idx <- match(private$..row_keys(new_tbl), private$..row_keys(old_tbl))
      keep <- !is.na(idx)
      for (col in c(private$..severity_columns, "Summary")) {
        new_tbl[[col]][keep] <- old_tbl[[col]][idx[keep]]
      }
      private$..restore_added_rows(new_tbl, old_tbl)
    },

    ..find_rows = function(tbl, sub_pillar, pillar, origin) {
      hit <- which(tbl$SubPillar == sub_pillar)
      if (!is.null(pillar)) hit <- hit[!is.na(tbl$Pillar[hit]) & tbl$Pillar[hit] == pillar]
      if (length(hit) == 0) {
        phrutils::phr_error(
          message = paste0("Sub-pillar '", sub_pillar, "' not found."),
          origin = origin
        )
      }
      if (length(unique(tbl$Pillar[hit])) > 1) {
        phrutils::phr_error(
          message = paste0("Sub-pillar '", sub_pillar, "' exists in several pillars."),
          origin = origin,
          hint = "Supply `pillar`."
        )
      }
      hit
    }
  )
)
