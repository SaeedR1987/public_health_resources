library(testthat)

test_that("Document initializes with inherited metadata and a document registry", {
  document <- suppressMessages(Document$new())

  suppressWarnings(suppressMessages({
    expect_s3_class(document$metadata$created_datetime, "POSIXct")
    expect_s3_class(document$metadata$modified_datetime, "POSIXct")
    expect_setequal(
      names(document$.__enclos_env__$private$..document_registry()),
      c("word", "powerpoint")
    )
  }))
})

test_that("Protocol and Report extend the Document registry", {
  protocol <- suppressWarnings(suppressMessages(Protocol$new()))
  report <- suppressWarnings(suppressMessages(Report$new()))

  suppressWarnings(suppressMessages({
    expect_true("tor" %in% names(protocol$.__enclos_env__$private$..document_registry()))
    expect_true("report" %in% names(report$.__enclos_env__$private$..document_registry()))
  }))
})

test_that("Document registry entries define template, package and format", {
  document <- suppressMessages(Document$new())
  protocol <- suppressWarnings(suppressMessages(Protocol$new()))
  report <- suppressWarnings(suppressMessages(Report$new()))

  suppressWarnings(suppressMessages({
    for (obj in list(document, protocol, report)) {
      registry <- obj$.__enclos_env__$private$..document_registry()
      for (entry in registry) {
        expect_setequal(names(entry), c("template", "package", "format"))
      }
    }
  }))
})

test_that("Document resolves templates from the registry package", {
  document <- suppressMessages(Document$new())
  resolve <- document$.__enclos_env__$private$..resolve_template_path

  suppressWarnings(suppressMessages({
    expect_true(file.exists(resolve("quarto_doc_template.qmd", package = "phr")))
  }))
})

test_that("Document exposes R version through active binding and quarto params", {
  document <- suppressMessages(Document$new())
  params <- suppressWarnings(suppressMessages(document$get_quarto_params()))

  suppressWarnings(suppressMessages({
    expect_type(document$.r_version, "character")
    expect_true(nzchar(document$.r_version))
    expect_type(params, "list")
    expect_false(is.null(names(params)))
    expect_true("r_version" %in% names(params))
    expect_identical(params$r_version, document$.r_version)
  }))
})

test_that("Document validates missing Quarto template files", {
  document <- suppressMessages(Document$new())
  missing_doc_template <- file.path(
    "tests",
    "testthat",
    "missing-quarto-doc-template.qmd"
  )

  suppressWarnings(suppressMessages({
    expect_error(
      document$generate_quarto_doc(type = "word", template_file = missing_doc_template)
    )
    expect_error(
      document$generate_quarto_doc(type = "powerpoint", template_file = missing_doc_template)
    )
    expect_error(document$generate_quarto_doc(type = "not_a_type"))
  }))
})

test_that("Document .r_version active binding is read-only", {
  document <- suppressMessages(Document$new())
  current_version <- suppressWarnings(suppressMessages(document$.r_version))
  write_attempt <- suppressWarnings(suppressMessages(
    withVisible(document$.r_version <- "override")
  ))

  suppressWarnings(suppressMessages({
    expect_identical(document$.r_version, current_version)
  }))
})
