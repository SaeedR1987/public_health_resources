test_that("QualDataAnalysisPlanLog has long-form code columns and populates from data", {
  log <- suppressMessages(QualDataAnalysisPlanLog$new(allowed_codes = c("Quantity", "Quality")))
  expect_true(all(c("variable", "column_name", "variable_label", "value", "value_label",
                    "primary_code", "secondary_code", "tertiary_code") %in%
                    names(log$get(field = "..log_df"))))

  suppressMessages(log$populate_from_data(
    variable_map = list(q1 = "col_q1", q2 = "col_q2"),
    variable_label = list(q1 = "Question 1", q2 = "Question 2"),
    value_label = list(q1 = list(a = "Alpha", b = "Beta")),
    qual_dap_schema = data.frame(variable = "q1", primary_code = "Quantity",
                                 secondary_code = NA, tertiary_code = NA)
  ))
  df <- log$get(field = "..log_df")
  expect_equal(nrow(df), 3)
  expect_equal(df$primary_code[df$variable == "q1"], c("Quantity", "Quantity"))
  expect_true(is.na(df$primary_code[df$variable == "q2"]))
})

test_that("QualDataAnalysisPlanLog set_codes enforces allowed codes", {
  log <- suppressMessages(QualDataAnalysisPlanLog$new(allowed_codes = c("Quantity", "Quality")))
  suppressMessages(log$populate_from_data(
    variable_map = list(q1 = "c1"), variable_label = list(q1 = "Q1")
  ))
  suppressMessages(log$set_codes("q1", primary_code = "Quality"))
  expect_equal(log$get(field = "..log_df")$primary_code, "Quality")
  expect_error(suppressWarnings(suppressMessages(log$set_codes("q1", primary_code = "Nonsense"))))
})
