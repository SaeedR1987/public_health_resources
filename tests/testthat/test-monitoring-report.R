test_that("generate_monitoring_report stores overall, enumerator and cluster tables", {
  data <- tibble::tibble(
    uuid = paste0("hh", 1:6),
    enum = c("a", "a", "b", "b", "b", "a"),
    day = as.Date("2025-01-01") + c(0, 0, 1, 1, 2, 2),
    site_name = c("s1", "s1", "s2", "s2", "s2", "s1"),
    strat = c("x", "y", "x", "y", "x", "y"),
    agree = c("yes", "yes", "no", "yes", "yes", "yes"),
    mins = c(30, 40, 50, 20, NA, 60),
    size = c(4, 5, 6, 3, 7, 5),
    flag_short = c(TRUE, FALSE, TRUE, FALSE, FALSE, FALSE)
  )
  household <- suppressMessages(HouseholdData$new(data = data))
  household$set("..standardized_data", data)
  household$set("..variable_map", list(
    enum_id = "enum", date_survey = "day", stratum = "strat", site = "site_name",
    consent = "agree", interview_time = "mins", hh_size = "size"
  ))
  household$set("..value_map", list(consent = list(yes = "yes", no = "no")))

  analytics <- suppressMessages(
    household$generate_data_analytics(stage = "standardized", type = "general")
  )
  analytics$generate_monitoring_report(stage = "standardized")
  mon <- analytics$tables$monitoring

  expect_named(mon, c("overall", "enum_id", "cluster"))
  for (role in names(mon)) {
    expect_named(mon[[role]], c("summary", "summary_by_date", "summary_by_strata", "flags"))
    expect_true(all(vapply(mon[[role]], inherits, logical(1), "flextable")))
  }

  summary_df <- mon$overall$summary$body$dataset
  expect_equal(summary_df$Value[summary_df$Indicator == "Interviews completed"], "6")
  expect_equal(summary_df$Value[summary_df$Indicator == "Non-response rate (%)"], "16.7")
  expect_equal(summary_df$Value[summary_df$Indicator == "Maximum interview time (mins)"], "60")

  by_enum <- mon$enum_id$summary$body$dataset
  expect_equal(by_enum$Enumerator, c("a", "b"))
  expect_false("Enumerators" %in% names(by_enum))
  expect_equal(names(mon$cluster$summary$body$dataset)[1], "Site")

  fl <- mon$overall$flags$body$dataset
  expect_equal(fl$`Number flagged`, 2L)
  expect_equal(fl$`Percent flagged (%)`, 33.3)
  fe <- mon$enum_id$flags$body$dataset
  expect_equal(names(fe)[1:2], c("Enumerator", "Flag"))
  expect_equal(fe$`Number flagged`, c(1L, 1L))
})

test_that("generate_monitoring_report skips tables for unmapped variables", {
  data <- tibble::tibble(uuid = paste0("hh", 1:3))
  household <- suppressMessages(HouseholdData$new(data = data))
  household$set("..standardized_data", data)
  analytics <- suppressMessages(
    household$generate_data_analytics(stage = "standardized", type = "general")
  )
  analytics$generate_monitoring_report()
  expect_named(analytics$tables$monitoring, "overall")
  expect_named(analytics$tables$monitoring$overall, "summary")
})
