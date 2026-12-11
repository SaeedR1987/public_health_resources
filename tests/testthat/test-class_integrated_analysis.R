make_ia_inputs <- function() {
  fw <- suppressMessages(ANAFramework$new())
  kii <- suppressWarnings(suppressMessages(QualDataAnalytics$new(
    data = data.frame(
      uuid = paste0("k", 1:3),
      fsl_food_types = c("cereals", "cereals pulses", NA),
      ki_role = c("teacher", "other", "teacher"),
      stringsAsFactors = FALSE
    ),
    framework = fw,
    dataset_name = "kii",
    variable_map = list(fsl_food_types = "fsl_food_types", ki_role = "ki_role"),
    variable_label = list(fsl_food_types = "Food types", ki_role = "Role"),
    value_label = list(
      fsl_food_types = list(cereals = "Cereals", pulses = "Pulses"),
      ki_role = list(teacher = "Teacher", other = "Other")
    )
  )))
  kii$set_codes("ki_role", primary_code = "Diversity")
  obs <- suppressWarnings(suppressMessages(QualDataAnalytics$new(
    data = data.frame(
      uuid = c("o1", "o2"),
      water_source_observed = c("dirty pond", "tap"),
      stringsAsFactors = FALSE
    ),
    framework = fw,
    dataset_name = "obs",
    variable_map = list(water_source_observed = "water_source_observed"),
    variable_label = list(water_source_observed = "Water source")
  )))
  MockDA <- R6::R6Class(
    "MockDA",
    inherit = DataAnalytics,
    public = list(initialize = function(res) private$..analysis_results <- res)
  )
  da <- MockDA$new(list(
    survey_design = tibble::tibble(
      indicator_name = c("Household Hunger Scale (HHS)", "Crude death rate"),
      point.estimate = c(1.234, 0.5),
      group_name = NA_character_,
      indicator_unit = c(NA, "per 10,000/day")
    ),
    base = NULL
  ))
  list(kii = kii, obs = obs, da = da,
       protocol = suppressMessages(Protocol$new(framework_type = "ana")))
}

make_ia <- function() {
  x <- make_ia_inputs()
  suppressWarnings(suppressMessages(IntegratedAnalysis$new(
    analytics = list(x$kii, x$obs, x$da),
    protocol = x$protocol
  )))
}

test_that("IntegratedAnalysis validates its inputs", {
  expect_error(suppressMessages(IntegratedAnalysis$new(datasets = list(1))))
  expect_error(suppressMessages(IntegratedAnalysis$new(analytics = list("x"))))
  expect_error(suppressMessages(IntegratedAnalysis$new(protocol = "x")))
})

test_that("qualitative table has two rows per sub-pillar and one column per record", {
  q <- make_ia()$get(field = "..qualitative_analysis_table")
  expect_equal(
    names(q),
    c("Pillar", "SubPillar", "Code", "kii_1", "kii_2", "kii_3", "obs_1", "obs_2", "Summary")
  )
  expect_true(all(table(paste(q$Pillar, q$SubPillar)) == 2))
  expect_true(all(is.na(q$Code)))
  # Ambiguous "Quantity" is resolved per question to the matching pillar
  expect_true(all(c("FoodConsumption", "WaterConsumption") %in% q$Pillar[q$SubPillar == "Quantity"]))
})

test_that("qualitative table fills responses in the first row, joined by semicolons", {
  q <- make_ia()$get(field = "..qualitative_analysis_table")
  div <- q[q$Pillar == "FoodConsumption" & q$SubPillar == "Diversity", ]
  expect_equal(div$kii_1[1], "Cereals; Teacher")
  expect_equal(div$kii_2[1], "Cereals, Pulses; Other")
  expect_equal(div$kii_3[1], "Teacher")
  expect_true(all(is.na(unlist(div[2, c("kii_1", "kii_2", "kii_3", "obs_1", "obs_2")]))))
  wq <- q[q$Pillar == "WaterConsumption" & q$SubPillar == "Quantity", ]
  expect_equal(wq$obs_1[1], "dirty pond")
  expect_true(is.na(wq$kii_1[1]))
})

test_that("integrated table maps quant indicators and qualitative summaries", {
  ia <- make_ia()
  ia$set_qualitative_cell("Quantity", "Summary", "Food quantity low", row = 1, pillar = "FoodConsumption")
  expect_error(ia$set_qualitative_cell("Quantity", "Summary", "x"))
  ia$build_integrated_table()
  it <- ia$get(field = "..integrated_table")
  expect_equal(
    names(it),
    c("Pillar", "SubPillar", "Indicator", "Value", "Quant_Severity",
      "Qual_Summary", "Qual_Severity", "Summary", "Overall_Severity")
  )
  expect_equal(anyDuplicated(paste(it$Pillar, it$SubPillar)), 0)
  mort <- it[it$SubPillar == "Mortality", ]
  expect_equal(mort$Indicator, "Crude death rate")
  expect_equal(mort$Value, "0.5 per 10,000/day")
  fq <- it[it$Pillar == "FoodConsumption" & it$SubPillar == "Quantity", ]
  expect_equal(fq$Qual_Summary, "Food quantity low")
  expect_true(all(is.na(it$Summary)))
  expect_equal(levels(it$Overall_Severity), c("Low", "Moderate", "Acute", "Very Acute"))
})

test_that("severity cells are validated and kept on rebuild", {
  ia <- make_ia()
  ia$build_integrated_table()
  ia$set_integrated_cell("Mortality", "Quant_Severity", "Acute")
  expect_error(ia$set_integrated_cell("Mortality", "Quant_Severity", "Bad"))
  expect_error(ia$set_integrated_cell("Mortality", "Indicator", "x"))
  ia$build_integrated_table()
  it <- ia$get(field = "..integrated_table")
  expect_equal(as.character(it$Quant_Severity[it$SubPillar == "Mortality"]), "Acute")

  path <- tempfile(fileext = ".xlsx")
  ia$export_tables(path)
  expect_equal(openxlsx::getSheetNames(path), c("qualitative_analysis", "integrated_analysis"))
})

test_that("qualitative table rows can be added and removed per sub-pillar", {
  ia <- make_ia()
  n0 <- nrow(ia$get(field = "..qualitative_analysis_table"))
  ia$add_qual_table_row("Diversity")
  q <- ia$get(field = "..qualitative_analysis_table")
  expect_equal(nrow(q), n0 + 1)
  div_rows <- which(q$SubPillar == "Diversity")
  expect_equal(diff(div_rows), c(1, 1))
  new_row <- q[max(div_rows), ]
  expect_equal(new_row$Pillar, "FoodConsumption")
  expect_true(all(is.na(unlist(new_row[setdiff(names(q), c("Pillar", "SubPillar"))]))))
  expect_equal(q$SubPillar[max(div_rows) + 1], "Quantity")

  expect_error(ia$add_qual_table_row("Quantity"))
  ia$add_qual_table_row("Quantity", pillar = "WaterConsumption")

  # Added rows and their entries survive a rebuild
  ia$set_qualitative_cell("Diversity", "kii_1", "extra coding", row = 3)
  ia$build_qualitative_table()
  q <- ia$get(field = "..qualitative_analysis_table")
  expect_equal(nrow(q), n0 + 2)
  expect_equal(q$kii_1[q$SubPillar == "Diversity"][3], "extra coding")

  ia$remove_qual_table_row("Diversity")
  ia$remove_qual_table_row("Diversity")
  expect_equal(sum(ia$get(field = "..qualitative_analysis_table")$SubPillar == "Diversity"), 1)
  expect_error(ia$remove_qual_table_row("Diversity"), "top row")
  q <- ia$get(field = "..qualitative_analysis_table")
  expect_equal(q$kii_1[q$SubPillar == "Diversity"], "Cereals; Teacher")
  expect_error(ia$add_qual_table_row("Not a sub-pillar"))
})

test_that("integrated table rows can be added and removed per sub-pillar", {
  ia <- make_ia()
  expect_error(ia$add_integrated_table_row("Mortality"))
  ia$build_integrated_table()
  n0 <- nrow(ia$get(field = "..integrated_table"))
  ia$add_integrated_table_row("Mortality")
  it <- ia$get(field = "..integrated_table")
  expect_equal(nrow(it), n0 + 1)
  rows <- which(it$SubPillar == "Mortality")
  expect_equal(diff(rows), 1)
  expect_true(is.na(it$Indicator[rows[2]]))
  expect_s3_class(it$Quant_Severity, "factor")

  ia$set_integrated_cell("Mortality", "Quant_Severity", "Low", row = 2)
  ia$build_integrated_table()
  it <- ia$get(field = "..integrated_table")
  sev <- as.character(it$Quant_Severity[it$SubPillar == "Mortality"])
  expect_equal(sev, c(NA, "Low"))

  ia$remove_integrated_table_row("Mortality")
  expect_equal(nrow(ia$get(field = "..integrated_table")), n0)
  expect_error(ia$remove_integrated_table_row("Mortality"), "top row")
  it <- ia$get(field = "..integrated_table")
  expect_equal(it$Indicator[it$SubPillar == "Mortality"], "Crude death rate")
})
