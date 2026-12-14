test_that("create_asr works correctly for canreg and canregs", {
  # Test with canreg object
  data <- canregs[[1]]
  expect_s3_class(data, "canreg")
  expect_s3_class(canregs, "canregs")
  # Test with optional population, variance, standard error, and CI columns
  asr1 <- create_asr(fbsws, year, sex, cancer)
  expect_s3_class(asr1, "asr")
  expect_contains(
    names(asr1),
    c(
      "regicode",
      "year",
      "sex",
      "cancer",
      "no_cases",
      "cr",
      "asr_cn2000",
      "asr_wld85",
      "rank"
    )
  )
  expect_equal(grep("pop", names(asr1), value = TRUE), character())
  expect_equal(grep("_var", names(asr1), value = TRUE), character())
  expect_equal(grep("_se", names(asr1), value = TRUE), character())
  expect_equal(grep("_lower", names(asr1), value = TRUE), character())
  expect_equal(grep("_upper", names(asr1), value = TRUE), character())
  expect_gt(nrow(asr1), 0)
  expect_setequal(asr1$sex, c("0", "1", "2"))
})

test_that("create_asr accepts added standard populations", {
  asr <- suppressWarnings(
    create_asr(canregs[[1]], year, sex, cancer, std = "eur2013")
  )

  expect_contains(names(asr), "asr_eur2013")
})

test_that("create_asr can include uncertainty and population columns", {
  asr <- create_asr(
    fbsws[[1]],
    year,
    sex,
    cancer,
    show_pop = TRUE,
    show_var = TRUE,
    show_se = TRUE,
    show_ci = TRUE
  )

  expect_s3_class(asr, "asr")
  expect_contains(
    names(asr),
    c(
      "pop",
      "cr_var",
      "cr_se",
      "cr_lower",
      "cr_upper",
      "asr_var_cn2000",
      "asr_se_cn2000",
      "asr_lower_cn2000",
      "asr_upper_cn2000"
    )
  )
  expect_gt(sum(asr$pop), 0)
  expect_equal(all(asr$cr_lower <= asr$cr_upper), TRUE)
  expect_equal(asr$cr_se, round(sqrt(asr$cr_var), 2))
  expect_equal(
    asr$asr_se_cn2000,
    round(sqrt(asr$asr_var_cn2000), 2)
  )
})

test_that("show_se does not change show_var output", {
  with_se <- create_asr(fbsws[[1]], year, show_se = TRUE)
  with_var <- create_asr(fbsws[[1]], year, show_var = TRUE)

  expect_contains(names(with_se), c("cr_se", "asr_se_cn2000", "asr_se_wld85"))
  expect_equal(grep("_var", names(with_se), value = TRUE), character())
  expect_contains(
    names(with_var),
    c("cr_var", "asr_var_cn2000", "asr_var_wld85")
  )
  expect_equal(grep("_se", names(with_var), value = TRUE), character())
})

test_that("show_var uses the displayed rate scale", {
  result <- create_asr(
    fbsws[[1]],
    year,
    sex,
    cancer,
    std = "wld85",
    show_var = TRUE
  ) |>
    dplyr::filter(year == "2021", sex == "1", cancer == "103")
  cases <- fbsws[[1]]$fbswicd |>
    dplyr::filter(year == "2021", sex == "1", cancer == "103") |>
    dplyr::arrange(agegrp)
  population <- fbsws[[1]]$pop |>
    dplyr::filter(year == "2021", sex == "1") |>
    dplyr::arrange(agegrp)
  model <- ageadjust(
    cases$fbs,
    population$rks,
    stdpop = get_stdpop("wld85")
  )

  expect_equal(result$cr_var, model$cr_var * 100000^2)
  expect_equal(result$asr_var_wld85, model$asr_var * 100000^2)
})

test_that("create_asr retains counts with incomplete age-group population", {
  input <- small_fbsws[[1]]
  extra <- input$fbswicd
  extra$year <- "2022"
  input$fbswicd <- dplyr::bind_rows(input$fbswicd, extra)
  extra_pop <- input$pop
  extra_pop$year <- "2022"
  input$pop <- dplyr::bind_rows(input$pop, extra_pop)
  expected <- create_asr(input, year, sex, cancer)
  affected_year <- as.character(input$pop$year[[1]])
  input$pop$rks[[1]] <- NA_real_
  warnings <- character()
  result <- withCallingHandlers(
    create_asr(
      input,
      year,
      sex,
      cancer,
      show_pop = TRUE,
      show_var = TRUE,
      show_se = TRUE,
      show_ci = TRUE
    ),
    warning = function(warning) {
      warnings <<- c(warnings, conditionMessage(warning))
      invokeRestart("muffleWarning")
    }
  )
  expect_match(paste(warnings, collapse = " "), affected_year, fixed = TRUE)
  expect_equal(result$no_cases, expected$no_cases)
  rates <- grep("^(cr|asr|truncr|cumur|pop)", names(result), value = TRUE)
  bad <- result$year == affected_year
  expect_equal(all(is.na(as.matrix(result[bad, rates]))), TRUE)
  expect_equal(result$cr[!bad], expected$cr[!bad])
  expect_equal(result$asr_cn2000[!bad], expected$asr_cn2000[!bad])
  pooled <- suppressWarnings(create_asr(input, sex, cancer))
  expect_equal(all(is.na(pooled$cr)), TRUE)
  expect_equal(sum(pooled$no_cases), sum(expected$no_cases))

  input$pop <- input$pop[-1, ]
  result <- suppressWarnings(create_asr(input, year, sex, cancer))
  expect_equal(result$no_cases, expected$no_cases)
  expect_equal(all(is.na(result$cr[result$year == affected_year])), TRUE)
  batch <- structure(list(input), class = c("fbswicds", "list"))
  expect_equal(
    suppressWarnings(create_asr(batch, year, sex, cancer, collapse = FALSE))[[
      1
    ]],
    result
  )
})

test_that("create_asr counts raw registries with absent population age rows", {
  input <- canregs[[1]]
  expected <- create_asr(input, year, sex, cancer)
  input$POP <- input$POP[-3, ]
  result <- suppressWarnings(create_asr(input, year, sex, cancer))
  expect_equal(result$no_cases, expected$no_cases)
  expect_equal(all(is.na(result$cr)), TRUE)
  expect_equal(all(is.na(result$asr_cn2000)), TRUE)
  input <- canregs[[1]]
  input$POP$rks[[3]] <- 0
  result <- suppressWarnings(create_asr(input, year, sex, cancer))
  expect_equal(result$no_cases, expected$no_cases)
  expect_equal(all(is.na(result$cr)), TRUE)
  input <- canregs[[1]]
  input$POP <- input$POP[as.character(input$POP$sex) == "1", ]
  result <- suppressWarnings(create_asr(input, year, sex, cancer))
  expect_equal(result$no_cases, expected$no_cases)
  expect_equal(all(is.na(result$cr)), TRUE)
  input <- fbsws[[1]]
  input$pop <- complete_overall_sex(input$pop, "rks", "population")
  input$pop$rks[which(input$pop$sex == "1")[[1]]] <- NA_real_
  result <- suppressWarnings(create_asr(input, year, sex, cancer))
  expect_equal(all(is.na(result$cr)), TRUE)
})

test_that("create_asr excludes years without population before grouping", {
  input <- small_fbsws[[1]]
  missing_year <- "1900"
  extra <- input$fbswicd
  extra$year <- missing_year
  input$fbswicd <- dplyr::bind_rows(input$fbswicd, extra)
  expected <- input
  expected$fbswicd <- expected$fbswicd[
    as.character(expected$fbswicd$year) != missing_year,
  ]
  warnings <- character()
  result <- withCallingHandlers(
    create_asr(input, year, sex, cancer, drop_missing_pop = TRUE),
    warning = function(warning) {
      warnings <<- c(warnings, conditionMessage(warning))
      invokeRestart("muffleWarning")
    }
  )
  expect_equal(result, create_asr(expected, year, sex, cancer))
  expect_match(warnings, missing_year, fixed = TRUE)
  expect_match(warnings, input$regicode, fixed = TRUE)
  expect_equal(
    suppressWarnings(create_asr(input, sex, cancer, drop_missing_pop = TRUE)),
    create_asr(expected, sex, cancer)
  )
  batch <- structure(list(input), class = c("fbswicds", "list"))
  expect_equal(
    suppressWarnings(create_asr(
      batch,
      year,
      sex,
      cancer,
      collapse = FALSE,
      drop_missing_pop = TRUE
    ))[[
      1
    ]],
    result
  )
  input$pop <- input$pop[0, ]
  error <- tryCatch(
    suppressWarnings(create_asr(input, year, drop_missing_pop = TRUE)),
    error = identity
  )
  expect_s3_class(error, "canregtools_asr_population_error")
  expect_match(conditionMessage(error), "no summary years covered")
})

test_that("create_asr reports empty summaries and continues batch calculation", {
  input <- small_fbsws
  empty_registry <- names(input)[[1]]
  input[[1]]$fbswicd <- input[[1]]$fbswicd[0, , drop = FALSE]

  error <- tryCatch(create_asr(input[[1]], year), error = identity)
  expect_s3_class(error, "canregtools_asr_empty_error")
  expect_match(conditionMessage(error), empty_registry, fixed = TRUE)

  warnings <- character()
  result <- withCallingHandlers(
    create_asr(input, year, collapse = FALSE),
    warning = function(warning) {
      warnings <<- c(warnings, conditionMessage(warning))
      invokeRestart("muffleWarning")
    }
  )
  expect_s3_class(result, "asrs")
  expect_equal(names(result), names(input)[-1])
  expect_match(paste(warnings, collapse = " "), empty_registry, fixed = TRUE)
  expect_equal(result[[1]], create_asr(input[[2]], year))
  expect_s3_class(suppressWarnings(create_asr(input, year)), "asr")

  input <- input[1]
  class(input) <- c("fbswicds", "list")
  error <- tryCatch(
    suppressWarnings(create_asr(input, year)),
    error = identity
  )
  expect_match(conditionMessage(error), "No registry has summary strata")
})

test_that("create_asr supports five-year age groups with 0-4 combined", {
  age_breaks <- seq(0, 85, by = 5)
  fbsw <- count_canreg(canregs[[1]], age_breaks = age_breaks)
  asr <- create_asr(fbsw, year, sex, cancer, std = "wld85", show_pop = TRUE)

  expect_equal(nlevels(fbsw$fbswicd$agegrp), 18L)
  expect_equal(nlevels(fbsw$pop$agegrp), 18L)

  observed <- asr |>
    dplyr::filter(year == "2021", sex == "1", cancer == "103")
  age_data <- fbsw$fbswicd |>
    dplyr::filter(year == "2021", sex == "1", cancer == "103") |>
    dplyr::arrange(agegrp)
  age_pop <- fbsw$pop |>
    dplyr::filter(year == "2021", sex == "1") |>
    dplyr::arrange(agegrp)
  expected <- ageadjust(
    age_data$fbs,
    age_pop$rks,
    stdpop = get_stdpop("wld85", sep_zero = FALSE)
  )

  expect_equal(observed$pop, sum(age_pop$rks))
  expect_equal(observed$asr_wld85, round(expected$asr, 2))
  expect_equal(
    observed$truncr_wld85,
    truncrate(
      age_data$fbs,
      age_pop$rks,
      stdpop = get_stdpop("wld85", sep_zero = FALSE),
      sep_zero = FALSE,
      mp = 100000,
      decimal = 2
    )
  )
  below_75 <- age_breaks < 75
  rates <- age_data$fbs[below_75] / age_pop$rks[below_75]
  expect_equal(observed$cumur, round(sum(5 * rates) * 100, 2))
})

test_that("cumur includes ages 70-74 and excludes ages 75-79", {
  for (age_breaks in list(c(0, 1, seq(5, 85, 5)), seq(0, 85, 5))) {
    population <- data.frame(
      year = "2021",
      sex = "0",
      agegrp = factor(age_breaks, levels = age_breaks),
      rks = 1000
    )
    counts <- population[age_breaks %in% c(70, 75), c("year", "sex", "agegrp")]
    counts$cancer <- c("101", "103")
    counts$fbs <- 1
    counts$sws <- 2
    input <- as_fbswicd(counts, population, regicode = "TEST")

    expect_equal(create_asr(input, cancer, event = "fbs")$cumur, c(0.5, 0))
    expect_equal(create_asr(input, cancer, event = "sws")$cumur, c(1, 0))
  }
})

test_that("create_asr uses exact standard-population regrouping", {
  breaks <- c(0, 1, seq(10, 80, by = 10), 85)
  fbsw <- count_canreg(canregs[[1]], age_breaks = breaks)
  asr <- suppressWarnings(
    create_asr(
      canregs[[1]],
      year,
      sex,
      cancer,
      std = "wld85",
      age_breaks = breaks
    )
  )
  observed <- asr |>
    dplyr::filter(year == "2021", sex == "1", cancer == "103")
  age_data <- fbsw$fbswicd |>
    dplyr::filter(year == "2021", sex == "1", cancer == "103") |>
    dplyr::arrange(agegrp)
  age_pop <- fbsw$pop |>
    dplyr::filter(year == "2021", sex == "1") |>
    dplyr::arrange(agegrp)
  expected <- ageadjust(
    age_data$fbs,
    age_pop$rks,
    stdpop = get_stdpop("wld85", age_breaks = breaks)
  )

  expect_equal(observed$asr_wld85, round(expected$asr, 2))
  expect_equal(is.na(observed$truncr_wld85), TRUE)
  expect_equal(is.na(observed$cumur), TRUE)
})

test_that("drop_missing_pop keeps entirely absent population years by default", {
  input <- small_fbsws[[1]]
  baseline <- create_asr(input, year, sex, cancer)
  extra <- input$fbswicd
  extra$year <- "1900"
  input$fbswicd <- dplyr::bind_rows(input$fbswicd, extra)
  result <- suppressWarnings(create_asr(input, year, sex, cancer))
  missing <- result[result$year == "1900", ]
  expect_equal(missing$no_cases, baseline$no_cases)
  rates <- grep("^(cr|asr|truncr|cumur)", names(missing), value = TRUE)
  expect_equal(all(is.na(as.matrix(missing[rates]))), TRUE)
  expect_equal(
    lapply(result[result$year != "1900", ], identity),
    lapply(baseline, identity)
  )
  expect_equal(
    suppressWarnings(create_asr(
      input,
      year,
      sex,
      cancer,
      drop_missing_pop = FALSE
    )),
    result
  )
  expect_equal(all(is.na(suppressWarnings(create_asr(input, cancer))$cr)), TRUE)
  batch <- structure(list(input), class = c("fbswicds", "list"))
  expect_equal(
    suppressWarnings(create_asr(batch, year, sex, cancer, collapse = FALSE))[[
      1
    ]],
    result
  )
  input$pop <- input$pop[0, ]
  result <- suppressWarnings(create_asr(input, year, sex, cancer))
  expect_equal(all(is.na(result$cr)), TRUE)
  expect_equal(nrow(result), nrow(baseline) * 2L)
})

test_that("drop_missing_pop is forwarded through raw registry entry points", {
  input <- canregs[[1]]
  baseline <- create_asr(input, year, sex, cancer)
  input$POP <- input$POP[0, ]
  kept <- suppressWarnings(create_asr(
    input,
    year,
    sex,
    cancer,
    drop_missing_pop = FALSE
  ))
  expect_equal(kept$no_cases, baseline$no_cases)
  expect_equal(all(is.na(kept$cr)), TRUE)
  batch <- structure(list(input), class = c("canregs", "list"))
  expect_equal(
    suppressWarnings(create_asr(
      batch,
      year,
      sex,
      cancer,
      drop_missing_pop = FALSE,
      collapse = FALSE
    ))[[1]],
    kept
  )
  error <- tryCatch(
    suppressWarnings(create_asr(batch, year, drop_missing_pop = TRUE)),
    error = identity
  )
  expect_match(conditionMessage(error), "No registry has summary strata")
})
