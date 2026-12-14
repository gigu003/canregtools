test_that("rate calculators preserve counts and propagate incomplete years", {
  input <- small_fbsws[[1]]
  baseline_age <- create_age_rate(input, year, sex, cancer)
  baseline_quality <- create_quality(input, year, sex, cancer)
  original <- input
  input$pop$rks[[1]] <- NA_real_
  asr <- suppressWarnings(create_asr(input, year, sex, cancer))
  age <- suppressWarnings(create_age_rate(input, year, sex, cancer))
  quality <- suppressWarnings(create_quality(input, year, sex, cancer))
  expect_equal(all(is.na(asr$cr)), TRUE)
  expect_equal(all(is.na(age$rate)), TRUE)
  expect_equal(all(is.na(quality$inci)), TRUE)
  expect_equal(all(is.na(quality$mort)), TRUE)
  expect_equal(all(is.na(quality$rks)), TRUE)
  expect_equal(age$cases, baseline_age$cases)
  for (column in c("fbs", "sws", "mi", "mv", "dco")) {
    expect_equal(quality[[column]], baseline_quality[[column]])
  }
  input$pop$rks[[1]] <- original$pop$rks[[1]]
  expect_identical(input, original)
})

test_that("quality and age-specific rates check coverage before pooling years", {
  input <- small_fbsws[[1]]
  extra <- input$fbswicd
  extra$year <- "2022"
  extra_pop <- input$pop
  extra_pop$year <- "2022"
  input$fbswicd <- dplyr::bind_rows(input$fbswicd, extra)
  input$pop <- dplyr::bind_rows(input$pop, extra_pop)
  input$pop <- input$pop[-1, ]
  age <- suppressWarnings(create_age_rate(input, sex, cancer, format = "wide"))
  quality <- suppressWarnings(create_quality(input, sex, cancer))
  expect_equal(all(is.na(age$r0)), TRUE)
  expect_equal(all(is.na(quality$inci)), TRUE)
  valid <- suppressWarnings(create_age_rate(input, year, sex, cancer))
  expect_equal(any(is.finite(valid$rate[valid$year == "2022"])), TRUE)
  expect_equal(all(is.na(valid$rate[valid$year == "2021"])), TRUE)
})

test_that("population totals and merges retain missing denominators", {
  raw <- canregs[[1]]
  raw$POP$rks[[1]] <- NA_real_
  expect_equal(all(is.na(get_pop(raw, sum_by = "year")$rks)), TRUE)
  other <- canregs[[1]]
  other$regicode <- "OTHER"
  batch <- structure(
    list(a = raw, b = other),
    class = c("canregs", "list")
  )
  merged <- cr_merge(batch)
  expect_equal(sum(is.na(merged$POP$rks)), 1L)
  input <- small_fbsws[[1]]
  input$pop$rks[[1]] <- NA_real_
  batch <- structure(
    list(a = input, b = small_fbsws[[1]]),
    class = c("fbswicds", "list")
  )
  merged <- cr_merge(batch)
  expect_equal(sum(is.na(merged$pop$rks)), 1L)
  expect_equal(all(is.na(get_pop(merged, sum_by = "year")$rks)), TRUE)
})

test_that("quality supports the same missing population year policy", {
  input <- small_fbsws[[1]]
  baseline <- create_quality(input, year, sex, cancer)
  extra <- input$fbswicd
  extra$year <- "1900"
  input$fbswicd <- dplyr::bind_rows(input$fbswicd, extra)
  dropped <- suppressWarnings(create_quality(
    input,
    year,
    sex,
    cancer,
    drop_missing_pop = TRUE
  ))
  expect_equal(dropped, baseline)
  kept <- suppressWarnings(create_quality(input, year, sex, cancer))
  missing <- kept[kept$year == "1900", ]
  expect_equal(missing$fbs, baseline$fbs)
  expect_equal(all(is.na(missing$inci)), TRUE)
  input$pop <- input$pop[0, ]
  expect_equal(
    nrow(suppressWarnings(create_quality(
      input,
      year,
      sex,
      drop_missing_pop = TRUE
    ))),
    0L
  )
})

test_that("ASR event metadata survives batching and merging", {
  incidence <- create_asr(
    small_fbsws,
    year,
    sex,
    cancer,
    show_se = TRUE,
    collapse = FALSE
  )
  mortality <- create_asr(
    small_fbsws,
    year,
    sex,
    cancer,
    event = "sws",
    collapse = FALSE
  )
  expect_identical(attr(incidence, "event"), "fbs")
  expect_identical(attr(cr_merge(incidence), "event"), "fbs")
  selected <- cr_select(incidence, index = 1)
  expect_named(cr_test(selected, reference = cr_merge(selected)), "inci")
  filtered <- cr_filter(selected, year == "2021")
  expect_named(cr_test(filtered, reference = cr_merge(filtered)), "inci")
  expect_identical(attr(cr_merge(mortality), "event"), "sws")
  mixed <- structure(
    list(incidence[[1]], mortality[[1]]),
    class = c("asrs", "list")
  )
  error <- tryCatch(cr_merge(mixed), error = identity)
  expect_match(
    conditionMessage(error),
    "Cannot merge incidence and mortality",
    fixed = TRUE
  )
})

test_that("cr_test compares separate incidence and mortality inputs", {
  target <- structure(
    data.frame(
      regicode = "A",
      year = "2021",
      sex = "1",
      cancer = "101",
      asr_wld85 = 100,
      asr_se_wld85 = 5
    ),
    class = c("asr", "data.frame")
  )
  mortality <- target
  mortality$asr_wld85 <- 50
  attr(target, "event") <- "fbs"
  attr(mortality, "event") <- "sws"
  reference <- data.frame(
    year = "2021",
    sex = "1",
    cancer = "101",
    asr_wld85 = 80,
    asr_se_wld85 = 3
  )
  result <- cr_test(
    list(inci = target, mort = mortality),
    reference = reference
  )
  expect_named(result, c("inci", "mort"))
  expect_equal(
    result$inci,
    compare_rate(target, event = "inci", reference = reference)
  )
  expect_equal(
    result$mort,
    compare_rate(mortality, event = "mort", reference = reference)
  )
  expect_named(cr_test(target, reference = reference), "inci")
  error <- tryCatch(
    cr_test(target, test = "mort", reference = reference),
    error = identity
  )
  expect_match(
    conditionMessage(error),
    "conflicts with the ASR event",
    fixed = TRUE
  )
})

test_that("population merges expose absent age rows and contributing years", {
  input <- small_fbsws[[1]]
  input$pop <- input$pop[-1, ]
  batch <- structure(
    list(a = input, b = small_fbsws[[1]]),
    class = c("fbswicds", "list")
  )
  merged <- cr_merge(batch)
  expect_equal(sum(is.na(merged$pop$rks)), 1L)
  expect_equal(
    all(is.na(suppressWarnings(create_asr(merged, year, sex))$cr)),
    TRUE
  )

  raw <- canregs[[1]]
  raw$POP <- raw$POP[-3, ]
  other <- canregs[[1]]
  other$regicode <- "OTHER"
  batch <- structure(
    list(a = raw, b = other),
    class = c("canregs", "list")
  )
  merged <- cr_merge(batch)
  expect_equal(nrow(merged$POP), nrow(raw$POP) + nrow(canregs[[1]]$POP))

  input <- small_fbsws[[1]]
  input$pop <- input$pop[0, ]
  batch <- structure(
    list(a = input, b = small_fbsws[[1]]),
    class = c("fbswicds", "list")
  )
  merged <- cr_merge(batch)
  expect_equal(all(is.na(merged$pop$rks)), TRUE)
})

test_that("unobserved years do not enter pooled denominators", {
  input <- small_fbsws[[1]]
  baseline <- create_asr(input, sex, cancer)
  extra <- input$pop
  extra$year <- "1900"
  extra$rks <- NA_real_
  input$pop <- dplyr::bind_rows(input$pop, extra)
  expect_equal(create_asr(input, sex, cancer), baseline)
})

test_that("registry summaries retain unknown population totals", {
  input <- canregs[[1]]
  input$POP$rks[[1]] <- NA_real_
  result <- suppressMessages(summary(input))
  expect_equal(is.na(result$rks), TRUE)
  expect_equal(is.na(result$inci), TRUE)
  expect_equal(result$fbs, nrow(cr_clean(input$FBcases)))
})

test_that("years absent from all sources stay absent after population merge", {
  input <- small_fbsws[[1]]
  input$pop <- input$pop[0, ]
  batch <- structure(list(a = input, b = input), class = c("fbswicds", "list"))
  merged <- cr_merge(batch)
  expect_equal(nrow(merged$pop), 0L)
})

test_that("source date parsing is shared and tolerates malformed records", {
  dates <- c("unknown", "2021-01-01", "2022/01/01", NA_character_)
  result <- component_years(data.frame(inciden = dates), "FBcases")
  expect_equal(result, c(NA_character_, "2021", "2022", NA_character_))
  expect_equal(component_years(data.frame(year = 2021L), "fbswicd"), "2021")
})

test_that("population extraction completes age schedules before demographic sums", {
  raw <- canregs[[1]]
  raw$POP <- raw$POP[-3, ]
  expect_equal(all(is.na(get_pop(raw, sum_by = "year")$rks)), TRUE)
  input <- small_fbsws[[1]]
  input$pop <- input$pop[-1, ]
  expect_equal(all(is.na(get_pop(input, sum_by = "year")$rks)), TRUE)
})

test_that("population totals count supplied overall-sex rows once", {
  input <- small_fbsws[[1]]
  expected <- get_pop(input, sum_by = "year")
  input$pop <- complete_overall_sex(input$pop, "rks", "population")
  expect_equal(get_pop(input, sum_by = "year"), expected)
})

test_that("quality life tables use the declared age boundaries", {
  breaks <- c(0, 15, 45, 65, 85)
  input <- count_canreg(canregs[[1]], age_breaks = breaks)
  input$pop$death <- round(input$pop$rks * 0.01)
  population <- pre_deal_pop(input, year, sex)
  population <- population[population$sex == "0", ]
  expected <- lt(
    death = population$death,
    pop = population$rks,
    sage = breaks
  )$ex[1]
  quality <- create_quality(input, year, sex)
  expect_equal(quality$ex[quality$sex == "0"], expected)
})

test_that("rate warnings list each affected year once without sex strata", {
  counted <- small_fbsws[[1]]
  counted$pop$rks[1] <- NA_real_
  for (calculate in list(create_asr, create_quality, create_age_rate)) {
    messages <- character()
    withCallingHandlers(
      calculate(counted, year),
      warning = function(cnd) {
        messages <<- c(messages, conditionMessage(cnd))
        invokeRestart("muffleWarning")
      }
    )
    expected <- paste0(
      "Registry ",
      counted$regicode,
      ": invalid population (years: ",
      unique(as.character(counted$pop$year))[1],
      "); rates = NA."
    )
    expect_equal(messages, expected)
  }
})

test_that("batch rates group population warnings without changing results", {
  x <- small_fbsws[1:2] |> structure(class = class(small_fbsws))
  for (i in seq_along(x)) {
    x[[i]]$pop$rks[1] <- NA_real_
  }
  for (calculate in list(create_asr, create_quality, create_age_rate)) {
    captured <- list()
    result <- withCallingHandlers(
      calculate(x, year, collapse = FALSE),
      warning = function(cnd) {
        captured[[length(captured) + 1L]] <<- cnd
        invokeRestart("muffleWarning")
      }
    )
    expect_length(captured, 1L)
    expect_equal(
      captured[[1]]$regicode,
      vapply(x, function(reg) reg$regicode, character(1)) |> unname()
    )
    expect_identical(
      result,
      suppressWarnings(calculate(x, year, collapse = FALSE))
    )
  }
})

test_that("warning collection preserves unrelated categories", {
  captured <- character()
  value <- withCallingHandlers(
    collect_population_warnings({
      warning("unrelated warning", call. = FALSE)
      42
    }),
    warning = function(cnd) {
      captured <<- c(captured, conditionMessage(cnd))
      invokeRestart("muffleWarning")
    }
  )
  expect_equal(captured, "unrelated warning")
  expect_equal(value, 42)
})
