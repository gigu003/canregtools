test_that("duplicate IDs preserve grouped semantics across strata", {
  x <- canregs[[1]]
  rows <- rep(1L, 8)
  x$FBcases <- x$FBcases[rows, ]
  x$FBcases$sex <- rep(c("1", "2"), 4)
  x$FBcases$icd10 <- "C34"
  x$FBcases$birthda <- as.Date("1950-01-01")
  x$FBcases$inciden <- as.Date("2021-01-01")
  for (ids in list(
    c("a", "a", NA, NA, "b", "c", "c", ""),
    c(1, 1, NA, NaN, 2, 3, 3, 4),
    factor(c("a", "a", NA, NA, "b", "c", "c", ""))
  )) {
    x$FBcases$id <- ids
    result <- count_canreg(x)$fbswicd
    result <- result[result$cancer == "60", ]
    reference <- data.frame(id = ids, sex = x$FBcases$sex) |>
      dplyr::group_by(id) |>
      dplyr::mutate(ids = as.integer(!is.na(id) & dplyr::n() > 1)) |>
      dplyr::ungroup()
    for (sex in c("1", "2")) {
      expect_equal(
        sum(result$ids[result$sex == sex]),
        sum(reference$ids[reference$sex == sex])
      )
    }
    expect_equal(sum(result$ids), 4L)
  }
  x$FBcases$id <- rep("", 8)
  result <- count_canreg(x)$fbswicd
  expect_equal(sum(result$ids[result$cancer == "60"]), 8L)
})

test_that("excluded mortality records retain mortality identifiers", {
  x <- canregs[[1]]
  x$FBcases$registr <- paste0("FB", seq_len(nrow(x$FBcases)))
  x$SWcases$registr <- paste0("SW", seq_len(nrow(x$SWcases)))
  x$FBcases$inciden[1] <- as.Date(NA)
  x$SWcases$deathda[2] <- as.Date(NA)
  excluded <- count_canreg(x)$exclude
  for (source in c("FBcases", "SWcases")) {
    rows <- excluded[excluded$source == source, ]
    expect_equal(rows$registr, x[[source]]$registr[rows$regi_num])
  }
})

test_that("count_canreg excludes missing IDs from duplicate counts", {
  registry <- canregs[[1]]
  registry$FBcases <- registry$FBcases[1:3, ]
  registry$FBcases$id <- c("duplicate", "duplicate", NA_character_)

  result <- count_canreg(registry)
  total <- result$fbswicd |>
    dplyr::filter(cancer == "60")

  expect_equal(sum(total$fbs), 3)
  expect_equal(sum(total$ids), 2)
})

test_that("count_canreg uses CI5 cancer and total codes", {
  result <- count_canreg(canregs[[1]], cancer_type = "ci5")
  cancer_codes <- unique(result$fbswicd$cancer)

  expected_codes <- c("60", "61", "401", "461")
  expect_setequal(intersect(cancer_codes, expected_codes), expected_codes)
})

test_that("count_canreg uses named canreg components regardless of list order", {
  registry <- canregs[[1]][c("FBcases", "SWcases", "POP", "regicode")]
  class(registry) <- c("canreg", "list")

  result <- count_canreg(registry)

  expect_s3_class(result, "fbswicd")
  expect_identical(result$regicode, canregs[[1]]$regicode)
  expect_equal(
    sum(result$fbswicd$fbs),
    sum(fbsws[[1]]$fbswicd$fbs)
  )
})

test_that("count_canreg retains mortality-only strata after aggregation", {
  registry <- canregs[[1]]
  registry$FBcases <- registry$FBcases[1:20, ]
  registry$SWcases <- registry$SWcases[1:20, ]
  registry$SWcases$sex <- "2"
  registry$SWcases$icd10 <- "C50"
  registry$SWcases$birthda <- as.Date("1950-01-01")
  registry$SWcases$deathda <- as.Date("2022-01-01")
  cancer_code <- as.character(classify_icd10("C50"))

  result <- count_canreg(registry)$fbswicd |>
    dplyr::filter(
      year == "2022",
      sex == "2",
      cancer == cancer_code
    )

  expect_equal(sum(result$sws), 20L)
  expect_equal(sum(result$fbs), 0L)
})

test_that("batch counting matches the per-registry strategy", {
  registries <- structure(
    unclass(canregs)[1:3],
    class = class(canregs)
  )

  batch <- count_canreg(registries)
  registry <- count_canreg(
    registries,
    strategy = "registry"
  )

  expect_equal(batch, registry)
})

test_that("missing population counts are reported and preserved in both strategies", {
  registries <- structure(unclass(canregs)[1:2], class = class(canregs))
  registries[[1]]$POP$rks <- as.character(registries[[1]]$POP$rks)
  registries[[1]]$POP$rks[1:2] <- c(NA, "")
  registries[[2]]$POP$rks[3] <- NA_real_
  expected <- fbsws[[1]]$fbswicd

  expect_snapshot({
    single <- count_canreg(registries[[1]], age_breaks = seq(0, 85, 5))
    batch <- count_canreg(registries, age_breaks = seq(0, 85, 5))
    individual <- count_canreg(
      registries,
      age_breaks = seq(0, 85, 5),
      strategy = "registry"
    )
  })
  expect_equal(batch, individual)
  expect_equal(single, batch[[1]])
  expect_equal(sum(is.na(single$pop$rks)), 1L)
  expect_equal(sum(is.na(batch[[2]]$pop$rks)), 1L)
  expect_equal(
    suppressMessages(count_canreg(registries[[1]]))$fbswicd,
    expected
  )
})

test_that("missing population propagates through interpolation", {
  registry <- canregs[[1]]
  registry$POP <- registry$POP[registry$POP$agegrp != 1, ]
  registry$POP$rks[1] <- NA_real_
  result <- suppressMessages(count_canreg(registry))
  expect_equal(sum(is.na(result$pop$rks)), 2L)
})

test_that("missing population counts do not emit diagnostics or stop case counts", {
  registries <- structure(unclass(canregs)[1:2], class = class(canregs))
  expected <- count_canreg(registries)
  registries[[1]]$POP$rks <- as.character(registries[[1]]$POP$rks)
  registries[[1]]$POP$rks[1:2] <- c(NA, "")
  for (strategy in c("batch", "registry")) {
    messages <- character()
    result <- withCallingHandlers(
      count_canreg(registries, strategy = strategy, quiet = FALSE),
      message = function(condition) {
        messages <<- c(messages, conditionMessage(condition))
        invokeRestart("muffleMessage")
      }
    )
    expect_length(messages, 0L)
    expect_equal(result[[1]]$fbswicd, expected[[1]]$fbswicd)
    expect_equal(sum(is.na(result[[1]]$pop$rks)), 2L)
    expect_equal(result[[2]], expected[[2]])
  }
  coarse <- suppressMessages(count_canreg(
    registries[[1]],
    age_breaks = c(0, 15, 65)
  ))
  expect_equal(sum(is.na(coarse$pop$rks)), 1L)
})
test_that("drop_missing_pop filters each registry before counting", {
  input <- canregs[[1]]
  extra_fb <- input$FBcases
  extra_fb$inciden <- as.Date("1900-01-01")
  extra_fb$birthda <- as.Date("1850-01-01")
  extra_sw <- input$SWcases
  extra_sw$deathda <- as.Date("1900-01-01")
  extra_sw$birthda <- as.Date("1850-01-01")
  input$FBcases <- dplyr::bind_rows(input$FBcases, extra_fb)
  input$SWcases <- dplyr::bind_rows(input$SWcases, extra_sw)
  kept <- count_canreg(input)
  expect_contains(unique(kept$fbswicd$year), "1900")
  dropped <- suppressWarnings(count_canreg(input, drop_missing_pop = TRUE))
  expect_equal(dropped, fbsws[[1]])
  batch <- structure(list(input), names = "test", class = c("canregs", "list"))
  for (strategy in c("batch", "registry")) {
    result <- suppressWarnings(count_canreg(
      batch,
      drop_missing_pop = TRUE,
      strategy = strategy
    ))
    expect_equal(result[[1]], dropped)
    expect_equal(names(result), "test")
  }
  input$POP <- input$POP[0, ]
  dropped <- suppressWarnings(count_canreg(input, drop_missing_pop = TRUE))
  expect_equal(nrow(dropped$fbswicd), 0L)
  batch[[1]] <- input
  result <- suppressWarnings(count_canreg(batch, drop_missing_pop = TRUE))
  expect_equal(nrow(result[[1]]$fbswicd), 0L)
})

test_that("quiet counting retains results and suppresses messages", {
  registry <- canregs[[1]]
  registry$POP$rks[1] <- NA_real_
  messages <- character()
  quiet_result <- withCallingHandlers(
    count_canreg(registry, quiet = TRUE),
    message = function(cnd) {
      messages <<- c(messages, conditionMessage(cnd))
      invokeRestart("muffleMessage")
    }
  )
  expect_length(messages, 0L)
  loud_result <- suppressMessages(count_canreg(registry, quiet = FALSE))
  expect_identical(quiet_result, loud_result)
  expect_identical(
    count_canreg(canregs, quiet = TRUE),
    count_canreg(canregs, quiet = FALSE)
  )
})

test_that("source counting reverses raw merges with custom age groups", {
  inputs <- small_canregs[1:2] |> structure(class = c("canregs", "list"))
  merged <- cr_merge(inputs)
  for (strategy in c("batch", "registry")) {
    expected <- count_canreg(
      inputs,
      age_breaks = c(0, 15, 65),
      strategy = strategy
    )
    actual <- count_canreg(
      merged,
      age_breaks = c(0, 15, 65),
      strategy = strategy,
      by_regicode = TRUE
    )
    expect_s3_class(actual, "fbswicds")
    expect_setequal(
      names(actual),
      vapply(inputs, function(z) z$regicode, character(1))
    )
    for (i in seq_along(expected)) {
      code <- expected[[i]]$regicode
      for (part in c("fbswicd", "pop", "sitemorp")) {
        table <- actual[[code]][[part]]
        table$regicode <- NULL
        expect_equal(table, expected[[i]][[part]])
      }
    }
  }
  pooled <- count_canreg(merged, age_breaks = c(0, 15, 65))
  expect_s3_class(pooled, "fbswicd")
  expect_identical(pooled$regicode, merged$regicode)
  expect_identical(pooled$source_regicodes, merged$source_regicodes)
  expect_s3_class(suppressWarnings(create_asr(pooled, year, sex)), "asr")
  expect_s3_class(count_canreg(inputs[[1]], by_regicode = TRUE), "fbswicds")
})

test_that("source counting flattens members and adds repeated sources by default", {
  a <- small_canregs[[1]]
  b <- small_canregs[[2]]
  partial <- cr_merge(structure(list(a, b), class = c("canregs", "list")))
  inputs <- structure(list(partial, a), class = c("canregs", "list"))
  actual <- count_canreg(inputs, by_regicode = TRUE)
  base <- small_raw_counts[[1]]
  expect_length(actual, 2L)
  expect_equal(actual[[a$regicode]]$fbswicd$fbs, 2 * base$fbswicd$fbs)
  expect_equal(actual[[a$regicode]]$pop$rks, 2 * base$pop$rks)
  expect_snapshot(
    error = TRUE,
    count_canreg(inputs, by_regicode = TRUE, sum_regicode = FALSE)
  )
  expect_length(count_canreg(inputs, sum_regicode = FALSE), 2L)
})

test_that("source counting rejects unrecoverable populations and invalid options", {
  merged <- cr_merge(small_canregs)
  merged$POP$regicode <- NULL
  expect_snapshot(error = TRUE, count_canreg(merged, by_regicode = TRUE))
  expect_snapshot(error = TRUE, count_canreg(canregs, by_regicode = NA))
  expect_snapshot(error = TRUE, count_canreg(canregs, sum_regicode = "yes"))
})

test_that("counting detects component sources without explicit source metadata", {
  merged <- cr_merge(small_canregs)
  merged$source_regicodes <- NULL
  expect_length(count_canreg(merged, by_regicode = TRUE), length(small_canregs))
})

test_that("source counting and pooled rates retain missing source populations", {
  inputs <- small_canregs[1:2] |> structure(class = c("canregs", "list"))
  inputs[[1]]$POP <- inputs[[1]]$POP[-3, ]
  merged <- cr_merge(inputs)
  separate <- count_canreg(merged, by_regicode = TRUE)
  expect_equal(sum(is.na(separate[[inputs[[1]]$regicode]]$pop$rks)), 1L)
  pooled <- count_canreg(merged)
  expect_equal(sum(is.na(pooled$pop$rks)), 1L)
  expect_equal(
    all(is.na(suppressWarnings(create_asr(pooled, year, sex))$cr)),
    TRUE
  )

  counted <- cr_merge(count_canreg(inputs))
  grouped <- suppressWarnings(create_asr(counted, regicode, year, sex))
  expect_setequal(unique(grouped$regicode), merged$source_regicodes)
  expect_equal(nrow(get_pop(merged, sum_by = c("regicode", "year", "sex"))), 4L)
})

test_that("repeated raw merges can still be counted", {
  input <- small_canregs[[1]]
  merged <- cr_merge(structure(
    list(input, input),
    class = c("canregs", "list")
  ))
  actual <- count_canreg(merged, by_regicode = TRUE)[[1]]
  baseline <- small_raw_counts[[1]]
  expect_equal(actual$fbswicd$fbs, 2 * baseline$fbswicd$fbs)
  expect_equal(actual$pop$rks, 2 * baseline$pop$rks)
})

test_that("empty cases and missing years preserve source identities", {
  a <- small_canregs[[1]]
  b <- small_canregs[[2]]
  b$FBcases <- b$FBcases[FALSE, ]
  b$SWcases <- b$SWcases[FALSE, ]
  merged <- cr_merge(structure(list(a, b), class = c("canregs", "list")))
  result <- count_canreg(merged, by_regicode = TRUE)
  expect_setequal(names(result), c(a$regicode, b$regicode))
  expect_equal(nrow(result[[b$regicode]]$fbswicd), 0L)
  expect_equal(nrow(result[[b$regicode]]$pop), nrow(b$POP))
})

test_that("single registry counts preserve a population source column", {
  input <- small_canregs[[1]]
  baseline <- small_raw_counts[[1]]
  input$POP$regicode <- input$regicode
  actual <- count_canreg(input)
  expect_s3_class(actual, "fbswicd")
  for (part in c("fbswicd", "pop", "sitemorp", "exclude")) {
    expect_identical(
      actual[[part]]$regicode,
      rep(input$regicode, nrow(actual[[part]]))
    )
  }
  expect_equal(actual$fbswicd$fbs, baseline$fbswicd$fbs)
  expect_equal(actual$pop$rks, baseline$pop$rks)
  inputs <- structure(list(input), class = c("canregs", "list"))
  expect_equal(
    count_canreg(inputs)[[1]],
    count_canreg(inputs, strategy = "registry")[[1]]
  )
})

test_that("raw merged registries support source grouping in every calculator", {
  inputs <- small_canregs[1:2] |> structure(class = c("canregs", "list"))
  merged <- cr_merge(inputs)
  counted <- count_canreg(merged)
  expect_s3_class(counted, "fbswicd")
  for (part in c("fbswicd", "pop", "sitemorp", "exclude")) {
    expect_setequal(
      unique(counted[[part]]$regicode),
      if (nrow(counted[[part]])) merged$source_regicodes else character()
    )
  }
  for (calculate in list(create_asr, create_quality, create_age_rate)) {
    grouped <- calculate(merged, regicode, year, sex)
    expect_setequal(unique(grouped$regicode), merged$source_regicodes)
    for (input in inputs) {
      actual <- grouped[grouped$regicode == input$regicode, , drop = FALSE]
      actual$regicode <- NULL
      expected <- calculate(small_raw_counts[[input$regicode]], year, sex)
      actual <- dplyr::arrange(actual, year, sex, cancer)
      expected <- dplyr::arrange(expected, year, sex, cancer)
      expect_equal(actual, expected)
    }
    expect_equal(
      calculate(merged, year, sex),
      calculate(counted, year, sex)
    )
  }
})

capture_count_exclusions <- function(...) {
  warnings <- list()
  result <- withCallingHandlers(
    count_canreg(...),
    canregtools_population_exclusion_warning = function(cnd) {
      warnings[[length(warnings) + 1L]] <<- cnd
      invokeRestart("muffleWarning")
    }
  )
  list(result = result, warnings = warnings)
}

with_two_population_years <- function(input) {
  input$POP$year <- "2021"
  for (part in c("FBcases", "SWcases")) {
    date <- if (part == "FBcases") "inciden" else "deathda"
    input[[part]][[date]] <- as.Date("2021-06-01")
  }
  pop <- input$POP
  pop$year <- "2022"
  input$POP <- dplyr::bind_rows(input$POP, pop)
  for (part in c("FBcases", "SWcases")) {
    extra <- input[[part]]
    date <- if (part == "FBcases") "inciden" else "deathda"
    extra[[date]] <- as.Date("2022-06-01")
    input[[part]] <- dplyr::bind_rows(input[[part]], extra)
  }
  input
}

test_that("counting groups missing-population exclusions into one warning", {
  inputs <- lapply(small_canregs[1:2], with_two_population_years) |>
    structure(class = c("canregs", "list"))
  for (i in seq_along(inputs)) {
    inputs[[i]]$POP <- inputs[[i]]$POP[inputs[[i]]$POP$year != "2022", ]
  }
  for (strategy in c("batch", "registry")) {
    actual <- capture_count_exclusions(
      inputs,
      drop_missing_pop = TRUE,
      strategy = strategy
    )
    expect_length(actual$warnings, 1L)
    expect_identical(
      actual$result,
      small_raw_counts[1:2] |> structure(class = class(small_raw_counts))
    )
    details <- actual$warnings[[1]]$excluded
    expect_setequal(details$regicode, names(inputs))
    expect_identical(unique(details$year), "2022")
    expect_identical(unique(details$reason), "Missing population")
  }
  expect_snapshot({
    result <- count_canreg(inputs, drop_missing_pop = TRUE)
  })
})

test_that("invalid population years are removed before counting in both strategies", {
  inputs <- lapply(small_canregs, with_two_population_years) |>
    structure(class = c("canregs", "list"))
  inputs[[1]]$POP <- inputs[[1]]$POP[-3, ]
  inputs[[2]]$POP$rks[[1]] <- 0
  inputs[[3]]$POP <- inputs[[3]]$POP[
    !(inputs[[3]]$POP$year == "2021" & inputs[[3]]$POP$sex == "2"),
  ]
  for (strategy in c("batch", "registry")) {
    actual <- capture_count_exclusions(
      inputs,
      drop_invalid_pop = TRUE,
      strategy = strategy
    )
    expect_length(actual$warnings, 1L)
    expect_identical(
      unique(actual$warnings[[1]]$excluded$reason),
      "Invalid population"
    )
    for (i in seq_along(inputs)) {
      expect_identical(unique(actual$result[[i]]$pop$year), "2022")
      expect_identical(unique(actual$result[[i]]$fbswicd$year), "2022")
      expect_equal(
        sum(actual$result[[i]]$fbswicd$fbs),
        sum(small_raw_counts[[i]]$fbswicd$fbs)
      )
    }
  }
  missing_only <- capture_count_exclusions(inputs, drop_missing_pop = TRUE)
  expect_length(missing_only$warnings, 0L)
  expect_contains(unique(missing_only$result[[1]]$pop$year), "2021")
})

test_that("source filtering precedes repeated-source summation", {
  good <- with_two_population_years(small_canregs[[1]])
  bad <- good
  bad$POP$rks[[1]] <- NA_real_
  inputs <- structure(list(good, bad), class = c("canregs", "list"))
  actual <- capture_count_exclusions(
    inputs,
    by_regicode = TRUE,
    drop_invalid_pop = TRUE
  )
  result <- actual$result[[1]]
  expect_length(actual$warnings, 1L)
  baseline <- small_raw_counts[[1]]
  expect_equal(
    sum(result$fbswicd$fbs[result$fbswicd$year == "2021"]),
    sum(baseline$fbswicd$fbs)
  )
  expect_equal(
    sum(result$fbswicd$fbs[result$fbswicd$year == "2022"]),
    2 * sum(baseline$fbswicd$fbs)
  )
  expect_equal(
    sum(result$pop$rks[result$pop$year == "2021"]),
    sum(baseline$pop$rks)
  )
})

test_that("merged source filtering preserves the input counting unit", {
  inputs <- lapply(small_canregs[1:2], with_two_population_years) |>
    structure(class = c("canregs", "list"))
  inputs[[1]]$POP$rks[[1]] <- Inf
  merged <- cr_merge(inputs)
  actual <- capture_count_exclusions(merged, drop_invalid_pop = TRUE)
  expect_s3_class(actual$result, "fbswicd")
  expect_length(actual$warnings, 1L)
  expect_identical(actual$warnings[[1]]$excluded$regicode, inputs[[1]]$regicode)
  expect_snapshot(
    error = TRUE,
    count_canreg(small_canregs, drop_invalid_pop = NA)
  )
})

test_that("both population filters share one warning with distinct reasons", {
  input <- with_two_population_years(small_canregs[[1]])
  input$POP <- input$POP[input$POP$year != "2022", ]
  input$POP$rks[[1]] <- -1
  actual <- capture_count_exclusions(
    input,
    drop_missing_pop = TRUE,
    drop_invalid_pop = TRUE
  )
  expect_length(actual$warnings, 1L)
  expect_setequal(
    actual$warnings[[1]]$excluded$reason,
    c("Missing population", "Invalid population")
  )
  expect_equal(nrow(actual$result$fbswicd), 0L)
  expect_equal(nrow(actual$result$pop), 0L)
})
