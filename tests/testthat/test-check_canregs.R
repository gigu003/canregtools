test_that("checks return table availability and population coverage without validating cases", {
  x <- small_canregs[[1]]
  x$SFcases <- x$FBcases[FALSE, ]
  x$POP$death <- 0
  x$FBcases[c("icd10", "morp", "topo", "birthda", "basi")] <- NULL
  x$SWcases$icd10 <- NA_character_
  original <- x
  result <- check_canregs(x)
  expect_s3_class(result, "canreg_check")
  expect_named(result, c("tables", "population", "coverage", "issues"))
  expect_identical(
    result$tables$component,
    c("FBcases", "SWcases", "SFcases", "POP")
  )
  expect_equal(all(result$tables$exists), TRUE)
  expect_equal(nrow(result$issues), 0L)
  expect_identical(is_valid_canreg(result), TRUE)
  expect_equal(all(result$coverage$rks_complete), TRUE)
  expect_equal(all(result$coverage$death_complete), TRUE)
  expect_identical(x, original)
})

test_that("missing and malformed tables are reported with optional survival data distinguished", {
  x <- small_canregs[[1]]
  x$SWcases <- NULL
  x$SFcases <- NULL
  x$FBcases <- "malformed"
  result <- check_canregs(x)
  expect_equal(nrow(result$tables), 4L)
  expect_equal(result$tables$exists, c(TRUE, FALSE, FALSE, TRUE))
  expect_equal(result$tables$is_data_frame, c(FALSE, FALSE, FALSE, TRUE))
  expect_identical(
    subset(result$issues, variable == "SFcases")$severity,
    "warning"
  )
  expect_identical(
    subset(result$issues, variable == "SWcases")$severity,
    "error"
  )
  expect_equal(any(result$issues$rule == "data_frame"), TRUE)
  expect_equal(nrow(check_canregs(NULL)$issues), 1L)
  expect_equal(
    nrow(check_canregs(structure(list(), class = "canregs"))$issues),
    1L
  )
})

test_that("population row diagnostics retain original locations", {
  x <- small_canregs[[1]]
  x$POP$death <- as.character(x$POP$rks)
  x$POP$death[1:5] <- c(NA, "", "bad", "Inf", "-1")
  x$POP$rks[6] <- NA_real_
  result <- check_canregs(x, compact = FALSE)
  death <- subset(result$population, variable == "death")
  expect_equal(death$row, 1:5)
  expect_equal(death$severity, c("warning", "warning", rep("error", 3)))
  expect_equal(death$value, c(NA, "", "bad", "Inf", "-1"))
  expect_equal(death$agegrp, as.character(x$POP$agegrp[1:5]))
  expect_equal(
    nrow(subset(result$population, variable == "rks" & row == 6)),
    1L
  )
  expect_equal(all(result$coverage$rks_complete), FALSE)
  expect_equal(all(result$coverage$death_complete), FALSE)
})

test_that("whole-year outages are summarized once and retain record references", {
  x <- small_canregs[[1]]
  x$POP$rks <- NA_real_
  x$POP$death <- NA_real_
  result <- check_canregs(x)
  expect_equal(nrow(result$population), 1L)
  expect_identical(result$population$rule, "population_missing_year")
  expect_equal(result$population$n_issues, 2L * nrow(x$POP))
  expect_identical(result$population$rows[[1]], seq_len(nrow(x$POP)))
  x$POP <- x$POP[FALSE, ]
  result <- check_canregs(x)
  expect_equal(nrow(result$population), 1L)
  expect_identical(result$population$year, "2021")
  expect_equal(result$coverage$pop_present, FALSE)
  expect_snapshot(print(result))
})

test_that("case years are matched across incidence and mortality tables and sources", {
  inputs <- small_canregs[1:2] |> structure(class = class(small_canregs))
  inputs[[1]]$POP$death <- 0
  inputs[[2]]$POP$death <- 0
  inputs[[1]]$SWcases$deathda <- as.Date("2022-01-01")
  result <- check_canregs(inputs)
  absent <- subset(result$coverage, !pop_present)
  expect_equal(nrow(absent), 1L)
  expect_identical(absent$regicode, inputs[[1]]$regicode)
  expect_identical(absent$year, "2022")
  expect_equal(absent$SWcases, TRUE)
  expect_equal(absent$FBcases, FALSE)
  merged <- check_canregs(cr_merge(inputs))
  expect_identical(
    subset(merged$coverage, !pop_present)$regicode,
    inputs[[1]]$regicode
  )
  expect_equal(
    nrow(subset(merged$population, rule == "population_missing_year")),
    1L
  )
})

test_that("population count completeness includes strata and death-column availability", {
  x <- small_canregs[[1]]
  result <- check_canregs(x)
  expect_identical(
    subset(result$population, variable == "death")$severity,
    "warning"
  )
  expect_equal(result$coverage$rks_complete, TRUE)
  expect_equal(result$coverage$death_complete, FALSE)
  x$POP$death <- 0
  x$POP <- x$POP[-3, ]
  result <- check_canregs(x)
  expect_equal(result$coverage$strata_complete, FALSE)
  expect_equal(result$coverage$rks_complete, FALSE)
  expect_equal(result$coverage$death_complete, FALSE)
  expect_equal(any(result$population$rule == "age_schedule"), TRUE)
})

test_that("unavailable years produce a table-level coverage warning only", {
  x <- small_canregs[[1]]
  x$FBcases$inciden <- NULL
  result <- check_canregs(x)
  issue <- subset(result$issues, component == "FBcases")
  expect_equal(nrow(issue), 1L)
  expect_identical(issue$rule, "year_unavailable")
  expect_identical(issue$row, NA_integer_)
  x$FBcases$year <- "2021"
  expect_equal(
    nrow(subset(check_canregs(x)$issues, component == "FBcases")),
    0L
  )
})

test_that("compact issues preserve independent population errors and table output is available", {
  x <- small_canregs[[1]]
  x$POP$rks <- NA_real_
  x$POP$death <- 0
  x$POP$death[1:2] <- c(NaN, -1)
  result <- check_canregs(x)
  expect_equal(nrow(result$population), 2L)
  expect_contains(
    result$population$rule,
    c("population_missing_year", "nonnegative")
  )
  expect_identical(result$issues, check_canregs(x, format = "table"))
  expect_identical(
    result$issues,
    check_canregs(x, type = "all", format = "table")
  )
  expect_snapshot(error = TRUE, check_canregs(x, compact = NA))
  expect_snapshot(error = TRUE, check_canregs(x, type = "records"))
})

test_that("legacy validators still check individual case relationships", {
  x <- small_canregs[[1]]
  x$FBcases$deathda[1] <- as.Date("1800-01-01")
  expect_equal(any(check_canregs(x)$issues$rule == "date_order"), FALSE)
  expect_equal(any(validate_canreg(x)$rule == "date_order"), TRUE)
})

test_that("an absent population sex is reported as an incomplete annual stratum", {
  x <- small_canregs[[1]]
  x$POP$death <- 0
  x$POP <- x$POP[x$POP$sex == "1", ]
  result <- check_canregs(x)
  expect_equal(nrow(subset(result$population, rule == "sex_coverage")), 1L)
  expect_equal(result$coverage$strata_complete, FALSE)
  expect_equal(result$coverage$rks_complete, FALSE)
  expect_equal(result$coverage$death_complete, FALSE)
})
