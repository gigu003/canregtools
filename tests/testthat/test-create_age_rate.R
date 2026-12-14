test_that("create_age_rate.fbswicds works and collapses when collapse = TRUE", {
  ar <- create_age_rate(fbsws, year, sex, collapse = FALSE)

  expect_s3_class(ar, "age_rates")
  expect_type(ar, "list")
  expect_length(ar, length(fbsws))
  expect_equal(
    unname(purrr::map_lgl(ar, inherits, "age_rate")),
    rep(TRUE, length(ar))
  )
  expect_equal(
    unname(purrr::map_lgl(
      ar,
      ~ identical(
        names(.x),
        c("year", "sex", "cancer", "agegrp", "cases", "rate")
      )
    )),
    rep(TRUE, length(ar))
  )
})

test_that("create_age_rate.canreg dispatches to fbswicd method", {
  ar <- create_age_rate(canregs[[1]], year, sex)

  expect_s3_class(ar, "age_rate")
  expect_named(ar, c("year", "sex", "cancer", "agegrp", "cases", "rate"))
  expect_setequal(ar$sex, c(0L, 1L, 2L))
  expect_equal(unique(ar$cancer), "60")
  expect_gt(sum(ar$cases), 0)
})

test_that("create_age_rate.canregs dispatches and collapses correctly", {
  ar <- create_age_rate(fbsws, year, sex, collapse = TRUE, format = "wide")

  expect_s3_class(ar, "age_rate")
  expect_contains(names(ar), c("regicode", "year", "sex", "cancer", "f0", "r0"))
  expect_equal(nrow(ar), length(fbsws) * 3)
  expect_setequal(ar$sex, c(0L, 1L, 2L))
  expect_gt(sum(ar$f0), 0)
})
test_that("drop_missing_pop controls absent population years before grouping", {
  input <- fbsws[[1]]
  baseline <- create_age_rate(input, year, sex, cancer)
  extra <- input$fbswicd
  extra$year <- "1900"
  input$fbswicd <- dplyr::bind_rows(input$fbswicd, extra)
  kept <- suppressWarnings(create_age_rate(input, year, sex, cancer))
  missing <- kept[kept$year == "1900", ]
  expect_equal(missing$cases, baseline$cases)
  expect_equal(all(is.na(missing$rate)), TRUE)
  expect_equal(
    suppressWarnings(create_age_rate(
      input,
      year,
      sex,
      cancer,
      drop_missing_pop = TRUE
    )),
    baseline
  )
  expect_equal(
    all(is.na(suppressWarnings(create_age_rate(input, sex, cancer))$rate)),
    TRUE
  )
  wide <- suppressWarnings(create_age_rate(
    input,
    year,
    sex,
    cancer,
    format = "wide",
    show_pop = TRUE
  ))
  rates <- grep("^r[0-9]+$", names(wide), value = TRUE)
  expect_equal(all(is.na(as.matrix(wide[wide$year == "1900", rates]))), TRUE)
  batch <- structure(list(input), class = c("fbswicds", "list"))
  expect_equal(
    suppressWarnings(create_age_rate(
      batch,
      year,
      sex,
      cancer,
      drop_missing_pop = TRUE,
      collapse = FALSE
    ))[[1]],
    baseline
  )
  input$pop <- input$pop[0, ]
  dropped <- suppressWarnings(create_age_rate(
    input,
    year,
    sex,
    drop_missing_pop = TRUE
  ))
  expect_equal(nrow(dropped), 0L)
})

test_that("drop_missing_pop works through raw age-rate entry points", {
  input <- canregs[[1]]
  input$POP <- input$POP[0, ]
  kept <- suppressWarnings(create_age_rate(input, year, sex))
  expect_equal(all(is.na(kept$rate)), TRUE)
  dropped <- suppressWarnings(create_age_rate(
    input,
    year,
    sex,
    drop_missing_pop = TRUE
  ))
  expect_equal(nrow(dropped), 0L)
  batch <- structure(list(input), class = c("canregs", "list"))
  result <- suppressWarnings(create_age_rate(
    batch,
    year,
    sex,
    drop_missing_pop = TRUE,
    collapse = FALSE
  ))
  expect_equal(nrow(result[[1]]), 0L)
})

test_that("population death counts do not appear in age-rate output", {
  input <- fbsws[[1]]
  baseline <- input
  baseline$pop$death <- NULL
  input$pop$death <- input$pop$rks / 100
  for (event in c("fbs", "sws")) {
    for (format in c("long", "wide")) {
      for (show_pop in c(FALSE, TRUE)) {
        actual <- create_age_rate(
          input,
          year,
          sex,
          event = event,
          format = format,
          show_pop = show_pop
        )
        expected <- create_age_rate(
          baseline,
          year,
          sex,
          event = event,
          format = format,
          show_pop = show_pop
        )
        expect_equal(actual, expected)
        expect_equal("death" %in% names(actual), FALSE)
      }
    }
  }
})
