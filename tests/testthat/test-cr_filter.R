test_that("cr_filter", {
  res <- cr_filter(canregs, substr(icd10, 1, 3) == "C73")
  res2 <- cr_filter(canregs[[1]], year == "2021")

  expect_s3_class(res, "canregs")
  expect_s3_class(res2, "canreg")
  expect_equal(
    unname(purrr::map_lgl(res, ~ all(substr(.x$FBcases$icd10, 1, 3) == "C73"))),
    rep(TRUE, length(res))
  )
})

test_that("cr_filter handles additional canreg data-frame components", {
  registry <- canregs[[1]]
  registry$SFcases <- registry$FBcases

  result <- cr_filter(registry, year == "2021")

  expect_s3_class(result, "canreg")
  expect_s3_class(result$SFcases, "FBcases")
})

test_that("cr_filter supports fbswicd objects", {
  year_value <- fbsws[[1]]$fbswicd$year[[1]]
  res <- cr_filter(fbsws[[1]], year == year_value)

  expect_s3_class(res, "fbswicd")
  expect_equal(unique(res$fbswicd$year), year_value)
  expect_equal(unique(res$sitemorp$year), year_value)
  expect_equal(unique(res$pop$year), year_value)
})

test_that("cr_filter skips fbswicd components without requested variables", {
  res <- cr_filter(fbsws[[1]], cancer == "60")

  expect_s3_class(res, "fbswicd")
  expect_equal(unique(res$fbswicd$cancer), "60")
  expect_setequal(unique(res$sitemorp$cancer), character())
  expect_identical(res$pop, fbsws[[1]]$pop)
})

test_that("cr_filter supports fbswicds objects", {
  year_value <- fbsws[[1]]$fbswicd$year[[1]]
  res <- cr_filter(fbsws, year == year_value)

  expect_s3_class(res, "fbswicds")
  expect_gt(length(res), 0)
  expect_equal(
    unname(purrr::map_lgl(res, inherits, "fbswicd")),
    rep(TRUE, length(res))
  )
})

test_that("cr_filter part controls fbswicd components", {
  year_value <- fbsws[[1]]$fbswicd$year[[1]]
  res <- cr_filter(fbsws[[1]], year == year_value, part = "fbswicd")

  expect_equal(unique(res$fbswicd$year), year_value)
  expect_identical(res$sitemorp, fbsws[[1]]$sitemorp)
  expect_identical(res$pop, fbsws[[1]]$pop)
})

test_that("cr_filter validates fbswicd part names", {
  expect_snapshot(error = TRUE, {
    cr_filter(fbsws[[1]], year == "2021", part = "FBcases")
  })
})

test_that("cr_filter drop works for fbswicd cancer components", {
  res <- cr_filter(fbsws[[1]], drop = "total")

  expect_equal(intersect(res$fbswicd$cancer, c("60", "61")), character())
  expect_equal(intersect(res$sitemorp$cancer, c("60", "61")), character())
})

test_that("numeric year conditions preserve stored labels and caller variables", {
  data <- tibble::tibble(year = c("2011", "2012", "2013", " 2019"), value = 1:4)
  cutoff <- 2012
  years <- 2012:2019

  expect_identical(cr_filter(data, year > cutoff), data[3:4, ])
  expect_identical(cr_filter(data, year %in% years), data[2:4, ])
  expect_identical(cr_filter(data, 2012 < year), data[3:4, ])
  expect_identical(cr_filter(data, .data$year >= 2013), data[3:4, ])
  expect_identical(cr_filter(data, .data[["year"]] != 2012), data[c(1, 3, 4), ])
  expect_identical(cr_filter(data, year <= 2012), data[1:2, ])
  expect_identical(cr_filter(data, year == 2012), data[2, ])
})

test_that("character and explicit year expressions keep their semantics", {
  data <- tibble::tibble(year = c("2011", "2012-2016", "2013", NA_character_))
  labels <- c("2012-2016", "2013")

  expect_identical(cr_filter(data, year > "2012"), data[2:3, , drop = FALSE])
  expect_identical(cr_filter(data, year %in% labels), data[2:3, , drop = FALSE])
  expect_identical(
    cr_filter(data, substr(year, 1, 4) == "2012"),
    data[2, , drop = FALSE]
  )
  expect_snapshot({
    mixed <- cr_filter(data, year > 2012 | year == "2012-2016")
    numeric <- cr_filter(data, year %in% 2012:2019)
  })
  expect_identical(mixed, data[2:3, , drop = FALSE])
  expect_identical(numeric, data[3, , drop = FALSE])
})

test_that("year conversion applies across registry and derived methods", {
  cutoff <- 2020
  years <- 2020:2022
  expect_identical(
    cr_filter(canregs, year > cutoff),
    cr_filter(canregs, year > 2020)
  )
  expect_identical(
    cr_filter(fbsws, year %in% years),
    cr_filter(fbsws, year %in% 2020:2022)
  )
  expect_identical(
    cr_filter(canregs, .data$year > cutoff),
    cr_filter(canregs, year > 2020)
  )
  registry <- canregs[[1]]
  registry$POP$year <- " 2021"
  result <- cr_filter(registry, year %in% 2020:2022, part = "POP")
  expect_identical(result$POP, registry$POP)
  expect_identical(result$FBcases, registry$FBcases)
  expect_identical(
    cr_filter(canregs, year > 2020),
    cr_filter(canregs, year > "2020")
  )
  expect_identical(
    cr_filter(fbsws, year %in% 2020:2022),
    cr_filter(fbsws, year %in% as.character(2020:2022))
  )
  rates <- structure(
    list(data.frame(year = c("2011", " 2013"))),
    class = "asrs"
  )
  expect_identical(cr_filter(rates, year > 2012)[[1]]$year, " 2013")
})

test_that("injected function calls remain valid filter conditions", {
  data <- data.frame(year = c("2011", "2019"))
  predicate <- function(x) x == "2019"
  condition <- rlang::call2(predicate, quote(year))
  expect_identical(
    cr_filter(data, !!condition),
    dplyr::filter(data, !!condition)
  )
  expect_identical(
    cr_filter(data, (!!condition) & year > 2012),
    dplyr::filter(data, !!condition)
  )
})
test_that("drop_missing_pop synchronizes incidence mortality and follow-up years", {
  input <- canregs[[1]]
  extra_fb <- input$FBcases[1, ]
  extra_fb$inciden <- as.Date("2020-01-01")
  extra_sw <- input$SWcases[1, ]
  extra_sw$deathda <- as.Date("2020-01-01")
  input$FBcases <- dplyr::bind_rows(input$FBcases, extra_fb)
  input$SWcases <- dplyr::bind_rows(input$SWcases, extra_sw)
  input$SFcases <- input$FBcases
  input$SFcases$deathda <- as.Date("2030-01-01")
  original <- input
  result <- cr_filter(input, drop_missing_pop = TRUE)
  expect_identical(result$FBcases, canregs[[1]]$FBcases)
  expect_identical(result$SWcases, canregs[[1]]$SWcases)
  expect_equal(nrow(result$SFcases), nrow(canregs[[1]]$FBcases))
  expect_identical(names(result$SFcases), names(input$SFcases))
  expect_identical(input, original)
  input$POP$rks <- NA_real_
  expect_equal(
    nrow(cr_filter(input, drop_missing_pop = TRUE)$FBcases),
    nrow(result$FBcases)
  )
  expect_equal(nrow(cr_filter(input)$FBcases), nrow(input$FBcases))
  partial <- cr_filter(input, part = "FBcases", drop_missing_pop = TRUE)
  expect_identical(partial$SWcases, input$SWcases)
  expect_identical(partial$SFcases, input$SFcases)

  followup <- input[c("regicode", "POP", "SFcases")]
  class(followup) <- c("canreg", "list")
  result <- cr_filter(followup, drop_missing_pop = TRUE)
  expect_s3_class(result, "canreg")
  expect_equal(nrow(result$SFcases), nrow(canregs[[1]]$FBcases))
  expect_equal(
    nrow(cr_filter(followup, year == 2021)$SFcases),
    nrow(result$SFcases)
  )
  followup$FBcases <- input$FBcases[0, ]
  followup$SWcases <- input$SWcases[0, ]
  expect_equal(
    nrow(cr_filter(followup, drop_missing_pop = TRUE)$SFcases),
    nrow(result$SFcases)
  )
  followup$POP <- followup$POP[0, ]
  expect_null(cr_filter(followup, drop_missing_pop = TRUE))

  legacy <- structure(
    list(regicode = input$regicode, SF = input$SFcases, POP = input$POP),
    class = c("canreg", "list")
  )
  result <- cr_filter(legacy, drop_missing_pop = TRUE)
  expect_equal(nrow(result$SF), nrow(canregs[[1]]$FBcases))
  expect_equal(nrow(cr_filter(legacy, year == 2021)$SF), nrow(result$SF))
  legacy$POP <- legacy$POP[0, ]
  expect_null(cr_filter(legacy, drop_missing_pop = TRUE))

  other <- input
  other$POP$year <- "2020"
  batch <- structure(
    list(first = input, second = other),
    class = c("canregs", "list")
  )
  results <- cr_filter(batch, drop_missing_pop = TRUE)
  expect_equal(names(results), c("first", "second"))
  expect_equal(nrow(results$second$FBcases), 1L)
  expect_equal(nrow(results$second$SWcases), 1L)
  expect_equal(nrow(results$second$SFcases), 1L)
})

test_that("drop_missing_pop uses filtered population and supports summaries", {
  input <- fbsws[[1]]
  extra <- input$fbswicd
  extra$year <- "2020"
  input$fbswicd <- dplyr::bind_rows(input$fbswicd, extra)
  result <- cr_filter(input, drop_missing_pop = TRUE)
  expect_identical(result$fbswicd, fbsws[[1]]$fbswicd)
  batch <- structure(list(first = input), class = c("fbswicds", "list"))
  expect_equal(cr_filter(batch, drop_missing_pop = TRUE)[[1]], result)
  expect_null(cr_filter(input, year == "2020", drop_missing_pop = TRUE))
  input$pop <- input$pop[0, ]
  expect_null(cr_filter(input, drop_missing_pop = TRUE))

  raw <- canregs[[1]]
  raw$POP$sex <- "9"
  expect_null(cr_filter(raw, sex != "9", drop_missing_pop = TRUE))
})

test_that("drop_missing_pop validates its input and population source", {
  data <- data.frame(year = c("2020", "2021"))
  expect_identical(cr_filter(data, drop_missing_pop = FALSE), data)
  for (value in list(NA, 1, "TRUE", c(TRUE, FALSE))) {
    error <- tryCatch(
      cr_filter(canregs[[1]], drop_missing_pop = value),
      error = identity
    )
    expect_match(conditionMessage(error), "must be TRUE or FALSE", fixed = TRUE)
  }
  error <- tryCatch(cr_filter(data, drop_missing_pop = TRUE), error = identity)
  expect_match(conditionMessage(error), "requires registry data", fixed = TRUE)
})

test_that("invalid population filtering removes whole years before ASR", {
  x <- canregs[[1]]
  for (part in c("FBcases", "SWcases", "POP")) {
    original <- x[[part]]
    copy <- original
    if (part == "POP") {
      original$year <- "2020"
      copy$year <- "2021"
    } else {
      date <- if (part == "FBcases") "inciden" else "deathda"
      original[[date]] <- as.Date("2020-06-01")
      copy[[date]] <- as.Date("2021-06-01")
    }
    x[[part]] <- rbind(original, copy)
  }
  for (problem in c(
    "zero",
    "missing",
    "absent_age",
    "absent_sex",
    "negative",
    "infinite"
  )) {
    broken <- x
    rows <- which(as.character(broken$POP$year) == "2021")
    if (problem == "absent_age") {
      broken$POP <- broken$POP[-rows[1], ]
    } else if (problem == "absent_sex") {
      broken$POP <- broken$POP[
        !(broken$POP$year == "2021" & broken$POP$sex == "2"),
      ]
    } else {
      broken$POP$rks[rows[1]] <- switch(
        problem,
        zero = 0,
        missing = NA_real_,
        negative = -1,
        infinite = Inf
      )
    }
    result <- cr_filter(broken, drop_invalid_pop = TRUE)
    expect_equal(unique(as.character(result$POP$year)), "2020")
    expect_equal(unique(format(result$FBcases$inciden, "%Y")), "2020")
    expect_equal(unique(format(result$SWcases$deathda, "%Y")), "2020")
    warnings <- character()
    asr <- withCallingHandlers(
      create_asr(count_canreg(result), year, sex, cancer),
      warning = function(cnd) {
        warnings <<- c(warnings, conditionMessage(cnd))
        invokeRestart("muffleWarning")
      }
    )
    expect_length(warnings, 0L)
    expect_equal(unique(as.character(asr$year)), "2020")
  }
  absent <- x
  absent$POP <- absent$POP[absent$POP$year == "2020", ]
  absent_result <- cr_filter(absent, part = "FBcases", drop_invalid_pop = TRUE)
  expect_equal(unique(format(absent_result$SWcases$deathda, "%Y")), "2020")
  expect_identical(cr_filter(x), x)
  invalid <- x
  invalid$POP$rks <- 0
  expect_null(cr_filter(invalid, drop_invalid_pop = TRUE))
  counted <- count_canreg(x)
  counted$pop$rks[counted$pop$year == "2021"][1] <- 0
  filtered <- cr_filter(counted, drop_invalid_pop = TRUE)
  expect_equal(unique(as.character(filtered$pop$year)), "2020")
  expect_equal(unique(as.character(filtered$fbswicd$year)), "2020")
  collection <- structure(list(x), class = c("canregs", "list"))
  expect_identical(cr_filter(collection, drop_invalid_pop = TRUE)[[1]], x)
  expect_snapshot(error = TRUE, cr_filter(x, drop_invalid_pop = NA))
})

test_that("explicit years support registry-specific maps and preserve originals", {
  x <- canregs[1:2]
  class(x) <- class(canregs)
  for (i in seq_along(x)) {
    for (part in c("FBcases", "SWcases", "POP")) {
      original <- x[[i]][[part]]
      copy <- original
      if (part == "POP") {
        original$year <- "2020"
        copy$year <- "2021"
      } else {
        date <- if (part == "FBcases") "inciden" else "deathda"
        original[[date]] <- as.Date("2020-06-01")
        copy[[date]] <- as.Date("2021-06-01")
      }
      x[[i]][[part]] <- rbind(original, copy)
    }
  }
  original <- x
  codes <- vapply(x, function(reg) as.character(reg$regicode), character(1))
  mapping <- setNames(list(2020, 2021), codes)
  result <- cr_filter(x, years = mapping)
  expect_equal(unique(as.character(result[[1]]$POP$year)), "2020")
  expect_equal(unique(format(result[[2]]$FBcases$inciden, "%Y")), "2021")
  expect_equal(unique(format(result[[2]]$SWcases$deathda, "%Y")), "2021")
  expect_identical(x, original)
  expect_identical(cr_filter(x, years = mapping[1])[[2]], x[[2]])
  expect_identical(cr_filter(x, years = list(unknown = 2020)), x)
  expect_identical(cr_filter(x, years = 2020), cr_filter(x, year == 2020))
  expect_identical(
    cr_filter(x, years = 2020:2021, year == 2021),
    cr_filter(x, years = 2021)
  )
  expect_equal(
    unique(as.character(cr_filter(x[[1]], years = mapping)$POP$year)),
    "2020"
  )
  expect_identical(
    cr_filter(x, years = mapping, part = "FBcases")[[1]]$POP,
    x[[1]]$POP
  )
  expect_length(cr_filter(x, years = integer()), 0L)
  counted <- count_canreg(x)
  selected <- cr_filter(counted, years = mapping)
  expect_equal(unique(as.character(selected[[2]]$pop$year)), "2021")
  expect_equal(unique(as.character(selected[[2]]$fbswicd$year)), "2021")
  expect_snapshot(error = TRUE, cr_filter(x, years = list(2020)))
  expect_snapshot(error = TRUE, cr_filter(x, years = list(a = 2020, a = 2021)))
  expect_snapshot(error = TRUE, cr_filter(x, years = NA))
  expect_snapshot(error = TRUE, cr_filter(x, years = "2020-2021"))
})
