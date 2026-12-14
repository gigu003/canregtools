test_that("cr_select for canregs selects by logical condition", {
  selected <- cr_select(canregs, mi > 0.5)

  expect_s3_class(selected, "canregs")
  expect_named(selected, "411721")

  selected_summary <- summary(selected, collapse = FALSE)
  expect_equal(unname(purrr::map_dbl(selected_summary, "mi")), 0.67)
})

test_that("registry selection metrics match the standard summary", {
  expected <- summary(canregs[[1]], collapse = FALSE)
  fast <- canregtools:::summary_for_selection(canregs[[1]])

  expect_equal(fast, expected)
})

test_that("cr_select for fbswicds selects by condition", {
  selected <- cr_select(fbsws, area_type == "920000")

  expect_s3_class(selected, "fbswicds")
  expect_named(selected, c("410307", "411721"))
  expect_equal(
    unique(purrr::map_chr(selected, "regicode")),
    c("410307", "411721")
  )
})

test_that("cr_select supports explicit indexes", {
  selected <- cr_select(canregs, index = names(canregs)[1:2])

  expect_s3_class(selected, "canregs")
  expect_named(selected, names(canregs)[1:2])
  expect_length(selected, 2)
})

test_that("cr_select for asrs selects by condition", {
  asr_obj <- create_asr(fbsws, collapse = FALSE)
  selected <- cr_select(asr_obj, cr > 300)

  expect_s3_class(selected, "asrs")
  expect_named(selected, "410103")
  expect_equal(
    unname(purrr::map_lgl(selected, ~ any(.x$cr > 300))),
    rep(TRUE, length(selected))
  )
})

test_that("cr_select for fbswicds can use quality conditions", {
  selected <- cr_select(fbsws, inci > 300)

  expect_s3_class(selected, "fbswicds")
  expect_named(selected, "410103")
})

test_that("cr_select filters canregs by population year count and range", {
  year_data <- canregs
  for (i in seq_len(2L)) {
    years <- if (i == 1L) 2018:2020 else 2018:2022
    population <- year_data[[i]]$POP
    year_data[[i]]$POP <- do.call(
      rbind,
      lapply(years, function(year) {
        result <- population
        result$year <- as.character(year)
        result
      })
    )
  }

  selected_count <- cr_select(year_data, n_pop_years == 3)
  expect_named(selected_count, "410103")

  selected_range <- cr_select(
    year_data,
    all(pop_years %in% as.character(2018:2022))
  )
  expect_named(selected_range, c("410103", "410307"))

  selected_direct <- cr_select(
    year_data,
    length(unique(pop$year)) == 3
  )
  expect_named(selected_direct, "410103")
})

test_that("cr_select filters fbswicds by population year count and range", {
  year_data <- canregs
  for (i in seq_len(2L)) {
    years <- if (i == 1L) 2018:2020 else 2018:2022
    population <- year_data[[i]]$POP
    year_data[[i]]$POP <- do.call(
      rbind,
      lapply(years, function(year) {
        result <- population
        result$year <- as.character(year)
        result
      })
    )
  }
  year_fbsw <- count_canreg(year_data)

  selected_count <- cr_select(
    year_fbsw,
    length(unique(pop$year)) == 3
  )
  expect_named(selected_count, "410103")

  selected_range <- cr_select(
    year_fbsw,
    pop_year_range[1] >= 2018,
    pop_year_range[2] <= 2022
  )
  expect_named(selected_range, c("410103", "410307"))
})

test_that("cr_select derives calendar bounds from population period labels", {
  year_data <- canregs
  year_data[[1]]$POP$year <- "2003-2007"

  selected <- cr_select(
    year_data,
    pop_year_range[1] == 2003,
    pop_year_range[2] == 2007
  )

  expect_named(selected, "410103")
})

test_that("selection ignores missing matches and documents separate row semantics", {
  x <- structure(
    list(
      a = data.frame(year = c("2011", "2019"), cr = c(100, 1)),
      b = data.frame(year = c("2011", "2019"), cr = c(NA_real_, 1)),
      c = data.frame(year = NA_character_, cr = NA_real_)
    ),
    class = c("asrs", "list")
  )
  expect_named(cr_select(x, cr > 50), "a")
  expect_named(cr_select(x, year == "2019", cr > 50), "a")
  expect_length(cr_select(x, year == "2019" & cr > 50), 0L)
  expect_named(cr_select(x, is.na(cr)), c("b", "c"))
})

test_that("exclude uses registry codes and combines with index and conditions", {
  x <- canregs
  names(x) <- paste0("label", seq_along(x))
  codes <- vapply(x, function(z) z$regicode, character(1))
  expect_equal(cr_select(x, exclude = codes[1]), cr_select(x, index = -1))
  expect_equal(cr_select(x, exclude = codes[1:2]), cr_select(x, index = -(1:2)))
  expect_equal(
    cr_select(x, index = c(3, 1, 2), exclude = codes[1]),
    cr_select(x, index = c(3, 2))
  )
  expect_equal(
    cr_select(canregs, mi > 0.5, exclude = "411721"),
    structure(list(), names = character(), class = class(canregs))
  )
  expect_equal(cr_select(x, exclude = "unknown"), x)
  expect_equal(cr_select(x, exclude = character()), x)
  expect_equal(
    cr_select(x, exclude = as.numeric(codes[1])),
    cr_select(x, index = -1)
  )
  unnamed <- unname(x)
  expect_equal(
    cr_select(unnamed, exclude = codes[1]),
    cr_select(unnamed, index = -1)
  )
})

test_that("exclude works across supported collection classes", {
  inputs <- list(
    canregs,
    fbsws,
    create_asr(fbsws, collapse = FALSE),
    create_age_rate(fbsws, collapse = FALSE),
    summary(canregs, collapse = FALSE)
  )
  for (x in inputs) {
    code <- names(x)[1]
    expect_equal(cr_select(x, exclude = code), cr_select(x, index = -1))
    expect_s3_class(cr_select(x, exclude = names(x)), class(x)[1])
    expect_length(cr_select(x, exclude = names(x)), 0L)
  }
  x <- structure(
    list(a = data.frame(cr = 1), b = data.frame(cr = 2)),
    class = c("asrs", "list")
  )
  expect_named(cr_select(x, exclude = "a"), "b")
  expect_snapshot(error = TRUE, cr_select(canregs, exclude = NA_character_))
  expect_snapshot(error = TRUE, cr_select(canregs, exclude = list("410103")))
})

test_that("subset replaces index without changing selections", {
  expect_identical(
    cr_select(canregs, subset = 1:2),
    cr_select(canregs, index = 1:2)
  )
  expect_identical(
    cr_select(canregs, subset = names(canregs)[1]),
    cr_select(canregs, index = 1)
  )
  expect_identical(
    cr_select(canregs, subset = c(TRUE, FALSE, FALSE)),
    cr_select(canregs, index = 1)
  )
  expect_snapshot(error = TRUE, cr_select(canregs, subset = 1, index = 2))
})

test_that("annual selection requires conditions in the same year", {
  x <- canregs[1]
  class(x) <- class(canregs)
  registry <- x[[1]]
  fb <- registry$FBcases[rep(1L, 4), ]
  fb$inciden <- as.Date(c(
    "2020-06-01",
    "2020-06-01",
    "2021-06-01",
    "2021-06-01"
  ))
  fb$basi <- c(7, 7, 0, 0)
  sw <- registry$SWcases[1, ]
  sw$deathda <- as.Date("2021-06-01")
  population <- registry$POP
  population$year <- "2020"
  population2 <- population
  population2$year <- "2021"
  registry$FBcases <- fb
  registry$SWcases <- sw
  registry$POP <- rbind(population, population2)
  x[[1]] <- registry
  expect_length(
    cr_select(
      x,
      mv > 90,
      mi > 0.4,
      years = 2020:2021,
      by_year = TRUE,
      year_rule = "any"
    ),
    0
  )
  expect_identical(cr_select(x, mv > 90, years = 2020, by_year = TRUE), x)
  expect_length(cr_select(x, mv > 90, years = 2020:2021, by_year = TRUE), 0)
  expect_identical(
    cr_select(
      x,
      mv > 90,
      years = 2020:2021,
      by_year = TRUE,
      year_rule = "any"
    ),
    x
  )
  expect_length(cr_select(x, mv > 90, years = 2019:2020, by_year = TRUE), 0)
  expect_identical(
    cr_select(
      x,
      mv > 90,
      years = 2019:2020,
      by_year = TRUE,
      year_rule = "any"
    ),
    x
  )
  expect_identical(cr_select(x, mv == 50, years = 2020:2021), x)
  expect_length(cr_select(x, mi > 0, years = 2019, by_year = TRUE), 0)
  counted <- count_canreg(x)
  expect_identical(
    cr_select(counted, mv > 90, years = 2020, by_year = TRUE),
    counted
  )
  expect_length(
    cr_select(
      counted,
      mv > 90,
      mi > 0.4,
      years = 2020:2021,
      by_year = TRUE,
      year_rule = "any"
    ),
    0
  )
})

test_that("year selection validates scope and rejects unavailable information", {
  expect_snapshot(error = TRUE, cr_select(canregs, years = "2020-2021"))
  expect_snapshot(error = TRUE, cr_select(canregs, years = integer()))
  expect_snapshot(error = TRUE, cr_select(canregs, by_year = NA))
  expect_snapshot(
    error = TRUE,
    cr_select(canregs, by_year = TRUE, year_rule = "some")
  )
  expect_snapshot(
    error = TRUE,
    cr_select(structure(list(), class = "asrs"), years = 2021)
  )
  expect_snapshot(
    error = TRUE,
    cr_select(canregs, mi > 0 & n_pop_years > 0, years = 2021)
  )
  expect_snapshot(
    error = TRUE,
    cr_select(canregs, c(TRUE, FALSE), by_year = TRUE)
  )
  empty <- structure(list(), class = class(canregs))
  expect_identical(cr_select(empty, by_year = TRUE), empty)
  expect_identical(
    cr_select(canregs, n_pop_years > 0, years = 2021),
    cr_select(canregs, subset = 1:2)
  )
  expect_identical(
    cr_select(canregs, subset = 1, years = 2021),
    cr_select(canregs, index = 1)
  )
  x <- canregs[1]
  class(x) <- class(canregs)
  x[[1]]$FBcases <- x[[1]]$FBcases[0, ]
  expect_length(cr_select(x, mi > 0, by_year = TRUE), 0)
  expect_length(cr_select(x, mv > 0, by_year = TRUE), 0)
  x[[1]]$POP$year <- "2020-2021"
  expect_snapshot(error = TRUE, cr_select(x, by_year = TRUE))
})


test_that("year_match remains a compatible alias for year_rule", {
  expect_identical(
    cr_select(canregs, mi > 0.5, by_year = TRUE, year_rule = "any"),
    cr_select(canregs, mi > 0.5, by_year = TRUE, year_match = "any")
  )
  expect_snapshot(
    error = TRUE,
    cr_select(canregs, year_rule = "all", year_match = "any")
  )
})


test_that("population expression variables have one canonical spelling", {
  for (old in c("pop_n_years", "pop_year_min", "pop_year_max", "POP")) {
    expr <- rlang::new_quosure(rlang::sym(old), env = baseenv())
    failed <- tryCatch(cr_select(canregs, !!expr), error = function(cnd) cnd)
    expect_s3_class(failed, "error")
  }
  expect_identical(
    cr_select(canregs, n_pop_years >= 1),
    cr_select(canregs, length(pop_years) >= 1)
  )
})
