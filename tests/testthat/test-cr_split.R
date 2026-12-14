test_that("raw and counted objects round trip through registry groups", {
  for (input in list(small_canregs, small_fbsws)) {
    merged <- cr_merge(input)
    split <- cr_split(merged)
    expect_s3_class(split, class(input)[1])
    expect_setequal(names(split), names(input))
    expect_equal(cr_merge(split), merged)
  }
})

test_that("population-only sources and single registries retain list classes", {
  input <- small_canregs[1:2] |> structure(class = class(small_canregs))
  input[[2]]$FBcases <- input[[2]]$FBcases[FALSE, ]
  input[[2]]$SWcases <- input[[2]]$SWcases[FALSE, ]
  split <- cr_split(cr_merge(input))
  expect_equal(nrow(split[[2]]$FBcases), 0L)
  expect_equal(nrow(split[[2]]$POP), nrow(input[[2]]$POP))
  expect_s3_class(cr_split(input[[1]]), "canregs")
  expect_s3_class(cr_split(small_fbsws[[1]]), "fbswicds")
  merged <- cr_merge(input)
  merged$POP$regicode <- NULL
  expect_snapshot(error = TRUE, cr_split(merged))
})

test_that("counted summaries split at the existing summary grain", {
  reframed <- cr_reframe(
    small_fbsws,
    strat = c("province", "area_type", "registry")
  )
  merged <- cr_merge(reframed)
  merged$exclude <- NULL
  split <- cr_split(merged)
  expect_setequal(names(split), names(reframed))
  for (code in names(split)) {
    expect_identical(split[[code]]$regicode, code)
    expect_equal(split[[code]]$pop, merged$pop[merged$pop$regicode == code, ])
  }
})

test_that("aggregate exclusions are retained for a single summary group", {
  group <- cr_reframe(small_fbsws, strat = "province")
  split <- cr_split(group)
  expect_named(split, group$regicode)
  expect_identical(split[[1]]$exclude, group$exclude)
  expect_identical(split[[1]]$source_regicodes, group$source_regicodes)
})
