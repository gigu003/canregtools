# Running tests

Run only the affected files during development:

```r
devtools::test(filter = "^create_age_rate$")
devtools::test(filter = "cr_merge|cr_reframe|count_canreg")
```

Run the complete suite before a release or changes to shared processing:

```r
results <- devtools::test()
timings <- as.data.frame(results)
by_file <- aggregate(real ~ file, timings, sum)
by_file[order(by_file$real, decreasing = TRUE), ]
```

`filter` matches test filenames without the `test-` prefix or `.R` suffix.
The normal full run and `R CMD check` still execute every test.

## Test data

- `canregs` and lazily generated `fbsws` retain the complete package examples
  for integration and classification tests.
- `small_fbsws` keeps all registries, both sexes, complete age schedules,
  selected cancer categories, and the original total rows. Use it for
  population coverage, warning, grouping and merge boundary tests.
- Total rows in `small_fbsws` retain the original complete counts. They are
  not the sum of its selected cancer categories. Tests of cancer
  classification or total construction must use the complete fixtures.
- `small_canregs` keeps four raw cases per sex and event for every source,
  retaining the original schemas and full population. `small_raw_counts`
  lazily counts it once for unchanged reference results.
- Reuse a fixture for unchanged reference results. Do not cache calls to the
  function or argument path being tested. Mutate only local copies.
- New fixtures should retain the edge cases required by the test, including
  missing population, optional components, and source identifiers.

## Benchmark the registry workflow

Run from the package root in a fresh R session. The input replicates the
bundled registries as distinct sources. Change `batch_repeats` to vary the
number of registries and keep the analysis configuration fixed between runs.
The retained-object sizes are useful for tracking summary growth. Measure peak
RSS separately with an OS profiler when investigating memory pressure.

```r
pkgload::load_all()
batch_repeats <- 10L
input <- rep(unclass(canregs), batch_repeats)
for (i in seq_along(input)) {
  input[[i]]$regicode <- sprintf("bench-%04d", i)
}
names(input) <- vapply(input, function(x) x$regicode, character(1))
class(input) <- class(canregs)

elapsed <- function(expr) {
  gc()
  unname(system.time(force(expr))[["elapsed"]])
}

c(
  check = elapsed(check_canregs(input)),
  count = elapsed(fbsw <- count_canreg(input)),
  asr = elapsed(create_asr(fbsw, year, sex, cancer)),
  quality = elapsed(create_quality(fbsw, year, sex, cancer)),
  age_rate = elapsed(create_age_rate(fbsw, year, sex, cancer))
)
c(
  raw_MiB = as.numeric(object.size(input)) / 1024^2,
  counted_MiB = as.numeric(object.size(fbsw)) / 1024^2,
  summary_rows = sum(vapply(fbsw, function(x) nrow(x$fbswicd), integer(1)))
)
```
