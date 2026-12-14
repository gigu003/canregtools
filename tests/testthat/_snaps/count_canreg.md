# missing population counts are reported and preserved in both strategies

    Code
      single <- count_canreg(registries[[1]], age_breaks = seq(0, 85, 5))
      batch <- count_canreg(registries, age_breaks = seq(0, 85, 5))
      individual <- count_canreg(registries, age_breaks = seq(0, 85, 5), strategy = "registry")

# source counting flattens members and adds repeated sources by default

    Code
      count_canreg(inputs, by_regicode = TRUE, sum_regicode = FALSE)
    Condition
      Error:
      ! Repeated source regicode: 410103 (members: 1, 2). Set `sum_regicode = TRUE` to add cases and population.

# source counting rejects unrecoverable populations and invalid options

    Code
      count_canreg(merged, by_regicode = TRUE)
    Condition
      Error:
      ! Cannot split `POP`: source regicode column is missing.

---

    Code
      count_canreg(canregs, by_regicode = NA)
    Condition
      Error:
      ! `by_regicode` must be TRUE or FALSE.

---

    Code
      count_canreg(canregs, sum_regicode = "yes")
    Condition
      Error:
      ! `sum_regicode` must be TRUE or FALSE.

# counting groups missing-population exclusions into one warning

    Code
      result <- count_canreg(inputs, drop_missing_pop = TRUE)
    Condition
      Warning:
      Excluded registry-years due to population data:
      Missing population, 2022 (2 registries): 410103, 410307.

# merged source filtering preserves the input counting unit

    Code
      count_canreg(small_canregs, drop_invalid_pop = NA)
    Condition
      Error:
      ! `drop_invalid_pop` must be TRUE or FALSE.

