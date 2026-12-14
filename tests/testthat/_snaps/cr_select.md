# exclude works across supported collection classes

    Code
      cr_select(canregs, exclude = NA_character_)
    Condition
      Error:
      ! `exclude` must be a character or numeric vector without missing values.

---

    Code
      cr_select(canregs, exclude = list("410103"))
    Condition
      Error:
      ! `exclude` must be a character or numeric vector without missing values.

# subset replaces index without changing selections

    Code
      cr_select(canregs, subset = 1, index = 2)
    Condition
      Error:
      ! Supply only one of `subset` and legacy `index`.

# year selection validates scope and rejects unavailable information

    Code
      cr_select(canregs, years = "2020-2021")
    Condition
      Error:
      ! Year selection requires four-digit calendar years; pooled periods are unsupported.

---

    Code
      cr_select(canregs, years = integer())
    Condition
      Error:
      ! `years` must not be empty.

---

    Code
      cr_select(canregs, by_year = NA)
    Condition
      Error:
      ! `by_year` must be TRUE or FALSE.

---

    Code
      cr_select(canregs, by_year = TRUE, year_rule = "some")
    Condition
      Error in `match.arg()`:
      ! 'arg' should be one of "all", "any"

---

    Code
      cr_select(structure(list(), class = "asrs"), years = 2021)
    Condition
      Error:
      ! Year-based selection currently supports only `canregs` and `fbswicds`.

---

    Code
      cr_select(canregs, mi > 0 & n_pop_years > 0, years = 2021)
    Condition
      Error:
      ! Use separate expressions for registry attributes, population coverage, and metrics.

---

    Code
      cr_select(canregs, c(TRUE, FALSE), by_year = TRUE)
    Condition
      Error:
      ! Year-based metric conditions must return one logical value per summary.

---

    Code
      cr_select(x, by_year = TRUE)
    Condition
      Error:
      ! Year selection requires four-digit calendar years; pooled periods are unsupported.

# year_match remains a compatible alias for year_rule

    Code
      cr_select(canregs, year_rule = "all", year_match = "any")
    Condition
      Error:
      ! Supply only one of `year_rule` and legacy `year_match`.

