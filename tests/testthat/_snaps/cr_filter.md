# cr_filter validates fbswicd part names

    Code
      cr_filter(fbsws[[1]], year == "2021", part = "FBcases")
    Condition
      Error:
      ! Unsupported part name(s): FBcases

# character and explicit year expressions keep their semantics

    Code
      mixed <- cr_filter(data, year > 2012 | year == "2012-2016")
    Condition
      Warning:
      There was 1 warning in `dplyr::filter()`.
      i In argument: `|...`.
      Caused by warning:
      ! Numeric year comparison: period or invalid year labels treated as NA: 2012-2016
    Code
      numeric <- cr_filter(data, year %in% 2012:2019)
    Condition
      Warning:
      There was 1 warning in `dplyr::filter()`.
      i In argument: `(function (left, right, op, year_left) ...`.
      Caused by warning:
      ! Numeric year comparison: period or invalid year labels treated as NA: 2012-2016

# invalid population filtering removes whole years before ASR

    Code
      cr_filter(x, drop_invalid_pop = NA)
    Condition
      Error:
      ! `drop_invalid_pop` must be TRUE or FALSE.

# explicit years support registry-specific maps and preserve originals

    Code
      cr_filter(x, years = list(2020))
    Condition
      Error:
      ! A `years` list must have unique non-empty registry-code names.

---

    Code
      cr_filter(x, years = list(a = 2020, a = 2021))
    Condition
      Error:
      ! A `years` list must have unique non-empty registry-code names.

---

    Code
      cr_filter(x, years = NA)
    Condition
      Error:
      ! `years` entries must be vectors of four-digit calendar years without missing values.

---

    Code
      cr_filter(x, years = "2020-2021")
    Condition
      Error:
      ! `years` entries must be vectors of four-digit calendar years without missing values.

