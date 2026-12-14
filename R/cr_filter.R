#' Filter rows from canregtools objects
#'
#' @rdname cr_filter
#'
#' @param .data An object with class of `canreg`, `canregs`, `fbswicd`,
#'   `fbswicds`, or a data frame-like object.

#' @param ... Filtering conditions passed to [dplyr::filter()]. These
#'   conditions are applied to selected components when all variables in the
#'   expressions are available in that component. Direct comparisons of `year`
#'   with numeric values (including `%in%`) temporarily interpret single-year
#'   labels as integers. Character comparisons retain character semantics.
#'   Period or invalid labels become missing with a warning in numeric
#'   comparisons. The stored `year` column is not changed.
#' @param drop Drop specific cancer categories. Use `"total"` to remove total
#'   cancer categories and `"others"` to remove other/non-specific cancer
#'   categories when a selected component has a `cancer` column.
#' @param part A character vector specifying which components of `.data` to
#'   filter. For `canreg` objects, use one or more of `"FBcases"`, `"SWcases"`,
#'   `"SFcases"`, `"SF"`, or `"POP"`. For `fbswicd` objects, use one or more of `"fbswicd"`,
#'   `"sitemorp"`, `"pop"`, or `"exclude"`. Use `"all"` to filter all available
#'   components.
#' @param years Optional calendar-year vector applied to every registry, or a
#'   uniquely named list of year vectors keyed by `regicode`. Registries absent
#'   from the list are unchanged by this argument. An empty vector removes all
#'   years for the matching registry. Applied before `...` and population
#'   checks, only to components selected by `part`. Source incidence/death dates
#'   take precedence over existing year columns. Only single calendar years
#'   are supported, not pooled period labels. Supported for `canreg(s)` and
#'   `fbswicd(s)` objects. Additional expressions are combined with this filter.
#' @param drop_invalid_pop Logical, default `FALSE`. After other filters,
#'   remove entire years with absent, incomplete, non-finite, or non-positive
#'   age-specific population. Raw population must have a complete standard
#'   18- or 19-age-group schedule for each sex. Counted population is checked
#'   against its declared age levels. If male or female rows are present, both
#'   sexes are required. All year-bearing components are filtered, regardless
#'   of `part`, to keep cases and denominators aligned. Years absent from the
#'   population table are also removed. Other invalid population schemas error.
#' @param drop_missing_pop Logical. The default `FALSE` keeps years absent
#'   from the population table. If `TRUE`, after applying other conditions,
#'   filter selected case/summary components to the years in the resulting
#'   `POP` or `pop` table of each registry. `part` controls affected components.
#'   Use incidence year for `FBcases`, `SFcases` and `SF`, and death year for
#'   `SWcases`. Source dates `inciden` and `deathda` take precedence over an
#'   existing `year` column for population coverage, matching [count_canreg()].
#'   A `year` column is used when the relevant source date is unavailable.
#'   Rows with missing years are excluded. An empty population table removes
#'   all selected case/summary rows. Years with incomplete age groups remain.
#' @examples
#' # Apply the same years to every registry
#' cr_filter(canregs, years = 2020:2021)
#' # Apply different years by registry code; unlisted registries are retained
#' cr_filter(canregs, years = list("410103" = 2020:2021, "410307" = 2021))
#' # Remove whole years with unusable age-specific population before ASR
#' filtered <- cr_filter(canregs, drop_invalid_pop = TRUE)
#' counts <- count_canreg(filtered)
#' create_asr(counts, year, sex, cancer)
#' @return An object of the same class as `.data` (`canreg` or `canregs`) with
#'   the specified components filtered accordingly. The structure and component
#'   order are preserved.
#' @export
#'
cr_filter <- function(
  .data,
  ...,
  drop = c("none"),
  part = "all",
  drop_missing_pop = FALSE,
  drop_invalid_pop = FALSE,
  years = NULL
) {
  check_drop_missing_pop(drop_missing_pop)
  check_drop_invalid_pop(drop_invalid_pop)
  validate_filter_years(years)
  UseMethod("cr_filter", .data)
}

#' @rdname cr_filter
#' @method cr_filter canregs
#' @export
#'
cr_filter.canregs <- function(
  .data,
  ...,
  drop = c("none"),
  part = "all",
  drop_missing_pop = FALSE,
  drop_invalid_pop = FALSE,
  years = NULL
) {
  check_drop_missing_pop(drop_missing_pop)
  check_drop_invalid_pop(drop_invalid_pop)
  validate_filter_years(years)
  conds <- rlang::enquos(...)
  res <- purrr::map(
    .data,
    cr_filter,
    !!!conds,
    drop = drop,
    part = part,
    drop_missing_pop = drop_missing_pop,
    drop_invalid_pop = drop_invalid_pop,
    years = years
  ) |>
    compact()
  structure(
    res,
    class = class(.data)
  )
}

#' @rdname cr_filter
#' @method cr_filter canreg
#' @export
#'
cr_filter.canreg <- function(
  .data,
  ...,
  drop = c("none"),
  part = "all",
  drop_missing_pop = FALSE,
  drop_invalid_pop = FALSE,
  years = NULL
) {
  check_drop_missing_pop(drop_missing_pop)
  check_drop_invalid_pop(drop_invalid_pop)
  validate_filter_years(years)
  valid_parts <- dplyr::setdiff(names(.data), "regicode")
  part <- normalize_cr_filter_part(part, valid_parts)
  conds <- rlang::enquos(...)
  res <- filter_explicit_years(.data, years, part)
  expr_vars <- get_expr_vars(...)
  for (type in part) {
    added_year <- FALSE
    updated_part <- pluck(res, type)
    if (!is.data.frame(updated_part)) {
      next
    }
    if (type %in% c("FBcases", "SFcases", "SF")) {
      if ("year" %in% expr_vars && "year" %nin% names(updated_part)) {
        updated_part <- updated_part |>
          mutate(year = as.character(format(!!rlang::sym("inciden"), "%Y")))
        added_year <- TRUE
      }
    } else if (type == "SWcases") {
      if ("year" %in% expr_vars && "year" %nin% names(updated_part)) {
        updated_part <- updated_part |>
          mutate(year = as.character(format(!!rlang::sym("deathda"), "%Y")))
        added_year <- TRUE
      }
    }

    if (cr_filter_has_vars(updated_part, conds)) {
      res[[type]] <- updated_part |>
        filter_cr_year(conds) |>
        apply_cr_filter_drop(drop) |>
        remove_cr_filter_year(added_year)
    }
  }

  res <- filter_population_years(
    res,
    part,
    "POP",
    drop_missing_pop,
    warn = FALSE
  )
  if (drop_invalid_pop) {
    res <- filter_invalid_population_years(res, "POP")
  }
  case_parts <- intersect(c("FBcases", "SWcases"), names(res))
  followup_parts <- intersect(c("SFcases", "SF"), names(res))
  if (length(followup_parts) > 0L) {
    case_parts <- c(case_parts, followup_parts)
    empty <- !any(purrr::map_lgl(res[case_parts], has_rows))
  } else {
    empty <- length(case_parts) > 0L &&
      !all(purrr::map_lgl(res[case_parts], has_rows))
  }

  if (empty) {
    return(NULL)
  }

  structure(
    res,
    class = c("canreg", "list")
  )
}

#' @rdname cr_filter
#' @method cr_filter fbswicds
#' @export
#'
cr_filter.fbswicds <- function(
  .data,
  ...,
  drop = c("none"),
  part = "all",
  drop_missing_pop = FALSE,
  drop_invalid_pop = FALSE,
  years = NULL
) {
  check_drop_missing_pop(drop_missing_pop)
  check_drop_invalid_pop(drop_invalid_pop)
  validate_filter_years(years)
  conds <- rlang::enquos(...)
  res <- purrr::map(
    .data,
    cr_filter,
    !!!conds,
    drop = drop,
    part = part,
    drop_missing_pop = drop_missing_pop,
    drop_invalid_pop = drop_invalid_pop,
    years = years
  ) |>
    compact()
  structure(
    res,
    class = class(.data)
  )
}

#' @rdname cr_filter
#' @method cr_filter fbswicd
#' @export
#'
cr_filter.fbswicd <- function(
  .data,
  ...,
  drop = c("none"),
  part = "all",
  drop_missing_pop = FALSE,
  drop_invalid_pop = FALSE,
  years = NULL
) {
  check_drop_missing_pop(drop_missing_pop)
  check_drop_invalid_pop(drop_invalid_pop)
  validate_filter_years(years)
  valid_parts <- dplyr::setdiff(names(.data), "regicode")
  part <- normalize_cr_filter_part(part, valid_parts)
  conds <- rlang::enquos(...)
  expr_vars <- get_expr_vars(...)
  res <- filter_explicit_years(.data, years, part)

  for (type in part) {
    updated_part <- purrr::pluck(res, type)
    if (!is.data.frame(updated_part)) {
      next
    }
    if (cr_filter_has_vars(updated_part, conds)) {
      res[[type]] <- updated_part |>
        filter_cr_year(conds) |>
        apply_cr_filter_drop(drop)
    } else if (length(expr_vars) == 0) {
      res[[type]] <- updated_part |>
        apply_cr_filter_drop(drop)
    }
  }

  res <- filter_population_years(
    res,
    part,
    "pop",
    drop_missing_pop,
    warn = FALSE
  )
  if (drop_invalid_pop) {
    res <- filter_invalid_population_years(res, "pop")
  }
  if (!has_rows(res[["fbswicd"]])) {
    return(NULL)
  }

  structure(
    res,
    class = c("fbswicd", "list")
  )
}

#' @rdname cr_filter
#' @method cr_filter asrs
#' @export
#'
cr_filter.asrs <- function(
  .data,
  ...,
  drop = c("none"),
  drop_missing_pop = FALSE,
  drop_invalid_pop = FALSE,
  years = NULL
) {
  check_drop_missing_pop(drop_missing_pop)
  check_drop_invalid_pop(drop_invalid_pop)
  validate_filter_years(years)
  if (drop_missing_pop || drop_invalid_pop) {
    stop(
      "Population-year filtering requires registry data with a population table.",
      call. = FALSE
    )
  }
  if (!is.null(years)) {
    stop("`years` requires canreg(s) or fbswicd(s) data.", call. = FALSE)
  }
  conds <- rlang::enquos(...)
  res <- purrr::map(
    .data,
    cr_filter,
    !!!conds,
    drop = drop
  )
  structure(
    res,
    class = class(.data)
  )
}

#' @rdname cr_filter
#' @method cr_filter age_rates
#' @export
#'
cr_filter.age_rates <- cr_filter.asrs

#' @rdname cr_filter
#' @method cr_filter qualities
#' @export
#'
cr_filter.qualities <- cr_filter.asrs

#' @rdname cr_filter
#' @method cr_filter default
#' @export
#'
cr_filter.default <- function(
  .data,
  ...,
  drop = c("none"),
  drop_missing_pop = FALSE,
  drop_invalid_pop = FALSE,
  years = NULL
) {
  check_drop_missing_pop(drop_missing_pop)
  check_drop_invalid_pop(drop_invalid_pop)
  validate_filter_years(years)
  if (drop_missing_pop || drop_invalid_pop) {
    stop(
      "Population-year filtering requires registry data with a population table.",
      call. = FALSE
    )
  }
  if (!is.null(years)) {
    stop("`years` requires canreg(s) or fbswicd(s) data.", call. = FALSE)
  }
  conds <- rlang::enquos(...)
  res <- filter_cr_year(.data, conds)
  if ("total" %in% drop & "cancer" %in% colnames(.data)) {
    res <- drop_total(res)
  }
  if ("others" %in% drop & "cancer" %in% colnames(.data)) {
    res <- drop_others(res)
  }
  structure(
    res,
    class = class(.data)
  )
}

#' Normalize `part` argument for cr_filter methods
#'
#' @noRd
normalize_cr_filter_part <- function(part, valid_parts) {
  if (length(part) == 0) {
    stop("`part` must not be empty.", call. = FALSE)
  }
  if ("all" %in% part) {
    if (length(part) > 1) {
      stop(
        '`part = "all"` cannot be combined with other part names.',
        call. = FALSE
      )
    }
    return(valid_parts)
  }
  if (any(!part %in% valid_parts)) {
    stop(
      "Unsupported part name(s): ",
      paste(part[!part %in% valid_parts], collapse = ", "),
      call. = FALSE
    )
  }
  part
}

#' Apply `drop` argument to a filtered component
#'
#' @noRd
apply_cr_filter_drop <- function(x, drop = c("none")) {
  if ("total" %in% drop & "cancer" %in% colnames(x)) {
    x <- drop_total(x)
  }
  if ("others" %in% drop & "cancer" %in% colnames(x)) {
    x <- drop_others(x)
  }
  x
}

#' Remove temporary year column when cr_filter added it
#'
#' @noRd
remove_cr_filter_year <- function(x, added_year = FALSE) {
  if (isTRUE(added_year)) {
    x <- dplyr::select(x, -dplyr::any_of("year"))
  }
  x
}

# Rewrite only direct year comparisons, preserving each condition's environment.
filter_cr_year <- function(data, conds) {
  conds <- lapply(conds, function(cond) {
    rlang::quo_set_expr(cond, rewrite_cr_year(rlang::quo_get_expr(cond)))
  })
  dplyr::filter(data, !!!conds)
}

is_cr_year <- function(expr) {
  identical(expr, quote(year)) ||
    identical(expr, quote(.data$year)) ||
    identical(expr, quote(.data[["year"]]))
}

rewrite_cr_year <- function(expr) {
  if (!is.call(expr)) {
    return(expr)
  }
  if (!is.symbol(expr[[1]])) {
    return(expr)
  }
  op <- as.character(expr[[1]])
  if (
    length(op) != 1L ||
      op %in% c("quote", "substitute", "expression", "function", "~")
  ) {
    return(expr)
  }
  if (
    length(expr) == 3L && op %in% c(">", ">=", "<", "<=", "==", "!=", "%in%")
  ) {
    left <- is_cr_year(expr[[2]])
    right <- is_cr_year(expr[[3]])
    if (xor(left, right)) {
      return(rlang::call2(compare_cr_year, expr[[2]], expr[[3]], op, left))
    }
  }
  for (i in seq_along(expr)[-1L]) {
    if (!rlang::is_missing(expr[[i]])) {
      expr[[i]] <- rewrite_cr_year(expr[[i]])
    }
  }
  expr
}

compare_cr_year <- function(left, right, op, year_left) {
  years <- if (year_left) left else right
  other <- if (year_left) right else left
  if (is.numeric(other) && (is.character(years) || is.factor(years))) {
    labels <- trimws(as.character(years))
    invalid <- !is.na(labels) & !grepl("^[0-9]{4}$", labels)
    if (any(invalid)) {
      warning(
        "Numeric year comparison: period or invalid year labels treated as NA: ",
        paste(unique(labels[invalid]), collapse = ", "),
        call. = FALSE
      )
    }
    labels[invalid] <- NA_character_
    years <- as.integer(labels)
    if (year_left) left <- years else right <- years
  }
  do.call(op, list(left, right))
}


cr_filter_has_vars <- function(data, conds) {
  all(vapply(
    conds,
    function(cond) {
      vars <- setdiff(all.vars(rlang::quo_get_expr(cond)), c(".data", ".env"))
      missing <- setdiff(vars, names(data))
      if ("year" %in% missing) {
        return(FALSE)
      }
      all(rlang::env_has(rlang::quo_get_env(cond), missing, inherit = TRUE))
    },
    logical(1)
  ))
}

validate_filter_years <- function(years) {
  if (is.null(years)) {
    return(invisible(NULL))
  }
  validate_vector <- function(value) {
    if (
      !(is.numeric(value) || is.character(value)) ||
        !is.null(dim(value)) ||
        anyNA(value) ||
        any(!grepl("^[0-9]{4}$", as.character(value)))
    ) {
      stop(
        "`years` entries must be vectors of four-digit calendar years without missing values.",
        call. = FALSE
      )
    }
  }
  if (is.list(years)) {
    keys <- names(years)
    if (
      length(years) > 0L &&
        (is.null(keys) ||
          anyNA(keys) ||
          any(!nzchar(keys)) ||
          anyDuplicated(keys))
    ) {
      stop(
        "A `years` list must have unique non-empty registry-code names.",
        call. = FALSE
      )
    }
    invisible(lapply(years, validate_vector))
  } else {
    validate_vector(years)
  }
}

filter_explicit_years <- function(x, years, parts) {
  if (is.null(years)) {
    return(x)
  }
  if (is.list(years)) {
    code <- as.character(x$regicode)
    if (length(code) != 1L || is.na(code)) {
      stop(
        "A named `years` list requires one registry code per element.",
        call. = FALSE
      )
    }
    if (!code %in% names(years)) {
      return(x)
    }
    years <- years[[code]]
  }
  years <- as.character(years)
  for (part in parts) {
    data <- x[[part]]
    if (!is.data.frame(data) || nrow(data) == 0L) {
      next
    }
    if (
      !"year" %in% names(data) &&
        !part %in% c("FBcases", "SWcases", "SFcases", "SF")
    ) {
      next
    }
    labels <- component_years(data, part)
    if (any(!is.na(labels) & !grepl("^[0-9]{4}$", labels))) {
      stop(
        "`years` cannot filter pooled periods or invalid year labels.",
        call. = FALSE
      )
    }
    x[[part]] <- data[!is.na(labels) & labels %in% years, , drop = FALSE]
  }
  x
}
