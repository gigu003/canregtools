#' Select elements from objects with class `"canregs"`, or `"fbswicds"`
#'
#' @description
#' This function allows you to select specific elements from objects of class
#' 'canregs', 'fbswicds', or 'asrs' based on provided indices, logical
#' conditions, or expressions. The selected elements are returned while
#' preserving the class of the input object.
#'
#' @rdname cr_select
#' @param data An object of class 'canregs', 'fbswicds', or 'asrs' from which
#'        elements will be selected.
#' @param ... Optional conditions or expressions used to filter elements within
#'        the list or data frame. Conditions are evaluated for each element of
#'        the input object. Population expressions for `canregs` and `fbswicds`
#'        use four built-in variables: `pop` (the original population table),
#'        `pop_years` (sorted unique non-missing year labels), `n_pop_years`
#'        (number of those labels), and `pop_year_range` (minimum and maximum
#'        calendar-year bounds). Use `pop_year_range[1]` and `[2]` for the lower
#'        and upper bounds. Period labels such as `"2003-2007"` contribute 2003
#'        and 2007 to the bounds but count as one label. For example, use
#'        `all(pop_years %in% as.character(2018:2022))` to require all population
#'        year labels to fall within 2018--2022.
#' @details Selection keeps entire registry elements, including all their
#'   original years. Use [cr_filter()] to remove rows inside each registry.
#'   `subset` and `exclude` are applied before expression evaluation.
#'
#'   Without year-based evaluation, each comma-separated condition must have
#'   at least one non-missing match; different rows may satisfy different
#'   conditions. Combine conditions with `&` to require a match on the same row.
#'
#'   Supplying `years` restricts the data used to calculate selection metrics.
#'   With `by_year = FALSE`, metrics are recalculated from the pooled records,
#'   not averaged from annual rates. With `by_year = TRUE`, every metric
#'   expression must hold on the same annual summary, then `year_rule` combines
#'   the annual results. Only `canregs` and `fbswicds` support year evaluation.
#'   Write registry-attribute, population-coverage, and metric conditions as
#'   separate comma-separated expressions. Year-based metric expressions must
#'   return one logical value per summary.
#'
#'   A requested year absent from the registry fails; a missing or non-finite
#'   metric comparison does not count as a match. No evaluable years means no
#'   match. With `years = NULL`, each registry uses its own available years,
#'   which may differ between registries.
#'
#'   Population variables always describe the original population table,
#'   independently of `years`. `pop_years` is an expression variable, not a
#'   function argument. Use membership, `setequal()`, or range expressions to
#'   specify population coverage. Removed aliases `POP`, `pop_n_years`,
#'   `pop_year_min`, and `pop_year_max` are not provided.
#' @param subset A vector of indices specifying the elements to
#'      select. This can be a character vector (matching element names), a
#'      numeric vector (specifying positions), or a logical vector
#'      (indicating inclusion). `NULL` selects all elements. Character values
#'      match list names, whereas `exclude` matches registry codes.
#' @param index Legacy alias for `subset`. Supply only one of these arguments.
#' @param years Optional vector of four-digit calendar years used to calculate
#'   selection metrics. Non-consecutive years are allowed. The returned
#'   registries retain all their original data. Supported for `canregs` and
#'   `fbswicds`; pooled period labels cannot be evaluated as individual years.
#' @param by_year Calculate metrics separately for each year. Defaults to
#'   `FALSE`, which pools the selected years before calculating metrics.
#' @param year_match Legacy alias for `year_rule`. Supply only one of these.
#' @param year_rule In annual mode, require all years (`"all"`, the default)
#'   or at least one year (`"any"`) to meet every metric condition on the same
#'   annual summary. Missing requested years and non-finite metrics fail.
#'   With `years = NULL`, use each registry's available years. Ignored when
#'   `by_year = FALSE`. Population coverage expressions refer to original data.
#' @param exclude Registry codes to exclude, supplied as a character or numeric
#'   vector. Exclusion is applied after `subset` and before conditions. Codes
#'   match each element's `regicode` when available, otherwise its list name.
#'   If a table contains multiple registry codes, any match excludes that
#'   entire element. Unknown codes are ignored. Defaults to `NULL`.
#' @return An object of the same class as the input object, containing only the
#'         selected elements that meet the specified indices or conditions.
#'
#' @export
#'
cr_select <- function(
  data,
  ...,
  subset = NULL,
  exclude = NULL,
  years = NULL,
  by_year = FALSE,
  year_rule = c("all", "any"),
  index = NULL,
  year_match = NULL
) {
  UseMethod("cr_select", data)
}

#' @rdname cr_select
#' @method cr_select canregs
#' @export
#' @examples
#' data("canregs")
#' # Select registries with M/I greater than 0.5
#' canregs_mi <- cr_select(canregs, mi > 0.5)
#' # Exclude one or several registry codes
#' cr_select(canregs, exclude = "410103")
#' cr_select(canregs, exclude = c("410103", "410307"))
#' # Select registries with population data for exactly three years
#' canregs_three_years <- cr_select(canregs, n_pop_years == 3)
#' # Require population to cover every specified year (extra years allowed)
#' cr_select(canregs, all(as.character(2018:2022) %in% pop_years))
#' # Require exactly these population year labels
#' cr_select(canregs, setequal(pop_years, as.character(2018:2022)))
#' # Select registries whose population years are all within 2018--2022
#' canregs_period <- cr_select(
#'   canregs,
#'   all(pop_years %in% as.character(2018:2022))
#' )
#' # Select by position or list name
#' cr_select(canregs, subset = 1:2)
#' # Population bounds include the endpoints of pooled period labels
#' cr_select(canregs, pop_year_range[1] >= 2018, pop_year_range[2] <= 2022)
#' # Recalculate pooled metrics using only the specified years
#' cr_select(canregs, mi > 0.5, years = 2020:2021)
#' # Require all specified years to satisfy both annual conditions
#' cr_select(canregs, inci > 250, mort < 200,
#'   years = 2020:2021, by_year = TRUE, year_rule = "all")
#' # Keep a registry if at least one year satisfies all conditions
#' cr_select(canregs, mi > 0.5, mv > 70,
#'   years = 2020:2021, by_year = TRUE, year_rule = "any")
#' # The original population data can also be used directly
#' canregs_three_years <- cr_select(
#'   canregs,
#'   length(unique(pop$year)) == 3
#' )
#'
cr_select.canregs <- function(
  data,
  ...,
  subset = NULL,
  exclude = NULL,
  years = NULL,
  by_year = FALSE,
  year_rule = c("all", "any"),
  index = NULL,
  year_match = NULL
) {
  if (!missing(subset) && !missing(index)) {
    stop("Supply only one of `subset` and legacy `index`.", call. = FALSE)
  }
  selection <- if (!missing(index)) index else subset
  if (is.null(selection)) {
    selection <- seq_along(data)
  }
  data_index <- select_registry_index(data, selection, exclude)
  if (!missing(year_rule) && !missing(year_match)) {
    stop(
      "Supply only one of `year_rule` and legacy `year_match`.",
      call. = FALSE
    )
  }
  if (!missing(year_match)) {
    year_rule <- year_match
  }
  year_rule <- match.arg(year_rule, c("all", "any"))
  if (!is.logical(by_year) || length(by_year) != 1L || is.na(by_year)) {
    stop("`by_year` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.null(years) || by_year) {
    return(select_registry_years(
      data_index,
      rlang::enquos(...),
      years,
      by_year,
      year_rule
    ))
  }

  conds <- rlang::enquos(...)
  if (length(conds) == 0) {
    return(data_index)
  }
  vars <- get_expr_vars(!!!conds)
  if (all(vars %in% tidy_var_maps[["reframe"]][["code"]])) {
    isnot <- check_reframe_expr(names(data_index), !!!conds)
    res <- data_index[isnot]
  } else if (length(conds) > 0) {
    summ <- if (population_only_conditions(vars)) {
      rep(list(list()), length(data_index))
    } else {
      purrr::map(data_index, summary_for_selection)
    }
    keep <- purrr::map2_lgl(
      data_index,
      summ,
      select_population_conditions,
      pop_name = "POP",
      conds = conds
    )
    res <- data_index[keep]
  }
  structure(compact(res), class = class(data))
}

#' @rdname cr_select
#' @method cr_select asrs
#' @export
cr_select.asrs <- function(
  data,
  ...,
  subset = NULL,
  exclude = NULL,
  years = NULL,
  by_year = FALSE,
  year_rule = c("all", "any"),
  index = NULL,
  year_match = NULL
) {
  if (!missing(subset) && !missing(index)) {
    stop("Supply only one of `subset` and legacy `index`.", call. = FALSE)
  }
  selection <- if (!missing(index)) index else subset
  if (is.null(selection)) {
    selection <- seq_along(data)
  }
  data_index <- select_registry_index(data, selection, exclude)
  if (!missing(year_rule) && !missing(year_match)) {
    stop(
      "Supply only one of `year_rule` and legacy `year_match`.",
      call. = FALSE
    )
  }
  if (!missing(year_match)) {
    year_rule <- year_match
  }
  year_rule <- match.arg(year_rule, c("all", "any"))
  if (!is.logical(by_year) || length(by_year) != 1L || is.na(by_year)) {
    stop("`by_year` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.null(years) || by_year) {
    return(select_registry_years(
      data_index,
      rlang::enquos(...),
      years,
      by_year,
      year_rule
    ))
  }
  conds <- rlang::enquos(...)
  if (length(conds) == 0) {
    return(data_index)
  }

  vars <- get_expr_vars(!!!conds)
  if (all(vars %in% tidy_var_maps[["reframe"]][["code"]])) {
    isnot <- check_reframe_expr(names(data_index), !!!conds)
    res <- data_index[isnot]
  } else if (length(conds) > 0) {
    res <- purrr::keep(data_index, check_conds, !!!conds)
  }
  structure(compact(res), class = class(data))
}

#' @rdname cr_select
#' @method cr_select age_rates
#' @export
cr_select.age_rates <- cr_select.asrs

#' @rdname cr_select
#' @method cr_select fbswicds
#' @export
#' @examples
#' # Select elements from obejct with class of `fbswicds`
#' fbsws <- count_canreg(canregs)
#' # Select elements which `inci` greater than 250 per 100000 population
#' fbsws_inci <- cr_select(fbsws, inci > 250)
#'
cr_select.fbswicds <- function(
  data,
  ...,
  subset = NULL,
  exclude = NULL,
  years = NULL,
  by_year = FALSE,
  year_rule = c("all", "any"),
  index = NULL,
  year_match = NULL
) {
  if (!missing(subset) && !missing(index)) {
    stop("Supply only one of `subset` and legacy `index`.", call. = FALSE)
  }
  selection <- if (!missing(index)) index else subset
  if (is.null(selection)) {
    selection <- seq_along(data)
  }
  data_index <- select_registry_index(data, selection, exclude)
  if (!missing(year_rule) && !missing(year_match)) {
    stop(
      "Supply only one of `year_rule` and legacy `year_match`.",
      call. = FALSE
    )
  }
  if (!missing(year_match)) {
    year_rule <- year_match
  }
  year_rule <- match.arg(year_rule, c("all", "any"))
  if (!is.logical(by_year) || length(by_year) != 1L || is.na(by_year)) {
    stop("`by_year` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.null(years) || by_year) {
    return(select_registry_years(
      data_index,
      rlang::enquos(...),
      years,
      by_year,
      year_rule
    ))
  }

  conds <- rlang::enquos(...)
  if (length(conds) == 0) {
    return(data_index)
  }
  vars <- get_expr_vars(!!!conds)
  if (all(vars %in% tidy_var_maps[["reframe"]][["code"]])) {
    isnot <- check_reframe_expr(names(data_index), !!!conds)
    res <- data_index[isnot]
  } else if (length(conds) > 0) {
    qua <- if (population_only_conditions(vars)) {
      rep(list(list()), length(data_index))
    } else {
      create_quality(data_index, collapse = FALSE)
    }
    keep <- purrr::map2_lgl(
      data_index,
      qua,
      select_population_conditions,
      pop_name = "pop",
      conds = conds
    )
    res <- data_index[keep]
  }
  structure(compact(res), class = class(data))
}

#' @rdname cr_select
#' @method cr_select summaries
#' @export
#' @examples
#' # Select elements from object with class of `summaries`
#' summ <- summary(canregs, collapse = FALSE)
#' # Select elements for whcih `mi` greater than 0.5
#' summ_mi <- cr_select(summ, mi > 0.5)
#' names(summ_mi)
#'
cr_select.summaries <- function(
  data,
  ...,
  subset = NULL,
  exclude = NULL,
  years = NULL,
  by_year = FALSE,
  year_rule = c("all", "any"),
  index = NULL,
  year_match = NULL
) {
  if (!missing(subset) && !missing(index)) {
    stop("Supply only one of `subset` and legacy `index`.", call. = FALSE)
  }
  selection <- if (!missing(index)) index else subset
  if (is.null(selection)) {
    selection <- seq_along(data)
  }
  data_index <- select_registry_index(data, selection, exclude)
  if (!missing(year_rule) && !missing(year_match)) {
    stop(
      "Supply only one of `year_rule` and legacy `year_match`.",
      call. = FALSE
    )
  }
  if (!missing(year_match)) {
    year_rule <- year_match
  }
  year_rule <- match.arg(year_rule, c("all", "any"))
  if (!is.logical(by_year) || length(by_year) != 1L || is.na(by_year)) {
    stop("`by_year` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.null(years) || by_year) {
    return(select_registry_years(
      data_index,
      rlang::enquos(...),
      years,
      by_year,
      year_rule
    ))
  }
  conds <- rlang::enquos(...)
  if (length(conds) == 0) {
    return(data_index)
  }
  res <- purrr::keep(data_index, check_conds, !!!conds)
  structure(
    res,
    class = class(data)
  )
}

#' Check if all conditions are met by any row in the data
#'
#' @param x A data frame-like object.
#' @param ... One or more conditions (expressions) to evaluate in `x`.
#'
#' @returns `TRUE` if every condition is satisfied by at least one row in `x`,
#'    `FALSE` otherwise.
#'
#' @noRd
check_conds <- function(x, ...) {
  conds <- rlang::enquos(...)
  all_conds <- purrr::map_lgl(conds, function(cond) {
    any(rlang::eval_tidy(cond, data = x), na.rm = TRUE)
  })
  all(all_conds)
}

#' Check if the data frame has rows after filtering
#'
#' Applies given conditions to filter a data frame and checks whether any
#' rows remain.
#'
#' @param x A data frame to check.
#' @param ... Conditions passed to dplyr::filter for subsetting the data.
#'
#' @return Logical. Returns TRUE if any rows remain after filtering;
#'    FALSE otherwise.
#' @noRd
has_rows <- function(x, ...) {
  sel_df <- dplyr::filter(x, !!!rlang::enquos(...))
  nrow(sel_df) > 0
}

#' Build data used by population-year selection expressions
#'
#' @param x A canreg or fbswicd object.
#' @param metrics A summary list or a list of quality-indicator columns.
#' @param pop_name Name of the population component in `x`.
#' @param conds A list of quosured selection conditions.
#' @return Logical scalar indicating whether `x` meets all conditions.
#' @noRd
select_population_conditions <- function(x, metrics, pop_name, conds) {
  pop <- x[[pop_name]]
  years <- if (is.data.frame(pop) && "year" %in% names(pop)) {
    sort(unique(as.character(pop[["year"]][!is.na(pop[["year"]])])))
  } else {
    character()
  }
  year_bounds <- population_year_bounds(years)
  year_range <- if (length(year_bounds) > 0L) {
    range(year_bounds)
  } else {
    c(NA_integer_, NA_integer_)
  }

  metrics <- if (is.data.frame(metrics)) as.list(metrics) else unclass(metrics)
  eval_data <- c(
    metrics,
    list(
      pop = pop,
      pop_years = years,
      n_pop_years = length(years),
      pop_year_range = year_range
    )
  )
  check_conds(eval_data, !!!conds)
}

population_year_bounds <- function(labels) {
  labels <- trimws(as.character(labels))
  valid_format <- grepl("^[0-9]{4}(?:-[0-9]{4})?$", labels)
  starts <- suppressWarnings(as.integer(substr(labels, 1L, 4L)))
  ends <- starts
  has_end <- nchar(labels) == 9L
  ends[has_end] <- suppressWarnings(as.integer(substr(labels[has_end], 6L, 9L)))
  valid <- valid_format & !is.na(starts) & !is.na(ends) & starts <= ends
  c(starts[valid], ends[valid])
}


select_registry_index <- function(data, index, exclude) {
  selected <- structure(data[index], class = class(data))
  if (is.null(exclude) || length(exclude) == 0L) {
    return(selected)
  }
  if (
    !(is.character(exclude) || is.numeric(exclude)) ||
      !is.null(dim(exclude)) ||
      anyNA(exclude)
  ) {
    stop(
      "`exclude` must be a character or numeric vector without missing values.",
      call. = FALSE
    )
  }
  exclude <- as.character(exclude)
  keep <- vapply(
    seq_along(selected),
    function(i) {
      element <- selected[[i]]
      codes <- if (is.list(element)) element[["regicode"]] else NULL
      if (is.null(codes) || length(codes) == 0L) {
        codes <- names(selected)[i]
      }
      !any(as.character(codes) %in% exclude)
    },
    logical(1)
  )
  structure(selected[keep], class = class(data))
}

population_only_conditions <- function(vars) {
  population_vars <- c(
    "pop",
    "pop_years",
    "n_pop_years",
    "pop_year_range"
  )
  quality_vars <- c(
    "rks",
    "fbs",
    "inci",
    "sws",
    "mort",
    "mi",
    "mv",
    "dco",
    "ub",
    "sub",
    "mvs",
    "ids",
    "mult",
    "death",
    "ex"
  )
  any(vars %in% population_vars) && !any(vars %in% quality_vars)
}

selection_calendar_years <- function(years) {
  labels <- as.character(years)
  if (anyNA(labels) || any(!grepl("^[0-9]{4}$", labels))) {
    stop(
      "Year selection requires four-digit calendar years; pooled periods are unsupported.",
      call. = FALSE
    )
  }
  sort(unique(labels))
}

selection_year_slice <- function(x, years) {
  parts <- if (inherits(x, "canreg")) {
    c("FBcases", "SWcases", "POP")
  } else {
    c("fbswicd", "sitemorp", "pop", "exclude")
  }
  for (part in parts) {
    data <- x[[part]]
    if (!is.data.frame(data)) {
      next
    }
    if (nrow(data) == 0L) {
      next
    }
    labels <- component_years(data, part)
    x[[part]] <- data[!is.na(labels) & labels %in% years, , drop = FALSE]
  }
  x
}

select_registry_years <- function(data, conds, years, by_year, year_rule) {
  if (!inherits(data, c("canregs", "fbswicds"))) {
    stop(
      "Year-based selection currently supports only `canregs` and `fbswicds`.",
      call. = FALSE
    )
  }
  if (!is.null(years)) {
    years <- selection_calendar_years(years)
    if (length(years) == 0L) stop("`years` must not be empty.", call. = FALSE)
  }
  codes <- tidy_var_maps[["reframe"]][["code"]]
  attribute_conditions <- vapply(
    conds,
    function(cond) {
      vars <- all.vars(rlang::get_expr(cond))
      length(vars) > 0L && all(vars %in% codes)
    },
    logical(1)
  )
  population_conditions <- vapply(
    conds,
    function(cond) {
      population_only_conditions(all.vars(rlang::get_expr(cond)))
    },
    logical(1)
  )
  metric_conditions <- conds[!attribute_conditions & !population_conditions]
  forbidden <- c(
    codes,
    "pop",
    "pop_years",
    "n_pop_years",
    "pop_year_range"
  )
  if (
    any(vapply(
      metric_conditions,
      function(cond) {
        any(all.vars(rlang::get_expr(cond)) %in% forbidden)
      },
      logical(1)
    ))
  ) {
    stop(
      "Use separate expressions for registry attributes, population coverage, and metrics.",
      call. = FALSE
    )
  }
  if (any(attribute_conditions)) {
    keep <- check_reframe_expr(names(data), !!!conds[attribute_conditions])
    data <- structure(data[keep], class = class(data))
  }
  pop_name <- if (inherits(data, "canregs")) "POP" else "pop"
  keep <- vapply(
    data,
    function(x) {
      if (
        any(population_conditions) &&
          !select_population_conditions(
            x,
            list(),
            pop_name,
            conds[population_conditions]
          )
      ) {
        return(FALSE)
      }
      available <- population_years(x[[pop_name]])
      case_part <- if (pop_name == "POP") c("FBcases", "SWcases") else "fbswicd"
      for (part in case_part) {
        labels <- component_years(x[[part]], part)
        available <- union(available, labels[!is.na(labels)])
      }
      available <- selection_calendar_years(available)
      target <- if (is.null(years)) available else years
      if (length(target) == 0L) {
        return(FALSE)
      }
      evaluate <- function(period) {
        if (!all(period %in% available)) {
          return(FALSE)
        }
        if (length(metric_conditions) == 0L) {
          return(TRUE)
        }
        sliced <- selection_year_slice(x, period)
        metrics <- if (pop_name == "POP") {
          unclass(summary_for_selection(sliced))
        } else {
          as.list(create_quality(sliced))
        }
        metrics <- lapply(metrics, function(value) {
          if (is.numeric(value)) {
            value[!is.finite(value)] <- NA_real_
          }
          value
        })
        results <- lapply(metric_conditions, function(cond) {
          result <- rlang::eval_tidy(cond, data = metrics)
          if (!is.logical(result) || length(result) != 1L) {
            stop(
              "Year-based metric conditions must return one logical value per summary.",
              call. = FALSE
            )
          }
          isTRUE(result)
        })
        all(unlist(results))
      }
      if (!by_year) {
        return(evaluate(target))
      }
      passed <- vapply(target, evaluate, logical(1))
      if (year_rule == "all") all(passed) else any(passed)
    },
    logical(1)
  )
  structure(data[keep], class = class(data))
}
