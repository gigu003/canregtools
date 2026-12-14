#' Check registry data completeness before counting
#'
#' Inspect all registries without changing the input or stopping at the first
#' data problem. Checks table availability, population schedules and counts,
#' and population coverage of case years. Case records are not validated.
#'
#' @param x A `canreg` or `canregs` object.
#' @param type `"completeness"` (default), or the compatibility alias `"all"`.
#' @param compact Logical. Default `TRUE` groups repeated issues by registry,
#'   year, component, variable, severity and rule. Set `FALSE` for row-level
#'   details. Compact results include the original diagnostic count
#'   `n_issues` and a `rows` list-column of original record indices.
#' @param format Output format: `"list"` (default) returns table availability,
#'   population issues, case-year coverage, and all issues. `"table"` returns
#'   only the issue table, as a `canreg_validation` object.
#' @return A `canreg_check` list with `tables`, `population`, `coverage`, and
#'   `issues`, or an issue table when `format = "table"`. `tables` records
#'   existence and row counts for FBcases, SWcases, SFcases and POP. `coverage`
#'   records each source/year observed in FBcases or SWcases, whether POP has
#'   that year, `strata_complete` for both sexes and complete standard age
#'   schedules, and `rks_complete`/`death_complete` for finite non-negative
#'   counts across those complete strata.
#' @details Case tables are checked only for existence and availability of
#'   years for population matching. No case coding fields (including `icd10`
#'   and `morp`), individual missing values, or case-variable relationships are
#'   checked. Missing SFcases is reported as a warning because survival data
#'   are optional for counting. Missing FBcases, SWcases or POP is an error.
#'   POP must contain year, sex, agegrp and rks. An absent death column or
#'   missing death values are warnings. Non-numeric, infinite and negative
#'   population counts, duplicate strata and incomplete age schedules are
#'   reported. Whole-year population outages are summarized once in compact
#'   mode. `compact = FALSE` retains original population-row locations.
#' @export
#' @examples
#' issues <- check_canregs(canregs)
#' print(issues, n = Inf)
#' issues$tables
#' issues$coverage
#' check_canregs(canregs, format = "table")
#' check_canregs(canregs, type = "completeness")
#' check_canregs(canregs, compact = FALSE)
check_canregs <- function(
  x,
  type = c("completeness", "all"),
  compact = TRUE,
  format = c("list", "table")
) {
  if (identical(type, "records")) {
    stop(
      "`check_canregs()` checks completeness only; use `validate_cases()` for record checks.",
      call. = FALSE
    )
  }
  type <- match.arg(type)
  type <- "completeness"
  format <- match.arg(format)
  if (!is.logical(compact) || length(compact) != 1L || is.na(compact)) {
    stop("`compact` must be TRUE or FALSE.", call. = FALSE)
  }
  checked <- collect_canreg_issues(x, type = type, details = TRUE)
  result <- checked$issues
  if (compact) {
    result <- compact_registry_issues(result, x)
  }
  if (format == "table") {
    return(result)
  }
  structure(
    list(
      tables = registry_table_status(x),
      population = result[result$component == "POP", , drop = FALSE],
      coverage = checked$coverage,
      issues = result
    ),
    class = c("canreg_check", "list")
  )
}

collect_canreg_issues <- function(x, type = "all", details = FALSE) {
  is_collection <- inherits(x, "canregs") && is.list(x)
  if (is_collection && length(x) == 0L && !details) {
    return(validation_issue(
      component = "canregs",
      variable = NA_character_,
      severity = "error",
      rule = "nonempty",
      message = "A canregs object must contain at least one registry."
    ))
  }
  registries <- if (inherits(x, "canregs") && is.list(x)) x else list(x)
  if (length(registries) == 0L) {
    registries <- list(x)
  }
  results <- lapply(seq_along(registries), function(i) {
    registry <- registries[[i]]
    issues <- if (details && type == "completeness") {
      validate_registry_completeness(registry)
    } else {
      validate_canreg_single(registry, type = type)
    }
    label <- names(registries)[i]
    if (is.null(label) || is.na(label) || !nzchar(label)) {
      label <- as.character(i)
    }
    if (!details) {
      if (is_collection) {
        issues$registry <- rep(label, nrow(issues))
      }
      return(issues)
    }
    issues$check_type <- rep("completeness", nrow(issues))
    issues <- issues[order(issues$component, issues$row, issues$variable), ]
    n <- nrow(issues)
    code <- if (is.list(registry)) registry$regicode else NULL
    issues$registry <- rep(label, n)
    issues$regicode <- rep(
      if (length(code) == 1L) as.character(code) else NA_character_,
      n
    )
    for (column in c("value", "year", "sex", "agegrp")) {
      issues[[column]] <- rep(NA_character_, n)
    }
    for (component in unique(issues$component)) {
      data <- if (is.list(registry)) registry[[component]] else NULL
      if (!is.data.frame(data)) {
        next
      }
      loc <- which(
        issues$component == component &
          !is.na(issues$row) &
          issues$row > 0L &
          issues$row <= nrow(data)
      )
      rows <- issues$row[loc]
      if (!length(loc)) {
        next
      }
      for (variable in intersect(unique(issues$variable[loc]), names(data))) {
        selected <- loc[
          !is.na(issues$variable[loc]) & issues$variable[loc] == variable
        ]
        issues$value[selected] <- as.character(data[[variable]][issues$row[
          selected
        ]])
      }
      for (column in intersect(c("regicode", "sex", "agegrp"), names(data))) {
        issues[[column]][loc] <- as.character(data[[column]][rows])
      }
      if (component %in% c("POP", "FBcases", "SWcases")) {
        years <- tryCatch(
          component_years(data, component),
          error = function(e) NULL
        )
        if (!is.null(years)) issues$year[loc] <- years[rows]
      }
    }
    coverage <- registry_population_coverage(registry, label)
    absent <- missing_registry_population_years(registry, label, coverage)
    list(issues = validation_bind(issues, absent), coverage = coverage)
  })
  if (!details) {
    return(new_canreg_validation(dplyr::bind_rows(results)))
  }
  list(
    issues = new_canreg_validation(dplyr::bind_rows(lapply(
      results,
      "[[",
      "issues"
    ))),
    coverage = dplyr::bind_rows(lapply(results, "[[", "coverage"))
  )
}


validate_registry_completeness <- function(x) {
  if (!inherits(x, "canreg") || !is.list(x)) {
    return(validation_issue(
      "canreg",
      NA_character_,
      "error",
      "class",
      "`x` must be a canreg or canregs object."
    ))
  }
  issues <- validation_empty()
  if (length(x$regicode) != 1L || validation_missing(x$regicode)) {
    issues <- validation_bind(
      issues,
      validation_issue(
        "canreg",
        "regicode",
        "error",
        "registry_identifier",
        "A source identifier is required to match population years."
      )
    )
  }

  for (part in c("FBcases", "SWcases", "SFcases", "POP")) {
    if (is.null(x[[part]])) {
      issues <- validation_bind(
        issues,
        validation_issue(
          "canreg",
          part,
          if (part == "SFcases") "warning" else "error",
          "required_component",
          paste0("Missing table `", part, "`.")
        )
      )
    } else if (!is.data.frame(x[[part]])) {
      issues <- validation_bind(
        issues,
        validation_component_data_frame(x[[part]], part)
      )
    }
  }
  if (is.data.frame(x$POP)) {
    issues <- validation_bind(
      issues,
      validate_population(x$POP),
      population_sex_coverage(x$POP)
    )
    if (nrow(x$POP) > 0L && !"death" %in% names(x$POP)) {
      issues <- validation_bind(
        issues,
        validation_issue(
          "POP",
          "death",
          "warning",
          "required_column",
          "Missing population death counts column `death`."
        )
      )
    }
  }
  for (part in intersect(c("FBcases", "SWcases"), names(x))) {
    if (!is.data.frame(x[[part]]) || !nrow(x[[part]])) {
      next
    }
    years <- registry_case_years(x[[part]], part)
    if (anyNA(years)) {
      issues <- validation_bind(
        issues,
        validation_issue(
          part,
          "year",
          "warning",
          "year_unavailable",
          paste0(
            "Cannot match population for ",
            sum(is.na(years)),
            " ",
            part,
            " rows with unavailable year."
          )
        )
      )
    }
  }
  issues
}

population_sex_coverage <- function(pop) {
  issues <- validation_empty()
  if (!all(c("year", "sex", "rks") %in% names(pop))) {
    return(issues)
  }
  codes <- if ("regicode" %in% names(pop)) {
    as.character(pop$regicode)
  } else {
    rep("", nrow(pop))
  }
  years <- as.character(pop$year)
  strata <- unique(data.frame(code = codes, year = years))
  for (i in seq_len(nrow(strata))) {
    rows <- which(
      !is.na(codes) &
        !is.na(years) &
        codes == strata$code[i] &
        years == strata$year[i]
    )
    if (!length(rows) || all(validation_missing(pop$rks[rows]))) {
      next
    }
    sexes <- suppressWarnings(tidy_sex(pop$sex[rows]))
    present <- intersect(c("1", "2"), sexes)
    if (length(present) == 1L) {
      issues <- validation_bind(
        issues,
        validation_issue(
          "POP",
          "sex",
          "error",
          "sex_coverage",
          paste0(
            "Population sex coverage is incomplete; missing sex ",
            setdiff(c("1", "2"), present),
            "."
          ),
          row = rows[1]
        )
      )
    }
  }
  issues
}

registry_case_years <- function(data, component) {
  years <- if ("year" %in% names(data)) {
    as.character(data$year)
  } else {
    tryCatch(component_years(data, component), error = function(e) {
      rep(NA_character_, nrow(data))
    })
  }
  years[is.na(years) | !grepl("^[0-9]{4}$", years)] <- NA_character_
  years
}

registry_table_status <- function(x) {
  registries <- if (inherits(x, "canregs")) x else list(x)
  dplyr::bind_rows(lapply(seq_along(registries), function(i) {
    registry <- registries[[i]]
    label <- names(registries)[i]
    if (is.null(label) || is.na(label) || !nzchar(label)) {
      label <- as.character(i)
    }
    code <- if (is.list(registry) && length(registry$regicode) == 1L) {
      as.character(registry$regicode)
    } else {
      NA_character_
    }
    dplyr::bind_rows(lapply(
      c("FBcases", "SWcases", "SFcases", "POP"),
      function(part) {
        table <- if (is.list(registry)) registry[[part]] else NULL
        data.frame(
          registry = label,
          regicode = code,
          component = part,
          exists = !is.null(table),
          is_data_frame = is.data.frame(table),
          n_records = if (is.data.frame(table)) nrow(table) else NA_integer_
        )
      }
    ))
  }))
}

registry_population_coverage <- function(registry, label) {
  empty <- dplyr::tibble(
    registry = character(),
    regicode = character(),
    year = character(),
    FBcases = logical(),
    SWcases = logical(),
    pop_present = logical(),
    strata_complete = logical(),
    rks_complete = logical(),
    death_complete = logical()
  )
  if (!inherits(registry, "canreg") || length(registry$regicode) != 1L) {
    return(empty)
  }
  pop <- registry$POP
  source_codes <- is.data.frame(pop) && "regicode" %in% names(pop)
  cases <- dplyr::bind_rows(lapply(c("FBcases", "SWcases"), function(part) {
    data <- registry[[part]]
    if (!is.data.frame(data) || !nrow(data)) {
      return(NULL)
    }
    code <- if (source_codes && "regicode" %in% names(data)) {
      as.character(data$regicode)
    } else {
      rep(as.character(registry$regicode), nrow(data))
    }
    data.frame(
      regicode = code,
      year = registry_case_years(data, part),
      component = part
    )
  }))
  if (!nrow(cases)) {
    return(empty)
  }
  cases <- cases[!is.na(cases$year) & !is.na(cases$regicode), , drop = FALSE]
  keys <- unique(cases[c("regicode", "year")])
  rows <- lapply(seq_len(nrow(keys)), function(j) {
    code <- keys$regicode[j]
    year <- keys$year[j]
    selected <- if (is.data.frame(pop) && "year" %in% names(pop)) {
      which(
        !is.na(pop$year) &
          as.character(pop$year) == year &
          if (source_codes) {
            !is.na(pop$regicode) & as.character(pop$regicode) == code
          } else {
            TRUE
          }
      )
    } else {
      integer()
    }
    strata_complete <- FALSE
    if (length(selected) && all(c("sex", "agegrp") %in% names(pop))) {
      sexes <- suppressWarnings(tidy_sex(pop$sex[selected]))
      strata_complete <- !anyNA(sexes) &&
        setequal(unique(sexes), c("1", "2")) &&
        all(vapply(
          c("1", "2"),
          function(sex) {
            ages <- suppressWarnings(as.numeric(as.character(pop$agegrp[selected[
              sexes == sex
            ]])))
            !anyNA(ages) &&
              !anyDuplicated(ages) &&
              any(vapply(
                list(seq(0, 85, 5), c(0, 1, seq(5, 85, 5))),
                function(schedule) identical(sort(ages), schedule),
                logical(1)
              ))
          },
          logical(1)
        ))
    }
    complete <- function(variable) {
      if (!strata_complete || !variable %in% names(pop)) {
        return(FALSE)
      }
      values <- suppressWarnings(as.numeric(as.character(pop[[variable]][
        selected
      ])))
      all(is.finite(values) & values >= 0)
    }
    components <- cases$component[cases$regicode == code & cases$year == year]
    data.frame(
      registry = label,
      regicode = code,
      year = year,
      FBcases = "FBcases" %in% components,
      SWcases = "SWcases" %in% components,
      pop_present = length(selected) > 0L,
      strata_complete = strata_complete,
      rks_complete = complete("rks"),
      death_complete = complete("death")
    )
  })
  dplyr::bind_rows(c(list(empty), rows))
}

#' @export
print.canreg_check <- function(x, ..., n = 10) {
  cat("Registry table and population completeness\n")
  cat(
    "Tables:",
    nrow(x$tables),
    "checked;",
    sum(!x$tables$exists),
    "missing;",
    sum(x$tables$exists & !x$tables$is_data_frame),
    "malformed.\n"
  )
  cat(
    "Source-years:",
    nrow(x$coverage),
    "checked;",
    sum(!x$coverage$pop_present),
    "without population.\n"
  )
  print(x$issues, n = n)
  invisible(x)
}

missing_registry_population_years <- function(x, label, coverage) {
  if (!is.data.frame(x$POP) || !"year" %in% names(x$POP)) {
    return(validation_empty())
  }
  absent <- coverage[!coverage$pop_present, , drop = FALSE]
  if (!nrow(absent)) {
    return(validation_empty())
  }
  result <- validation_issue(
    "POP",
    "rks, death",
    "error",
    "population_missing_year",
    paste0(
      "Population data are absent for year ",
      absent$year,
      "; cases are present."
    ),
    registry = label
  )
  result$regicode <- absent$regicode
  result$year <- absent$year
  result$check_type <- "completeness"
  for (column in c("value", "sex", "agegrp")) {
    result[[column]] <- NA_character_
  }
  result
}

compact_registry_issues <- function(issues, x) {
  # Whole-year denominator outages supersede individual missing-count messages.
  registries <- if (inherits(x, "canregs")) x else list(x)
  for (i in seq_along(registries)) {
    registry <- registries[[i]]
    if (
      !is.list(registry) ||
        !is.data.frame(registry$POP) ||
        !all(c("year", "rks") %in% names(registry$POP))
    ) {
      next
    }
    pop <- registry$POP
    label <- names(registries)[i]
    if (is.null(label) || is.na(label) || !nzchar(label)) {
      label <- as.character(i)
    }
    codes <- if ("regicode" %in% names(pop)) {
      as.character(pop$regicode)
    } else {
      rep(as.character(registry$regicode)[1], nrow(pop))
    }
    years <- as.character(pop$year)
    strata <- unique(data.frame(code = codes, year = years))
    for (j in seq_len(nrow(strata))) {
      code <- strata$code[j]
      year <- strata$year[j]
      rows <- which(
        !is.na(codes) & !is.na(years) & codes == code & years == year
      )
      if (!length(rows) || !all(validation_missing(pop$rks[rows]))) {
        next
      }
      loc <- which(
        issues$registry == label &
          issues$regicode == code &
          issues$component == "POP" &
          issues$year == year &
          issues$variable %in% c("rks", "death", "sex", "agegrp") &
          issues$rule == "missing_value"
      )
      if (!length(loc)) {
        next
      }
      issues$variable[loc] <- "rks"
      issues$severity[loc] <- "error"
      issues$rule[loc] <- "population_missing_year"
      issues$message[loc] <- paste0(
        "Population rks values are entirely missing for year ",
        year,
        "."
      )
    }
  }
  if (!nrow(issues)) {
    issues$n_issues <- integer()
    issues$rows <- list()
    return(issues)
  }
  structural <- issues$rule %in% c("required_column", "required_component")
  issues$.group_variable <- ifelse(structural, "", issues$variable)
  keys <- c(
    "registry",
    "regicode",
    "component",
    "check_type",
    "year",
    ".group_variable",
    "severity",
    "rule"
  )
  groups <- dplyr::group_by(issues, dplyr::across(dplyr::all_of(keys))) |>
    dplyr::group_rows()
  result <- lapply(groups, function(loc) {
    out <- issues[loc[1], , drop = FALSE]
    if (out$rule %in% c("required_column", "required_component")) {
      out$variable <- paste(sort(unique(issues$variable[loc])), collapse = ", ")
      noun <- if (out$rule == "required_column") "columns" else "components"
      out$message <- paste0("Missing required ", noun, ": ", out$variable, ".")
    } else if (out$rule == "nonnegative") {
      out$message <- paste0(
        "`",
        out$variable,
        "` must contain finite, non-negative numeric values."
      )
    } else {
      out$message <- paste(unique(issues$message[loc]), collapse = " ")
    }
    out$.group_variable <- NULL
    for (column in c("row", "value", "sex", "agegrp")) {
      values <- unique(issues[[column]][loc])
      out[[column]] <- if (length(values) == 1L) {
        values
      } else if (column == "row") {
        NA_integer_
      } else {
        NA_character_
      }
    }
    out$n_issues <- length(loc)
    out$rows <- list(sort(unique(issues$row[loc][!is.na(issues$row[loc])])))
    out
  })
  new_canreg_validation(dplyr::bind_rows(result))
}
