check_drop_missing_pop <- function(drop_missing_pop) {
  if (
    !is.logical(drop_missing_pop) ||
      length(drop_missing_pop) != 1L ||
      is.na(drop_missing_pop)
  ) {
    stop("`drop_missing_pop` must be TRUE or FALSE.", call. = FALSE)
  }
}

# Population denominators retain uncertainty through every aggregation.
sum_population <- function(x) {
  if (!is.numeric(x)) {
    stop("Population counts must be numeric.", call. = FALSE)
  }
  if (any(!is.finite(x) | x < 0)) {
    return(NA_real_)
  }
  result <- sum(x)
  if (is.finite(result)) result else NA_real_
}

population_years <- function(population) {
  if (!is.data.frame(population) || !"year" %in% names(population)) {
    stop("Population data must contain `year`.", call. = FALSE)
  }
  unique(as.character(population$year[!is.na(population$year)]))
}

component_years <- function(data, component) {
  date_column <- switch(
    component,
    FBcases = "inciden",
    SFcases = "inciden",
    SF = "inciden",
    SWcases = "deathda",
    NULL
  )
  if (!is.null(date_column) && date_column %in% names(data)) {
    dates <- validation_parse_date(data[[date_column]])
    return(as.character(format(dates, "%Y")))
  }
  if ("year" %in% names(data)) {
    return(as.character(data$year))
  }
  stop("Cannot determine year for ", component, ".", call. = FALSE)
}

filter_population_years <- function(
  x,
  parts,
  population_part,
  drop,
  warn = TRUE
) {
  check_drop_missing_pop(drop)
  if (!drop) {
    return(x)
  }
  covered <- population_years(x[[population_part]])
  excluded <- character()
  for (part in setdiff(parts, population_part)) {
    data <- x[[part]]
    if (!is.data.frame(data)) {
      next
    }
    if (
      !"year" %in% names(data) &&
        !part %in% c("FBcases", "SWcases", "SFcases", "SF")
    ) {
      next
    }
    years <- component_years(data, part)
    excluded <- union(excluded, setdiff(years[!is.na(years)], covered))
    x[[part]] <- data[!is.na(years) & years %in% covered, , drop = FALSE]
  }
  if (warn && length(excluded) > 0L) {
    warning(
      "Registry ",
      x$regicode,
      ": excluding years absent from the population table: ",
      paste(sort(excluded), collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  x
}

# Prepare counts, denominators and coverage once for all rate calculators.
prepare_summary_data <- function(x, groups, values) {
  groups <- unique(c(setdiff(groups, "agegrp"), "sex"))
  population_groups <- setdiff(groups, c("cancer", "agegrp"))
  summary <- pre_deal_fbswicd(x, !!!rlang::syms(groups))
  yearly_groups <- unique(c(population_groups, "year"))
  summary_keys <- x$fbswicd |>
    standardize_year_sex() |>
    dplyr::mutate(sex = tidy_sex(.data$sex)) |>
    dplyr::distinct(dplyr::across(dplyr::all_of(yearly_groups)))
  summary_keys <- dplyr::bind_rows(
    summary_keys,
    dplyr::mutate(summary_keys, sex = "0")
  ) |>
    dplyr::distinct()
  yearly_population <- pre_deal_pop(x, !!!rlang::syms(yearly_groups)) |>
    dplyr::semi_join(summary_keys, by = yearly_groups)
  population_values <- setdiff(
    names(yearly_population),
    c(yearly_groups, "agegrp")
  )
  population <- yearly_population |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c(
      population_groups,
      "agegrp"
    )))) |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(population_values), sum_population),
      .groups = "drop"
    )
  age_levels <- levels(summary$agegrp)
  if (is.null(age_levels)) {
    age_levels <- unique(as.character(summary$agegrp))
  }
  data <- summary |>
    dplyr::group_by(dplyr::across(dplyr::all_of(unique(c(
      groups,
      "agegrp"
    ))))) |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(values), sum),
      .groups = "drop"
    ) |>
    dplyr::left_join(population, by = c(population_groups, "agegrp")) |>
    dplyr::filter(!is.na(.data$agegrp))

  coverage <- yearly_population |>
    dplyr::group_by(dplyr::across(dplyr::all_of(yearly_groups))) |>
    dplyr::summarise(
      .valid_pop = dplyr::n_distinct(.data$agegrp) == length(age_levels) &
        all(is.finite(.data$rks) & .data$rks > 0),
      .groups = "drop"
    ) |>
    dplyr::full_join(summary_keys, by = yearly_groups) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(setdiff(
      yearly_groups,
      "sex"
    )))) |>
    dplyr::mutate(.valid_pop = all(.data$.valid_pop %in% TRUE)) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(population_groups))) |>
    dplyr::summarise(.valid_pop = all(.data$.valid_pop), .groups = "drop")
  data <- data |>
    dplyr::left_join(coverage, by = population_groups) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(groups))) |>
    dplyr::mutate(
      .valid_pop = all(.data$.valid_pop %in% TRUE) &
        dplyr::n_distinct(.data$agegrp) == length(age_levels) &
        all(is.finite(.data$rks) & .data$rks > 0),
      rks = replace(.data$rks, !.data$.valid_pop, NA_real_)
    ) |>
    dplyr::ungroup()
  invalid <- data |>
    dplyr::filter(!.data$.valid_pop) |>
    dplyr::distinct(dplyr::across(dplyr::all_of(population_groups)))
  if (nrow(invalid) > 0L) {
    affected_years <- if ("year" %in% names(invalid)) {
      sort(unique(as.character(invalid$year)))
    } else {
      character()
    }
    rlang::warn(
      paste0(
        "Registry ",
        x$regicode,
        ": invalid population",
        if (length(affected_years)) {
          paste0(" (years: ", paste(affected_years, collapse = ", "), ")")
        } else {
          ""
        },
        "; rates = NA."
      ),
      class = "canregtools_invalid_population_warning",
      regicode = as.character(x$regicode)
    )
  }
  population <- population |>
    dplyr::left_join(coverage, by = population_groups) |>
    dplyr::mutate(
      rks = replace(.data$rks, !(.data$.valid_pop %in% TRUE), NA_real_)
    )
  list(
    data = data,
    population = population,
    age_levels = age_levels,
    invalid = invalid
  )
}

# Complete each source separately before merging, so another registry cannot
# hide an absent age row or an absent population year.
complete_merge_population <- function(
  x,
  component,
  covered_years,
  include_case_years = TRUE
) {
  if (component == "pop" && "regicode" %in% names(x$pop)) {
    # Counted rows may identify summary groups rather than original sources.
    codes <- unique(c(
      as.character(x$pop$regicode),
      as.character(x$fbswicd[["regicode"]])
    ))
    if (!length(codes)) {
      return(standardize_year_sex(x$pop))
    }
    if (anyNA(codes) || any(!nzchar(trimws(codes)))) {
      stop(
        "Counted population requires non-empty regicode values.",
        call. = FALSE
      )
    }
    prepared <- lapply(codes, function(code) {
      source <- x
      source$regicode <- code
      source$source_regicodes <- NULL
      for (part in c("pop", "fbswicd")) {
        frame <- source[[part]]
        if ("regicode" %in% names(frame)) {
          frame <- frame[as.character(frame$regicode) == code, , drop = FALSE]
          frame$regicode <- NULL
        } else if (length(codes) > 1L && nrow(frame)) {
          stop(
            "Cannot align `",
            part,
            "` to population regicode groups.",
            call. = FALSE
          )
        }
        source[[part]] <- frame
      }
      source$pop <- complete_merge_population(
        source,
        component,
        covered_years,
        include_case_years
      )
      source
    })
    return(cmerge(prepared, "pop"))
  }
  if ("regicode" %in% names(x[[component]])) {
    codes <- unique(as.character(x[[component]]$regicode))
    if (all(codes == x$regicode) && !all(codes %in% registry_sources(x))) {
      # This component has already been pooled at the object's top-level code.
      x$source_regicodes <- x$regicode
      for (part in names(x)[vapply(x, is.data.frame, logical(1))]) {
        if (part != component) x[[part]]$regicode <- NULL
      }
    }
    sources <- split_registry_sources(x)
    prepared <- lapply(sources, function(source) {
      source[[component]]$regicode <- NULL
      source[[component]] <- complete_merge_population(
        source,
        component,
        covered_years,
        include_case_years
      )
      source
    })
    return(cmerge(prepared, component))
  }
  if (component == "POP") {
    population <- count_population(x, std_age_breaks(), NULL, "big")
    population$agegrp <- std_age_breaks()[as.integer(population$agegrp)]
    ages <- std_age_breaks()
    cases <- intersect(c("FBcases", "SWcases"), names(x))
  } else {
    population <- standardize_year_sex(x[[component]])
    ages <- levels(population$agegrp)
    if (is.null(ages)) {
      ages <- unique(as.character(population$agegrp))
    }
    ages <- unique(c(ages, levels(x$fbswicd$agegrp)))
    if (is.factor(population$agegrp)) {
      ages <- factor(ages, levels = ages)
    }
    cases <- "fbswicd"
  }
  if (!include_case_years) {
    cases <- character()
  }
  population <- standardize_year_sex(population)
  population$sex <- tidy_sex(population$sex)
  keys <- unique(population[c("year", "sex")])
  for (part in cases) {
    data <- x[[part]]
    if (!is.data.frame(data) || nrow(data) == 0L) {
      next
    }
    case_keys <- data.frame(
      year = component_years(data, part),
      sex = tidy_sex(data$sex)
    )
    case_keys <- case_keys[case_keys$year %in% covered_years, , drop = FALSE]
    if (!"0" %in% population$sex) {
      case_keys <- case_keys[case_keys$sex != "0" & !is.na(case_keys$sex), ]
    }
    keys <- unique(dplyr::bind_rows(keys, case_keys))
  }
  keys <- keys[!is.na(keys$year) & !is.na(keys$sex), , drop = FALSE]
  grid <- tidyr::expand_grid(keys, agegrp = ages)
  dplyr::left_join(grid, population, by = c("year", "sex", "agegrp"))
}

overall_population <- function(data, values) {
  keys <- intersect(
    c(setdiff(regicode_vars(), "sex"), "year", "agegrp"),
    names(data)
  )
  data <- data |>
    dplyr::group_by(dplyr::across(dplyr::all_of(keys))) |>
    dplyr::mutate(dplyr::across(dplyr::all_of(values), function(x) {
      if (any(!is.finite(x) | x < 0)) rep(NA_real_, length(x)) else x
    })) |>
    dplyr::ungroup()
  complete_overall_sex(data, values, "population", na_rm = FALSE) |>
    dplyr::filter(.data$sex == "0")
}

check_drop_invalid_pop <- function(drop_invalid_pop) {
  if (
    !is.logical(drop_invalid_pop) ||
      length(drop_invalid_pop) != 1L ||
      is.na(drop_invalid_pop)
  ) {
    stop("`drop_invalid_pop` must be TRUE or FALSE.", call. = FALSE)
  }
}

filter_invalid_population_years <- function(x, population_part) {
  pop <- x[[population_part]]
  if (
    !is.data.frame(pop) ||
      !all(c("year", "sex", "agegrp", "rks") %in% names(pop))
  ) {
    stop(
      "Population requires year, sex, agegrp and rks columns.",
      call. = FALSE
    )
  }
  years <- as.character(pop$year)
  sexes <- tidy_sex(pop$sex)
  values <- suppressWarnings(as.numeric(as.character(pop$rks)))
  expected <- if (population_part == "POP") NULL else levels(pop$agegrp)
  if (population_part == "pop" && is.null(expected)) {
    expected <- levels(x$fbswicd$agegrp)
    if (is.null(expected)) {
      stop(
        "Counted population requires declared age-group levels.",
        call. = FALSE
      )
    }
  }
  valid_years <- unique(years[!is.na(years)])
  valid_years <- valid_years[vapply(
    valid_years,
    function(year) {
      rows <- which(!is.na(years) & years == year)
      present <- unique(sexes[rows])
      if (anyNA(present) || any(!present %in% c("0", "1", "2"))) {
        return(FALSE)
      }
      required <- if (any(present %in% c("1", "2"))) c("1", "2") else "0"
      if (!all(required %in% present)) {
        return(FALSE)
      }
      all(vapply(
        present,
        function(sex) {
          selected <- rows[sexes[rows] == sex]
          ages <- as.character(pop$agegrp[selected])
          if (anyNA(ages) || anyDuplicated(ages)) {
            return(FALSE)
          }
          complete <- if (population_part == "POP") {
            numeric_ages <- suppressWarnings(as.numeric(ages))
            any(vapply(
              list(seq(0, 85, 5), c(0, 1, seq(5, 85, 5))),
              function(schedule) {
                identical(sort(numeric_ages), schedule)
              },
              logical(1)
            ))
          } else {
            setequal(ages, expected)
          }
          complete && all(is.finite(values[selected]) & values[selected] > 0)
        },
        logical(1)
      ))
    },
    logical(1)
  )]
  for (part in setdiff(names(x), "regicode")) {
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
    x[[part]] <- data[!is.na(labels) & labels %in% valid_years, , drop = FALSE]
  }
  x
}


collect_population_warnings <- function(expr) {
  codes <- character()
  result <- withCallingHandlers(
    expr,
    canregtools_invalid_population_warning = function(cnd) {
      codes <<- union(codes, cnd$regicode)
      invokeRestart("muffleWarning")
    }
  )
  if (length(codes)) {
    rlang::warn(
      paste0(
        "Invalid population; rates = NA. Registries (",
        length(codes),
        "): ",
        paste(codes, collapse = ", "),
        "."
      ),
      class = "canregtools_invalid_population_warning",
      regicode = codes
    )
  }
  result
}


# Filter once, before duplicate-source population can hide a missing denominator.
prepare_count_population <- function(x, drop_missing_pop, drop_invalid_pop) {
  excluded <- list()
  record <- function(code, years, reason) {
    if (length(years)) {
      excluded[[length(excluded) + 1L]] <<- data.frame(
        regicode = as.character(code),
        year = as.character(years),
        reason = reason
      )
    }
  }
  prepare <- function(registry) {
    if (has_source_components(registry)) {
      sources <- lapply(split_registry_sources(registry), prepare)
      merged <- cr_merge(
        structure(sources, class = c("canregs", "list")),
        regicode = registry$regicode
      )
      for (part in names(merged)) {
        registry[[part]] <- merged[[part]]
      }
      return(registry)
    }
    parts <- intersect(c("FBcases", "SWcases", "SFcases"), names(registry))
    case_years <- unique(unlist(
      lapply(parts, function(part) {
        component_years(registry[[part]], part)
      }),
      use.names = FALSE
    ))
    case_years <- case_years[!is.na(case_years)]
    pop_years <- population_years(registry$POP)
    code <- registry_sources(registry)
    record(
      code,
      setdiff(case_years, pop_years),
      "Missing population"
    )
    registry <- filter_population_years(
      registry,
      parts,
      "POP",
      drop_missing_pop,
      warn = FALSE
    )
    if (drop_invalid_pop) {
      registry <- filter_invalid_population_years(registry, "POP")
      record(
        code,
        setdiff(pop_years, population_years(registry$POP)),
        "Invalid population"
      )
    }
    registry
  }
  if (inherits(x, "canregs")) {
    x[] <- lapply(x, prepare)
  } else if (inherits(x, "canreg")) {
    x <- prepare(x)
  } else {
    stop(
      "Population filtering requires a canreg or canregs object.",
      call. = FALSE
    )
  }
  if (length(excluded)) {
    details <- unique(dplyr::bind_rows(excluded))
    lines <- character()
    for (reason in c("Missing population", "Invalid population")) {
      rows <- details[details$reason == reason, , drop = FALSE]
      for (year in sort(unique(rows$year))) {
        codes <- sort(
          unique(rows$regicode[rows$year == year]),
          method = "radix"
        )
        lines <- c(
          lines,
          paste0(
            reason,
            ", ",
            year,
            " (",
            length(codes),
            if (length(codes) == 1L) " registry): " else " registries): ",
            paste(codes, collapse = ", "),
            "."
          )
        )
      }
    }
    rlang::warn(
      paste(
        c("Excluded registry-years due to population data:", lines),
        collapse = "\n"
      ),
      class = "canregtools_population_exclusion_warning",
      excluded = details
    )
  }
  x
}
