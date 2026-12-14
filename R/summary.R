#' Summary object of class 'canreg'
#'
#' @rdname summary
#' @method summary canreg
#' @param object Object data with class of 'canreg', 'canregs'
#' @param ... Other filter expressions
#' @param collapse Collapse data or not.
#'
#' @return A data frame contains summary statistics of canreg data.
#' @export
#'
#' @examples
#' data("canregs")
#' data <- canregs[[1]]
#' summary(data)
#'
summary.canreg <- function(object, collapse = FALSE, ...) {
  r_vars_inci <- c("sex", "birthda", "inciden", "deathda", "basi", "icd10")
  object_format <- list(
    FBcases = cr_clean(object$FBcases),
    SWcases = cr_clean(object$SWcases),
    POP = count_population(object, std_age_breaks(), NULL, "big")
  )
  fb <- purrr::pluck(object_format, "FBcases")
  sw <- purrr::pluck(object_format, "SWcases")
  pop <- purrr::pluck(object_format, "POP")
  pop <- overall_population(pop, intersect(c("rks", "death"), names(pop)))

  basi <- purrr::pluck(fb, "basi")
  basi2 <- basi[basi %in% 5:7]
  basi0 <- basi[basi == 0]

  fbs <- nrow(fb)
  sws <- nrow(sw)
  mv <- round(length(basi2) / fbs * 100, 2)
  dco <- round(length(basi0) / fbs * 100, 2)
  rks <- sum_population(purrr::pluck(pop, "rks"))
  rks_year <- pop |>
    pull(!!rlang::sym("year")) |>
    unique()
  if (length(rks_year) == 0) {
    rks_year <- 0
  }

  if ("death" %in% names(pop)) {
    death <- sum_population(purrr::pluck(pop, "death"))
  } else {
    death <- NA_real_
  }

  if (is.na(rks) || rks == 0) {
    inci <- NA_real_
    mort <- NA_real_
  } else {
    covered <- population_years(pop)
    inci <- if (all(component_years(fb, "FBcases") %in% covered)) {
      round(fbs / rks * 100000, 2)
    } else {
      NA_real_
    }
    mort <- if (all(component_years(sw, "SWcases") %in% covered)) {
      round(sws / rks * 100000, 2)
    } else {
      NA_real_
    }
  }

  inci_vars <- names(fb)
  mort_vars <- names(sw)

  miss_r_vars_inci <- dplyr::setdiff(r_vars_inci, names(fb))
  miss_r_vars_mort <- dplyr::setdiff(r_vars_inci, names(sw))

  res <- list(
    regicode = purrr::pluck(object, "regicode"),
    rks = rks,
    fbs = fbs,
    inci = inci,
    sws = sws,
    mort = mort,
    mi = round(sws / fbs, 2),
    mv = mv,
    dco = dco,
    death = death,
    rks_year = rks_year,
    inci_vars = inci_vars,
    miss_r_vars_inci = miss_r_vars_inci,
    mort_vars = mort_vars,
    miss_r_vars_mort = miss_r_vars_mort
  )
  class(res) <- c("summary", class(res))
  return(res)
}

#' Build summary metrics for registry selection without cleaning the data
#'
#' `cr_select()` only needs the scalar metrics returned by `summary.canreg()`.
#' Reusing the full cleaning path there repeats age grouping, cancer
#' classification, and population reshaping for every selection call. This
#' helper keeps the same metric contract for valid standard objects while
#' falling back to the regular summary method when the raw schema is incomplete.
#'
#' @noRd
summary_for_selection <- function(object) {
  fb <- object[["FBcases"]]
  sw <- object[["SWcases"]]
  pop <- object[["POP"]]
  required <- list(
    FBcases = c("sex", "birthda", "inciden", "basi", "icd10", "morp", "topo"),
    SWcases = c("sex", "birthda", "deathda", "icd10"),
    POP = c("year", "sex", "agegrp", "rks")
  )
  available <- list(FBcases = fb, SWcases = sw, POP = pop)
  valid_schema <- all(vapply(
    names(required),
    function(component) {
      is.data.frame(available[[component]]) &&
        all(required[[component]] %in% names(available[[component]]))
    },
    logical(1)
  ))
  if (!valid_schema) {
    return(summary.canreg(object, collapse = FALSE))
  }

  pop <- count_population(object, std_age_breaks(), NULL, "big")
  pop <- overall_population(pop, intersect(c("rks", "death"), names(pop)))
  basi <- suppressWarnings(as.integer(fb[["basi"]]))
  fbs <- nrow(fb)
  sws <- nrow(sw)
  mv <- round(sum(basi %in% 5:7) / fbs * 100, 2)
  dco <- round(sum(basi == 0) / fbs * 100, 2)
  rks <- sum_population(pop[["rks"]])
  rks_year <- sort(unique(as.character(pop[["year"]])))
  if (length(rks_year) == 0) {
    rks_year <- 0
  }
  death <- if ("death" %in% names(pop)) {
    sum_population(pop[["death"]])
  } else {
    NA_real_
  }

  if (is.na(rks) || rks == 0) {
    inci <- NA_real_
    mort <- NA_real_
  } else {
    covered <- population_years(pop)
    inci <- if (all(component_years(fb, "FBcases") %in% covered)) {
      round(fbs / rks * 100000, 2)
    } else {
      NA_real_
    }
    mort <- if (all(component_years(sw, "SWcases") %in% covered)) {
      round(sws / rks * 100000, 2)
    } else {
      NA_real_
    }
  }

  inci_vars <- c(
    "regi_num",
    "year",
    "sex",
    "agegrp",
    "basi",
    "icd10",
    "cancer",
    "morp",
    "topo"
  )
  if ("id" %in% names(fb)) {
    inci_vars <- c(inci_vars, "id")
  }
  if ("mult" %in% names(fb)) {
    inci_vars <- c(inci_vars, "mult")
  }
  mort_vars <- c("regi_num", "year", "sex", "cancer", "agegrp", "icd10")
  r_vars_inci <- c("sex", "birthda", "inciden", "deathda", "basi", "icd10")

  res <- list(
    regicode = object[["regicode"]],
    rks = rks,
    fbs = fbs,
    inci = inci,
    sws = sws,
    mort = mort,
    mi = round(sws / fbs, 2),
    mv = mv,
    dco = dco,
    death = death,
    rks_year = rks_year,
    inci_vars = inci_vars,
    miss_r_vars_inci = setdiff(r_vars_inci, inci_vars),
    mort_vars = mort_vars,
    miss_r_vars_mort = setdiff(r_vars_inci, mort_vars)
  )
  class(res) <- c("summary", "list")
  res
}

#' @rdname summary
#' @method summary canregs
#' @export
#'
#' @examples
#'
#' summary(canregs)
#'
summary.canregs <- function(object, collapse = TRUE, ...) {
  res <- purrr::map(object, summary.canreg)
  class(res) <- c("summaries", class(res))
  if (collapse) {
    res <- cr_merge(res)
    class(res) <- c("summary", "tibble", "data.frame")
  }
  return(res)
}
