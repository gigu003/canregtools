#' Calculate age specific rate
#'
#' `create_age_rate()` computes age-specific rates from object with class of
#' `canreg`,`fbswicd`, or `canregs`, `fbswicds`. It calculates the rates for
#' specified events (e.g., `fbs`) across age groups, stratified by variables
#' such as year, sex, or cancer type.
#'
#' @template data
#' @template strat_vars
#' @template event
#' @template cancer_type
#' @param format Format of the output data frame, either "long" or "wide".
#' @template mp_decimal
#' @param show_pop Logical value whether output population or not.
#' @param collapse Logical value whether output result as age_rate or age_rates.
#' @param drop_missing_pop Logical. If `TRUE`, exclude years absent from the
#'   population table before grouping. The default `FALSE` retains their counts
#'   with missing rates. Years with incomplete age-group population remain,
#'   with all population-dependent rates returned as `NA`. Coverage is checked
#'   within original years before pooling, using the same rules as
#'   [create_asr()] and [create_quality()].
#'   When pooling years, retaining a year absent from the population table
#'   makes the pooled rates `NA`.
#' @return A data frame of age-specific rates.
#' @details For summary input, existing `sex = "0"` rows are retained once.
#'   Missing overall rows are computed from available male/female rows at each
#'   original stratum before grouping. If an overall row and both sex-specific
#'   rows are supplied, inconsistent totals cause an error. Overall-only input
#'   is supported; sex-specific rows are not inferred from overall values.
#'   Within each observed year/sex/cancer stratum, absent summary age rows
#'   are interpreted as zero counts and completed from matching population
#'   age groups. Entirely absent strata are not inferred. Supplied missing,
#'   non-finite, or negative counts cause an error; population rows are never
#'   invented or filled with zero.
#' @export
#' @examples
#' data("canregs")
#' agerate <- create_age_rate(canregs, year, sex, cancer)
#'
create_age_rate <- function(
  x,
  ...,
  event = "fbs",
  cancer_type = "big",
  format = "long",
  mp = 100000,
  decimal = 6,
  show_pop = FALSE,
  collapse = TRUE,
  drop_missing_pop = FALSE
) {
  check_drop_missing_pop(drop_missing_pop)
  UseMethod("create_age_rate", x)
}

#' @rdname create_age_rate
#' @method create_age_rate canreg
#' @export
#' @examples
#' data <- canregs[[1]]
#' agerate <- create_age_rate(data, year, sex)
#'
create_age_rate.canreg <- function(
  x,
  ...,
  cancer_type = "big",
  drop_missing_pop = FALSE
) {
  structure(
    count_canreg(
      x,
      cancer_type = cancer_type,
      drop_missing_pop = drop_missing_pop
    ) |>
      create_age_rate(..., drop_missing_pop = drop_missing_pop),
    class = c("age_rate", "tbl_df", "tbl", "data.frame")
  )
}

#' @rdname create_age_rate
#' @method create_age_rate canregs
#' @export
#' @examples
#' agerate <- create_age_rate(canregs, year, cancer_type = "system")
#'
create_age_rate.canregs <- function(
  x,
  ...,
  cancer_type = "big",
  collapse = TRUE,
  drop_missing_pop = FALSE
) {
  count_canreg(
    x,
    cancer_type = cancer_type,
    drop_missing_pop = drop_missing_pop
  ) |>
    create_age_rate(
      ...,
      collapse = collapse,
      drop_missing_pop = drop_missing_pop
    )
}

#' @method create_age_rate fbswicds
#' @rdname create_age_rate
#' @export
#' @examples
#' fbsws <- count_canreg(canregs)
#' agerate <- create_age_rate(fbsws, year, sex)
#'
create_age_rate.fbswicds <- function(
  x,
  ...,
  event = "fbs",
  format = "long",
  mp = 100000,
  decimal = 6,
  show_pop = FALSE,
  collapse = TRUE,
  drop_missing_pop = FALSE
) {
  check_drop_missing_pop(drop_missing_pop)
  res <- collect_population_warnings(purrr::map(
    x,
    create_age_rate,
    ...,
    event = {{ event }},
    format = format,
    mp = mp,
    decimal = decimal,
    show_pop = show_pop,
    drop_missing_pop = drop_missing_pop,
    .progress = "Calculating age rate #"
  ))
  class(res) <- c("age_rates", "list")
  if (collapse) {
    return(cr_merge(res))
  }

  res
}

#' @method create_age_rate fbswicd
#' @rdname create_age_rate
#' @export
#' @examples
#' data <- canregs[[2]]
#' fbsw <- count_canreg(data, cancer_type = "small")
#' agerate <- create_age_rate(fbsw, year, sex, cancer)
create_age_rate.fbswicd <- function(
  x,
  ...,
  event = "fbs",
  format = "long",
  mp = 100000,
  decimal = 6,
  show_pop = FALSE,
  drop_missing_pop = FALSE
) {
  check_drop_missing_pop(drop_missing_pop)
  x <- filter_population_years(
    x,
    c("fbswicd", "sitemorp", "exclude"),
    "pop",
    drop_missing_pop
  )
  event <- rlang::sym(event)
  rks <- rlang::sym("rks")
  agegrp <- rlang::sym("agegrp")
  agegrp2 <- rlang::sym("agegrp2")
  sex <- rlang::sym("sex")
  cases <- rlang::sym("cases")
  rate <- rlang::sym("rate")

  # Deal with population data
  gvars <- rlang::enquos(...) |>
    purrr::map_chr(rlang::as_name)
  sex_not_pass <- ifelse("sex" %nin% gvars, TRUE, FALSE)
  if ("sex" %nin% gvars) {
    gvars <- c(gvars, "sex")
  }

  prepared <- prepare_summary_data(x, gvars, rlang::as_name(event))
  output <- prepared$data |>
    select(-any_of(c(".valid_pop", "death"))) |>
    mutate(
      !!cases := !!event,
      !!rate := ifelse(
        is.finite(!!rks) & !!rks > 0,
        round(!!event / !!rks * mp, decimal),
        NA_real_
      )
    ) |>
    select(-!!event)

  if (format == "long") {
    if (!show_pop) {
      output <- output |>
        select(-starts_with("rks"))
    }
  } else if (format == "wide") {
    output <- output |>
      mutate(!!agegrp2 := as.numeric(!!agegrp)) |>
      select(-all_of(rlang::as_name(agegrp))) |>
      rename(f = cases, r = rate, p = rks) |>
      pivot_wider(
        names_from = !!agegrp2,
        names_sep = "",
        values_from = c("f", "p", "r"),
        values_fill = list(f = 0, p = NA_real_, r = NA_real_)
      )

    output <- output |>
      mutate(
        !!rlang::sym("f0") := rowSums(dplyr::pick(starts_with("f"))),
        !!rlang::sym("p0") := rowSums(dplyr::pick(starts_with("p"))),
        !!rlang::sym("r0") := round(
          !!rlang::sym("f0") / !!rlang::sym("p0") * mp,
          decimal
        )
      ) |>
      select(
        starts_with(c("year", "sex", "cancer")),
        starts_with("f0"),
        starts_with("f"),
        starts_with("p0"),
        starts_with("p"),
        starts_with("r0"),
        starts_with("r")
      )

    if (!show_pop) {
      output <- select(output, -starts_with("p"))
    }
  }

  # Deal with group vars
  output <- output |>
    post_vars() |>
    post_sex_specific_cancer()
  if (sex_not_pass) {
    output <- filter(output, !!sex == "0")
  }
  attr(output, "class") <- c("age_rate", "tbl_df", "tbl", "data.frame")

  return(output)
}
