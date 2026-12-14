#' Calculate quality indicators
#'
#' `create_quality()`calculate quality indicators from object with class
#' of `canreg`, `canregs`, `fbswicd`, or `fbswicds`. The quality indicators for
#' population-based cancer registries (PBCRs) including:
#' - `fbs`: Number of incident cases.
#' - `inci`: Cancer incidence rate.
#' - `sws`: Number of death cases.
#' - `mort`: Mortality rate.
#' - `mv`: Percentage of cases with microscopic verification.
#' - `mi`: Mortality-to-incidence ratio.
#' - And other relevant quality metrics for cancer data evaluation.
#'
#' @rdname create_quality
#' @template data
#' @template strat_vars
#' @template cancer_type
#' @param decimal The number of decimal places to include in the resulting
#'   quality indicator values. Defaults to 2.
#' @param collapse Logical value whether output result as quality or qualites.
#' @param drop_missing_pop Logical. If `TRUE`, exclude years absent from the
#'   population table before grouping. The default `FALSE` retains counts.
#'   Incomplete population makes incidence, mortality and population totals
#'   `NA`; count-based quality proportions remain available.
#'   The same coverage rules are used by [create_asr()] and [create_age_rate()].
#'
#' @return A data frame (if applied to a single registry
#'   object, 'canreg' or 'fbswicd') or a list of data frames (if applied to a
#'   grouped registry object, 'canregs' or 'fbswicds') with a class of either
#'   `'quality'` or `'qualities'`.
#'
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
#'
#' @examples
#' data("canregs")
#' fbsws <- count_canreg(canregs, cancer_type = "system")
#' qua2 <- create_quality(fbsws, year, sex, cancer)
#' head(qua2)
#'
create_quality <- function(
  x,
  ...,
  decimal = 2,
  collapse = TRUE,
  drop_missing_pop = FALSE
) {
  check_drop_missing_pop(drop_missing_pop)
  UseMethod("create_quality", x)
}

#' @rdname create_quality
#' @method create_quality canreg
#' @export
#' @examples
#' # Calculate the quality indicators based on object with class of `canreg`
#' data <- canregs[[1]]
#' qua <- create_quality(data, year, sex, cancer, cancer_type = "big")
#' head(qua)
#'
create_quality.canreg <- function(
  x,
  ...,
  cancer_type = "big",
  drop_missing_pop = FALSE
) {
  count_canreg(
    x,
    cancer_type = cancer_type,
    drop_missing_pop = drop_missing_pop
  ) |>
    create_quality(..., drop_missing_pop = drop_missing_pop)
}

#' @method create_quality canregs
#' @rdname create_quality
#' @export
#' @examples
#' # Calculate the quality indicators based on object with class of `canregs`
#' qua <- create_quality(canregs, year, sex, cancer, cancer_type = "big")
#' head(qua)
#'
create_quality.canregs <- function(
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
    create_quality(
      ...,
      collapse = collapse,
      drop_missing_pop = drop_missing_pop
    )
}

#' @method create_quality fbswicds
#' @rdname create_quality
#' @export
#' @examples
#' # Calculate the quality indicators based on object with class of `fbswicds`
#' fbsws <- count_canreg(canregs, cancer_type = "small")
#' qua <- create_quality(fbsws, year, sex, cancer)
#' head(qua)
#'
create_quality.fbswicds <- function(
  x,
  ...,
  decimal = 2,
  collapse = TRUE,
  drop_missing_pop = FALSE
) {
  res <- collect_population_warnings(purrr::map(
    x,
    create_quality.fbswicd,
    ...,
    decimal = decimal,
    drop_missing_pop = drop_missing_pop,
    .progress = "Calculating quality indicies #"
  ))
  class(res) <- c("qualities", "list")
  if (collapse) {
    return(cr_merge(res))
  } else {
    res
  }
}

#' @method create_quality fbswicd
#' @rdname create_quality
#' @export
#' @examples
#' # Calculate the quality indicators based on object with class of `fbswicd`
#' fbsw <- count_canreg(canregs[[1]], cancer_type = "big")
#' qua <- create_quality(fbsw, year, sex, cancer)
#' head(qua)
#'
create_quality.fbswicd <- function(
  x,
  ...,
  decimal = 2,
  drop_missing_pop = FALSE
) {
  x <- filter_population_years(
    x,
    c("fbswicd", "sitemorp", "exclude"),
    "pop",
    drop_missing_pop
  )
  sex <- rlang::sym("sex")
  stats <- c("fbs", "sws", "mv", "dco", "ub", "sub", "mvs")
  missing_stats <- setdiff(stats, names(x$fbswicd))
  if (length(missing_stats) > 0L) {
    stop(
      "`create_quality()` requires count column(s): ",
      paste(stats, collapse = ", "),
      ". Missing: ",
      paste(missing_stats, collapse = ", "),
      "."
    )
  }
  if ("ids" %in% names(x$fbswicd)) {
    stats <- c(stats, "ids")
  }
  if ("mult" %in% names(x$fbswicd)) {
    stats <- c(stats, "mult")
  }
  s_vars2 <- rlang::syms(setdiff(stats, c("fbs", "sws")))
  fbs <- rlang::sym("fbs")
  sws <- rlang::sym("sws")
  inci <- rlang::sym("inci")
  mort <- rlang::sym("mort")
  popu <- rlang::sym("rks")
  mi <- rlang::sym("mi")

  gvars <- purrr::map_chr(rlang::enquos(...), rlang::as_name)
  sex_not_pass <- ifelse("sex" %nin% gvars, TRUE, FALSE)
  cancer_not_pass <- ifelse("cancer" %nin% gvars, TRUE, FALSE)
  if ("sex" %nin% gvars) {
    gvars <- c(gvars, "sex")
  }
  gvars2 <- dplyr::setdiff(gvars, "cancer")

  prepared <- prepare_summary_data(x, gvars, stats)
  pop_modi <- prepared$population
  output <- prepared$data |>
    group_by(!!!rlang::syms(gvars)) |>
    reframe(
      !!inci := prop(!!fbs, !!popu, mp = 100000, decimal = decimal),
      !!mort := prop(!!sws, !!popu, mp = 100000, decimal = decimal),
      !!popu := sum_population(!!popu),
      across(c(!!fbs, !!sws), ~ sum(.x)),
      across(
        c(!!sws),
        ~ prop(.x, !!fbs, mp = 1, decimal = decimal),
        .names = "mi"
      ),
      across(
        c(!!!s_vars2),
        ~ prop(.x, !!fbs, decimal = decimal),
        .names = "{.col}"
      )
    ) |>
    select(!!!gvars, !!popu, !!fbs, !!inci, !!sws, !!mort, !!mi, !!!s_vars2)
  attr(output, "class") <- c("quality", "tbl_df", "tbl", "data.frame")

  if ("death" %in% names(pop_modi)) {
    death <- pop_modi |>
      group_by(!!!rlang::syms(gvars2)) |>
      reframe(
        ex = if (
          dplyr::n() > 1L &&
            all(is.finite(!!popu) & !!popu > 0) &&
            all(is.finite(!!rlang::sym("death")))
        ) {
          lt(
            death = !!rlang::sym("death"),
            pop = !!popu,
            sage = asr_age_breaks(.data$agegrp)
          )$ex[1]
        } else {
          NA_real_
        },
        death = prop(!!rlang::sym("death"), !!popu, mp = 1000, decimal = 2)
      ) |>
      dplyr::relocate(death, .before = "ex")
  }

  # Deal with group vars
  output <- post_vars(output) |> post_sex_specific_cancer()
  if (sex_not_pass) {
    output <- filter(output, !!sex == "0")
  }

  if (cancer_not_pass & "death" %in% names(pop_modi)) {
    output <- output |>
      left_join(death, by = join_by(!!!rlang::syms(gvars2)))
  }

  dplyr::arrange(output, !!!rlang::syms(gvars))
}
