#' Count and classify `canreg` data
#'
#' The `count_canreg()` function is a generic method used to summarize
#' population-based cancer registry data. It supports both single (`canreg`)
#' and multiple (`canregs`) registry objects. The function aggregates cancer
#' cases by age group and classifies cancer types using standardized coding
#' systems.
#'
#' @rdname count_canreg
#' @param x Object with class of 'canreg' or 'canregs'.
#' @param age_breaks A numeric vector specifying the breakpoints for age
#'    grouping. Defaults to `c(0, 1, seq(5, 85, 5))`.
#' @param label_tail Optional. A string to append to age group labels
#'    (e.g., `"+"` for open-ended intervals). Defaults to `NULL`.
#' @param quiet Logical. Defaults to `TRUE` to suppress progress and messages.
#'   Set to `FALSE` to display progress. Warnings and errors are retained.
#' @param strategy Counting strategy for a canregs object. The default,
#'    "batch", cleans and aggregates all registry case tables together.
#'    Use "registry" for the original one-registry-at-a-time path.
#' @param drop_missing_pop Logical. If `TRUE`, exclude years absent from each
#'   registry's population table from all summary components. The default
#'   `FALSE` retains their counts. Years with incomplete age-group population
#'   remain in either mode.
#' @param drop_invalid_pop Logical. Default `FALSE`. If `TRUE`, remove whole
#'   source-registry years with absent population, incomplete or duplicate
#'   standard age schedules, incomplete sex coverage, or missing, non-finite
#'   or non-positive `rks`. Filtering precedes counting and source summation.
#'   Exclusions are reported in one warning grouped by reason and year.
#' @param by_regicode Logical. If `TRUE`, split source registries inside every
#'   input member and return a flat `fbswicds` list named by source code.
#'   The default `FALSE` retains the input object's counting units.
#' @param sum_regicode Logical. With `by_regicode = TRUE`, sum repeated sources
#'   across members by default. `FALSE` errors on repeated source codes.
#'   Summation adds cases and population without deduplicating records.
#'   Ignored when `by_regicode = FALSE`.
#' @template cancer_type
#' @return Object with class of 'fbswicd' or 'fbswicds'.
#' @details Missing population counts (`rks`, including blank values) are
#'   retained without emitting per-record diagnostic messages. Case counting
#'   continues and affected population groups retain `NA`, including after age
#'   aggregation or interpolation. Other invalid population counts still error.
#'   Missing rows in a standard population age schedule are completed with
#'   `NA` population counts so case counting can continue.
#'   If input population contains `regicode`, source codes are retained in
#'   summary, population, and site/morphology tables. A single `canreg` still
#'   returns one `fbswicd`; use `regicode` as a grouping variable in rate and
#'   quality calculations to obtain source-specific results. Omitting it pools
#'   sources at calculation time. `by_regicode = TRUE` instead returns a list.
#' @seealso [cr_clean()], [classify_icd10()], [create_asr()]
#' @export
#'
#' @examples
#' data("canregs")
#' fbsw <- count_canreg(canregs, age_breaks = c(0, 15, 65), cancer_type = "big")
#' fbsw <- count_canreg(canregs, cancer_type = "gco")
#' fbsw <- count_canreg(canregs, cancer_type = "ci5")
#'
count_canreg <- function(
  x,
  age_breaks = c(0, 1, seq(5, 85, 5)),
  label_tail = NULL,
  cancer_type = "big",
  strategy = c("batch", "registry"),
  drop_missing_pop = FALSE,
  quiet = TRUE,
  by_regicode = FALSE,
  sum_regicode = TRUE,
  drop_invalid_pop = FALSE
) {
  check_drop_missing_pop(drop_missing_pop)
  if (!is.logical(quiet) || length(quiet) != 1L || is.na(quiet)) {
    stop("`quiet` must be TRUE or FALSE.", call. = FALSE)
  }
  check_registry_count_options(by_regicode, sum_regicode)
  check_drop_invalid_pop(drop_invalid_pop)
  if (drop_missing_pop || drop_invalid_pop) {
    x <- prepare_count_population(x, drop_missing_pop, drop_invalid_pop)
    return(count_canreg(
      x,
      age_breaks = age_breaks,
      label_tail = label_tail,
      cancer_type = cancer_type,
      strategy = strategy,
      quiet = quiet,
      by_regicode = by_regicode,
      sum_regicode = sum_regicode,
      drop_missing_pop = FALSE,
      drop_invalid_pop = FALSE
    ))
  }
  UseMethod("count_canreg", x)
}

#' @rdname count_canreg
#' @method count_canreg canregs
#' @param ... Additional arguments passed to the method for individual
#'    `canreg` objects.
#' @export
#'
#' @examples
#' # Count object with class of `canregs`
#' fbsw <- count_canreg(canregs, cancer_type = "small")
#'
count_canreg.canregs <- function(
  x,
  ...,
  strategy = c("batch", "registry"),
  drop_missing_pop = FALSE,
  quiet = TRUE,
  by_regicode = FALSE,
  sum_regicode = TRUE,
  drop_invalid_pop = FALSE
) {
  if (drop_missing_pop || drop_invalid_pop) {
    return(count_canreg(
      x,
      ...,
      strategy = strategy,
      quiet = quiet,
      by_regicode = by_regicode,
      sum_regicode = sum_regicode,
      drop_missing_pop = drop_missing_pop,
      drop_invalid_pop = drop_invalid_pop
    ))
  }
  check_drop_missing_pop(drop_missing_pop)
  check_registry_count_options(by_regicode, sum_regicode)
  if (by_regicode) {
    x <- counting_sources(x, sum_regicode, drop_missing_pop)
  }
  strategy <- match.arg(strategy)
  if (
    strategy == "batch" && !any(vapply(x, needs_source_counting, logical(1)))
  ) {
    return(count_canreg_batch(
      x,
      ...,
      drop_missing_pop = drop_missing_pop,
      quiet = quiet
    ))
  }

  res <- purrr::map(
    x,
    count_canreg,
    ...,
    drop_missing_pop = drop_missing_pop,
    quiet = quiet,
    .progress = if (quiet) FALSE else "Counting canregs #"
  )
  structure(res, class = c("fbswicds", "list"))
}

count_canreg_batch <- function(
  x,
  age_breaks = c(0, 1, seq(5, 85, 5)),
  label_tail = NULL,
  cancer_type = "big",
  drop_missing_pop = FALSE,
  quiet = TRUE
) {
  check_drop_missing_pop(drop_missing_pop)
  if (length(x) == 0L) {
    return(structure(
      list(),
      names = names(x),
      class = c("fbswicds", "list")
    ))
  }

  progress <- if (!quiet) {
    cli::cli_progress_bar(
      "Counting canregs #",
      total = 6L * length(x) + 1L,
      format = "{cli::pb_name} {cli::pb_bar} {cli::pb_percent} | {cli::pb_status}"
    )
  }
  if (!quiet) {
    on.exit(cli::cli_progress_done(id = progress), add = TRUE)
  }
  if (!quiet) {
    cli::cli_progress_update(id = progress, status = "Preparing populations")
  }

  registry_index <- rlang::sym(".canreg_index")
  regi_num <- rlang::sym("regi_num")
  year <- rlang::sym("year")
  cancer <- rlang::sym("cancer")
  agegrp <- rlang::sym("agegrp")
  c44 <- rlang::sym("c44")
  fbs <- rlang::sym("fbs")
  sws <- rlang::sym("sws")
  mv <- rlang::sym("mv")
  ub <- rlang::sym("ub")
  sub <- rlang::sym("sub")
  mvs <- rlang::sym("mvs")
  dco <- rlang::sym("dco")
  mult <- rlang::sym("mult")
  basi <- rlang::sym("basi")
  icd10 <- rlang::sym("icd10")
  morp <- rlang::sym("morp")
  topo <- rlang::sym("topo")

  prepared <- vector("list", length(x))
  for (index in seq_along(x)) {
    registry <- filter_population_years(
      x[[index]],
      c("FBcases", "SWcases"),
      "POP",
      drop_missing_pop
    )
    fb <- registry$FBcases
    fb[[".canreg_index"]] <- index
    sw <- registry$SWcases
    sw[[".canreg_index"]] <- index
    pop <- count_population(
      registry,
      age_breaks = age_breaks,
      label_tail = label_tail,
      cancer_type = cancer_type,
      quiet = quiet
    )
    pop[[".canreg_index"]] <- index
    prepared[[index]] <- list(FBcases = fb, SWcases = sw, POP = pop)
    if (!quiet) {
      cli::cli_progress_update(
        id = progress,
        set = index,
        status = paste0("Preparing registry ", index, "/", length(x))
      )
    }
  }
  if (!quiet) {
    cli::cli_progress_update(
      id = progress,
      status = "Cleaning and aggregating cases"
    )
  }
  fb_raw <- purrr::map(prepared, "FBcases") |>
    bind_rows()
  sw_raw <- purrr::map(prepared, "SWcases") |>
    bind_rows()

  fb_format <- cr_clean(
    structure(fb_raw, class = c("FBcases", class(fb_raw))),
    age_breaks = age_breaks,
    label_tail = label_tail,
    cancer_type = cancer_type
  ) |>
    group_by(!!registry_index) |>
    mutate(!!regi_num := row_number()) |>
    ungroup()
  sw_format <- cr_clean(
    structure(sw_raw, class = c("SWcases", class(sw_raw))),
    age_breaks = age_breaks,
    label_tail = label_tail,
    cancer_type = cancer_type
  ) |>
    group_by(!!registry_index) |>
    mutate(!!regi_num := row_number()) |>
    ungroup()

  fb <- drop_sex_cancer(
    fb_format,
    drop_na = c("year", "sex", "agegrp", "cancer")
  )
  sw <- drop_sex_cancer(
    sw_format,
    drop_na = c("year", "sex", "agegrp", "cancer")
  )

  valid_fb <- fb |>
    dplyr::distinct(!!registry_index, !!regi_num)
  valid_sw <- sw |>
    dplyr::distinct(!!registry_index, !!regi_num)
  registr <- bind_rows(
    purrr::map2(x, seq_along(x), function(registry, index) {
      tibble(
        .canreg_index = index,
        regi_num = seq_len(nrow(registry$FBcases)),
        registr = registry$FBcases$registr
      )
    }) |>
      bind_rows() |>
      mutate(source = "FBcases"),
    purrr::map2(x, seq_along(x), function(registry, index) {
      tibble(
        .canreg_index = index,
        regi_num = seq_len(nrow(registry$SWcases)),
        registr = registry$SWcases$registr
      )
    }) |>
      bind_rows() |>
      mutate(source = "SWcases")
  )
  exclude <- bind_rows(
    dplyr::anti_join(
      fb_format,
      valid_fb,
      by = c(".canreg_index", "regi_num")
    ) |>
      mutate(source = "FBcases"),
    dplyr::anti_join(
      sw_format,
      valid_sw,
      by = c(".canreg_index", "regi_num")
    ) |>
      mutate(source = "SWcases")
  ) |>
    left_join(
      registr,
      by = c(".canreg_index", "regi_num", "source")
    ) |>
    mutate(!!topo := as.character(!!topo)) |>
    select(source, registr, everything())
  class(exclude) <- c("FBcases", "FBcases", class(exclude))

  sumvars <- c("fbs", "sws", "mv", "dco", "mvs", "ub", "sub")
  ubs <- c("C26", "C39", "C48", "C76", "C77", "C78", "C79", "C80", "C97")
  res <- fb |>
    mutate(
      !!fbs := 1L,
      !!c44 := as.integer(substr(!!icd10, 1, 3) == "C44"),
      !!mv := as.integer(!!basi %in% 5:7),
      !!dco := as.integer(!!basi == 0),
      !!mvs := as.integer(
        !!morp %in% c("8000", "8001", "8010", "8020", "8021") &
          !!basi %in% 5:7
      ),
      !!ub := as.integer(substr(!!icd10, 1, 3) %in% ubs),
      !!sub := as.integer(substr(!!icd10, 5, 5) == "9")
    )
  if ("mult" %in% names(res)) {
    res <- res |>
      group_by(!!registry_index) |>
      mutate(!!mult := as.integer(!!mult) == 1) |>
      ungroup()
    sumvars <- c(sumvars, "mult")
  }
  if ("id" %in% names(res)) {
    res <- res |>
      group_by(!!registry_index) |>
      mutate(
        ids = {
          ids <- .data$id
          as.integer(
            !is.na(ids) & (duplicated(ids) | duplicated(ids, fromLast = TRUE))
          )
        }
      ) |>
      ungroup()
    sumvars <- c(sumvars, "ids")
  }

  byvars <- c(".canreg_index", "year", "sex", "cancer", "agegrp")
  res <- bind_rows(
    res |>
      select(
        all_of(byvars),
        !!c44,
        all_of(dplyr::setdiff(sumvars, "sws"))
      ),
    sw |>
      mutate(
        !!c44 := as.integer(substr(!!icd10, 1, 3) == "C44"),
        !!sws := 1L
      ) |>
      select(
        all_of(byvars),
        !!c44,
        !!sws
      )
  ) |>
    group_by(across(all_of(byvars)), !!c44) |>
    reframe(across(all_of(sumvars), ~ sum(.x, na.rm = TRUE))) |>
    mutate(across(all_of(sumvars), as.integer))

  fbswicd <- bind_rows(
    group_by(res, across(all_of(byvars))) |>
      reframe(across(all_of(sumvars), sum)),
    group_by(res, across(all_of(dplyr::setdiff(byvars, "cancer")))) |>
      reframe(across(all_of(sumvars), ~ sum(.x, na.rm = TRUE))) |>
      mutate(!!cancer := "60"),
    filter(res, !!c44 == 0) |>
      group_by(across(all_of(dplyr::setdiff(byvars, "cancer")))) |>
      reframe(across(all_of(sumvars), ~ sum(.x, na.rm = TRUE))) |>
      mutate(!!cancer := "61")
  )

  registry_years <- bind_rows(
    fb |> select(!!registry_index, year),
    sw |> select(!!registry_index, year)
  ) |>
    dplyr::distinct()
  cancer_codes <- unique(c(get_cancer(cancer_type), fbswicd[["cancer"]]))
  age_levels <- levels(res$agegrp)
  fbswicd <- expand_grid(
    registry_years,
    sex = c("1", "2"),
    cancer = cancer_codes,
    agegrp = factor(age_levels, levels = age_levels)
  ) |>
    left_join(fbswicd, by = byvars) |>
    mutate(across(all_of(sumvars), ~ tidyr::replace_na(.x, 0))) |>
    standardize_year_sex()

  sitemorp <- fb |>
    group_by(
      !!registry_index,
      !!!rlang::syms(c("year", "sex", "cancer"))
    ) |>
    reframe(
      !!icd10 := list(ctp(!!icd10)),
      !!morp := list(ctp(!!morp))
    ) |>
    standardize_year_sex()

  pop <- purrr::map(prepared, "POP") |>
    bind_rows() |>
    standardize_year_sex()

  if (!quiet) {
    cli::cli_progress_update(
      id = progress,
      set = length(x) + 1L,
      status = "Assembling registry results"
    )
  }
  split_result <- function(data, label, offset) {
    purrr::map(seq_along(x), function(index) {
      result <- data[data[[".canreg_index"]] == index, , drop = FALSE] |>
        select(-any_of(".canreg_index"))
      if (!quiet) {
        cli::cli_progress_update(
          id = progress,
          set = offset + index,
          status = paste0(label, ": ", index, "/", length(x))
        )
      }
      result
    })
  }
  fbswicd_split <- split_result(fbswicd, "Splitting counts", length(x) + 1L)
  sitemorp_split <- split_result(
    sitemorp,
    "Splitting site/morphology",
    2L * length(x) + 1L
  )
  pop_split <- split_result(pop, "Splitting population", 3L * length(x) + 1L)
  exclude_split <- purrr::map(
    split_result(exclude, "Splitting exclusions", 4L * length(x) + 1L),
    structure,
    class = class(exclude)
  )
  result <- purrr::map(seq_along(x), function(index) {
    registry_result <- structure(
      list(
        regicode = as.character(x[[index]]$regicode),
        fbswicd = fbswicd_split[[index]],
        sitemorp = sitemorp_split[[index]],
        pop = pop_split[[index]],
        exclude = exclude_split[[index]]
      ),
      class = c("fbswicd", "list")
    )
    if (!quiet) {
      cli::cli_progress_update(
        id = progress,
        set = 5L * length(x) + 1L + index,
        status = paste0("Assembling registry results: ", index, "/", length(x))
      )
    }
    registry_result
  })
  structure(result, names = names(x), class = c("fbswicds", "list"))
}

#' @rdname count_canreg
#' @method count_canreg canreg
#' @export
#'
#' @examples
#' # Count object with class of `canreg`
#' fbsw <- count_canreg(canregs[[1]], cancer_type = "big")
#'
count_canreg.canreg <- function(
  x,
  age_breaks = c(0, 1, seq(5, 85, 5)),
  label_tail = NULL,
  cancer_type = "big",
  strategy = c("batch", "registry"),
  drop_missing_pop = FALSE,
  quiet = TRUE,
  by_regicode = FALSE,
  sum_regicode = TRUE,
  drop_invalid_pop = FALSE
) {
  if (drop_missing_pop || drop_invalid_pop) {
    return(count_canreg(
      x,
      age_breaks = age_breaks,
      label_tail = label_tail,
      cancer_type = cancer_type,
      strategy = strategy,
      quiet = quiet,
      by_regicode = by_regicode,
      sum_regicode = sum_regicode,
      drop_missing_pop = drop_missing_pop,
      drop_invalid_pop = drop_invalid_pop
    ))
  }
  check_drop_missing_pop(drop_missing_pop)
  check_registry_count_options(by_regicode, sum_regicode)
  if (by_regicode) {
    inputs <- counting_sources(
      structure(list(x), class = c("canregs", "list")),
      sum_regicode,
      drop_missing_pop
    )
    return(count_canreg(
      inputs,
      age_breaks = age_breaks,
      label_tail = label_tail,
      cancer_type = cancer_type,
      strategy = strategy,
      drop_missing_pop = drop_missing_pop,
      quiet = quiet
    ))
  }
  if (has_source_components(x)) {
    sources <- split_registry_sources(x)
    # The recursive single-source count must not re-enter this branch.
    sources <- lapply(sources, function(source) {
      source$POP$regicode <- NULL
      source
    })
    counted <- lapply(
      sources,
      count_canreg,
      age_breaks = age_breaks,
      label_tail = label_tail,
      cancer_type = cancer_type,
      drop_missing_pop = drop_missing_pop,
      quiet = quiet
    )
    return(cr_merge(
      structure(counted, class = c("fbswicds", "list")),
      regicode = x$regicode
    ))
  }
  x <- filter_population_years(
    x,
    c("FBcases", "SWcases"),
    "POP",
    drop_missing_pop
  )
  regi_num <- rlang::sym("regi_num")
  format <- purrr::map(
    x[c("FBcases", "SWcases")],
    cr_clean,
    age_breaks = age_breaks,
    label_tail = label_tail,
    cancer_type = cancer_type
  )
  format$POP <- count_population(
    x,
    age_breaks,
    label_tail,
    cancer_type,
    quiet = quiet
  )
  format$regicode <- x$regicode
  fb <- drop_sex_cancer(
    format$FBcases,
    drop_na = c("year", "sex", "agegrp", "cancer")
  )
  sw <- drop_sex_cancer(
    format$SWcases,
    drop_na = c("year", "sex", "agegrp", "cancer")
  )
  exclude <- bind_rows(
    format$FBcases |>
      filter(!!regi_num %nin% fb[["regi_num"]]) |>
      mutate(
        source = "FBcases",
        .before = everything(),
        registr = x$FBcases$registr[!!regi_num]
      ),
    format$SWcases |>
      filter(!!regi_num %nin% sw[["regi_num"]]) |>
      mutate(
        source = "SWcases",
        .before = everything(),
        registr = x$SWcases$registr[!!regi_num]
      )
  ) |>
    mutate(topo = as.character(topo))

  year <- rlang::sym("year")
  sex <- rlang::sym("sex")
  cancer <- rlang::sym("cancer")
  sumvars <- c("fbs", "sws", "mv", "dco", "mvs", "ub", "sub")

  ubs <- c("C26", "C39", "C48", "C76", "C77", "C78", "C79", "C80", "C97")
  basi <- rlang::sym("basi")
  icd10 <- rlang::sym("icd10")
  topo <- rlang::sym("topo")
  morp <- rlang::sym("morp")
  byvars <- c("year", "sex", "cancer", "agegrp")

  c44 <- rlang::sym("c44")
  fbs <- rlang::sym("fbs")
  sws <- rlang::sym("sws")
  mv <- rlang::sym("mv")
  ub <- rlang::sym("ub")
  sub <- rlang::sym("sub")
  mvs <- rlang::sym("mvs")
  dco <- rlang::sym("dco")
  mult <- rlang::sym("mult")

  res <- fb |>
    mutate(
      !!fbs := 1L,
      !!c44 := as.integer(substr(!!icd10, 1, 3) == "C44"),
      !!mv := as.integer(!!basi %in% 5:7),
      !!dco := as.integer(!!basi == 0),
      !!mvs := as.integer(
        !!morp %in% c("8000", "8001", "8010", "8020", "8021") & !!basi %in% 5:7
      ),
      !!ub := as.integer(substr(!!icd10, 1, 3) %in% ubs),
      !!sub := as.integer(substr(!!icd10, 5, 5) == "9")
    )
  if ("mult" %in% names(res)) {
    res <- dplyr::mutate(res, !!mult := as.integer(!!mult) == 1)
    sumvars <- c(sumvars, "mult")
  }
  if ("id" %in% names(res)) {
    ids <- res[["id"]]
    res$ids <- as.integer(
      !is.na(ids) & (duplicated(ids) | duplicated(ids, fromLast = TRUE))
    )
    sumvars <- c(sumvars, "ids")
  }
  res <- bind_rows(
    res |>
      select(
        !!!rlang::syms(byvars),
        !!c44,
        all_of(dplyr::setdiff(sumvars, "sws"))
      ),
    sw |>
      mutate(!!c44 := as.integer(substr(!!icd10, 1, 3) == "C44")) |>
      dplyr::transmute(
        !!!rlang::syms(byvars),
        !!c44,
        !!sws := 1L
      )
  ) |>
    group_by(!!!rlang::syms(byvars), !!c44) |>
    reframe(across(all_of(sumvars), ~ sum(.x, na.rm = TRUE))) |>
    mutate(across(all_of(sumvars), as.integer))

  # Construct the `fbswicd`
  fbswicd <- bind_rows(
    group_by(res, !!!rlang::syms(byvars)) |>
      reframe(across(all_of(sumvars), sum)),
    group_by(res, !!!rlang::syms(dplyr::setdiff(byvars, "cancer"))) |>
      reframe(across(all_of(sumvars), ~ sum(.x, na.rm = TRUE))) |>
      mutate(!!cancer := "60"),
    filter(res, !!c44 == 0) |>
      group_by(!!!rlang::syms(dplyr::setdiff(byvars, "cancer"))) |>
      reframe(across(all_of(sumvars), ~ sum(.x, na.rm = TRUE))) |>
      mutate(!!cancer := "61")
  )

  years <- unique(c(pluck(fb, "year"), pluck(sw, "year")))
  # expand full combinations
  fbswicd <- expand_grid(
    year = years,
    sex = c("1", "2"),
    cancer = unique(c(get_cancer(cancer_type), fbswicd[["cancer"]])),
    agegrp = factor(levels(res$agegrp), levels = levels(res$agegrp))
  ) |>
    left_join(fbswicd, by = byvars, ) |>
    mutate(across(all_of(sumvars), ~ tidyr::replace_na(.x, 0))) |>
    standardize_year_sex()

  # Count the sub-sites and morphology codes
  sitemorp <- fb |>
    group_by(!!!rlang::syms(c("year", "sex", "cancer"))) |>
    reframe(
      !!icd10 := list(ctp(!!icd10)),
      !!morp := list(ctp(!!morp))
    ) |>
    standardize_year_sex()

  # construct the result list
  res <- list(
    regicode = purrr::pluck(format, "regicode"),
    fbswicd = fbswicd,
    sitemorp = sitemorp,
    pop = purrr::pluck(format, "POP") |> standardize_year_sex(),
    exclude = exclude |> standardize_year_sex()
  )

  if ("regicode" %in% names(x$POP)) {
    code <- registry_sources(x)
    for (part in c("fbswicd", "pop", "sitemorp", "exclude")) {
      res[[part]][["regicode"]] <- rep(code, nrow(res[[part]]))
      res[[part]] <- res[[part]][c(
        "regicode",
        setdiff(names(res[[part]]), "regicode")
      )]
    }
    res$source_regicodes <- code
  }

  attr(res, "class") <- c("fbswicd", class(res))

  return(res)
}


count_population <- function(
  registry,
  age_breaks,
  label_tail,
  cancer_type,
  quiet = FALSE
) {
  if (has_source_components(registry)) {
    sources <- split_registry_sources(registry)
    frames <- lapply(
      sources,
      count_population,
      age_breaks = age_breaks,
      label_tail = label_tail,
      cancer_type = cancer_type,
      quiet = quiet
    )
    return(
      dplyr::bind_rows(frames) |>
        dplyr::group_by(.data$year, .data$sex, .data$agegrp) |>
        dplyr::summarise(
          dplyr::across(dplyr::any_of(c("rks", "death")), sum_population),
          .groups = "drop"
        )
    )
  }
  pop <- registry$POP
  clean_population(pop, age_breaks, label_tail, allow_missing_rks = TRUE)
}


check_registry_count_options <- function(by_regicode, sum_regicode) {
  for (name in c("by_regicode", "sum_regicode")) {
    value <- get(name)
    if (!is.logical(value) || length(value) != 1L || is.na(value)) {
      stop("`", name, "` must be TRUE or FALSE.", call. = FALSE)
    }
  }
}

has_source_components <- function(x) {
  length(registry_sources(x)) > 1L || !is.null(x$source_regicodes)
}

counting_sources <- function(x, sum_regicode, drop_missing_pop = FALSE) {
  pieces <- unlist(lapply(x, split_registry_sources), recursive = FALSE)
  pieces <- lapply(
    pieces,
    filter_population_years,
    parts = c("FBcases", "SWcases", "SFcases"),
    population_part = "POP",
    drop = drop_missing_pop
  )
  codes <- vapply(pieces, function(z) z$regicode, character(1))
  repeated <- unique(codes[duplicated(codes)])
  if (length(repeated) && !sum_regicode) {
    locations <- vapply(
      repeated,
      function(code) {
        members <- which(vapply(
          x,
          function(z) code %in% registry_sources(z),
          logical(1)
        ))
        paste0(code, " (members: ", paste(members, collapse = ", "), ")")
      },
      character(1)
    )
    stop(
      "Repeated source regicode: ",
      paste(locations, collapse = "; "),
      ". Set `sum_regicode = TRUE` to add cases and population.",
      call. = FALSE
    )
  }
  result <- lapply(sort(unique(codes), method = "radix"), function(code) {
    chunks <- pieces[codes == code]
    if (length(chunks) == 1L) {
      return(chunks[[1]])
    }
    # Complete each population independently before adding repeated sources.
    years <- unique(unlist(lapply(chunks, function(z) population_years(z$POP))))
    populations <- lapply(
      chunks,
      complete_merge_population,
      component = "POP",
      covered_years = years
    )
    pop <- dplyr::bind_rows(populations) |>
      dplyr::group_by(.data$year, .data$sex, .data$agegrp) |>
      dplyr::summarise(
        dplyr::across(dplyr::any_of(c("rks", "death")), sum_population),
        .groups = "drop"
      )
    out <- chunks[[1]]
    for (part in c("FBcases", "SWcases", "SFcases")) {
      available <- chunks[vapply(
        chunks,
        function(z) is.data.frame(z[[part]]),
        logical(1)
      )]
      if (length(available)) out[[part]] <- cmerge(available, part)
    }
    out$POP <- structure(pop, class = unique(c("POP", class(pop))))
    out
  })
  structure(
    result,
    names = sort(unique(codes), method = "radix"),
    class = c("canregs", "list")
  )
}

needs_source_counting <- function(x) {
  has_source_components(x) || "regicode" %in% names(x$POP)
}
