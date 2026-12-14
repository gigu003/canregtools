#' Merge elements from objects of class `canregs`, `fbswicds`, or `asrs`
#'
#' @description
#' Merge elements from object with class of `canregs`, `fbswicds`, `asrs`,
#' `qualities`, `age_rates`, or `summaries` into object with class of `canreg`,
#' `fbswicd`, `asr`, `quality`, `age_rate`, or `summary`.
#'
#' @rdname cr_merge
#' @param data An object with class of `canregs`, `fbswicds`, `asrs`,
#'        `qualities`, `age_rates`, or `summaries`.
#'
#' @param ... Arguments passed to methods.
#' @return An object with merged elements.
#' @param regicode Optional scalar identifier for a merged `canreg` or
#'   `fbswicd`. By default, six-digit source codes use their common city
#'   (first four digits plus `00`) or province (first two plus `0000`).
#'   Other combinations use `merged:` plus URL-encoded source identifiers.
#' @details Registry data retain a source `regicode` column in every component.
#'   Raw population retains its original age structure. Counted population is
#'   completed separately for each input before combining like source strata;
#'   missing values are retained. `source_regicodes` records original sources.
#'   An inferred administrative code denotes a common parent, not complete
#'   coverage of that area. Nested merges retain original source identifiers.
#'   Counted summary group identifiers are recorded in `group_regicodes` when
#'   they differ from original sources and the top-level identifier.
#'   Repeated raw sources are added without deduplication; their populations
#'   are completed on the default 19-group schedule before addition.
#'   ASR event metadata is retained for compatible inputs; mixing incidence
#'   and mortality ASR inputs causes an error.
#' @export
#'
cr_merge <- function(data, ...) {
  UseMethod("cr_merge", data)
}

#' @rdname cr_merge
#' @method cr_merge canregs
#' @export
#' @examples
#' data("canregs")
#' canreg <- cr_merge(canregs)
#' class(canreg)
#'
cr_merge.canregs <- function(data, regicode = NULL, ...) {
  sources <- merge_source_codes(data)
  repeated <- unlist(lapply(data, registry_sources), use.names = FALSE)
  repeated <- unique(repeated[duplicated(repeated)])
  if (length(repeated)) {
    data <- counting_sources(data, sum_regicode = TRUE)
  }
  regicode <- merged_regicode(sources, regicode)
  fb <- cmerge(data, "FBcases")
  sw <- cmerge(data, "SWcases")
  has_sf <- vapply(data, function(x) is.data.frame(x$SFcases), logical(1))
  if (any(has_sf)) {
    sf <- cmerge(data[has_sf], "SFcases")
  }

  pop <- cmerge(data, "POP")
  class(pop) <- unique(c("POP", class(pop)))

  res <- structure(
    list(regicode = regicode, FBcases = fb, SWcases = sw),
    class = c("canreg", "list")
  )

  if (any(has_sf)) {
    res <- append(res, list(SFcases = sf))
  }

  res <- append(res, list(POP = pop))
  res$source_regicodes <- sources
  class(res) <- c("canreg", "list")
  return(res)
}

#' @rdname cr_merge
#' @method cr_merge fbswicds
#' @export
#' @examples
#' # Merge obejct with class of `fbswicds` into obejct with class of `fbswicd`
#' fbsws <- count_canreg(canregs)
#' fbsw <- cr_merge(fbsws)
#'
cr_merge.fbswicds <- function(data, regicode = NULL, ...) {
  sources <- merge_source_codes(data)
  regicode <- merged_regicode(sources, regicode)
  site <- rlang::sym("icd10")
  morp <- rlang::sym("morp")
  accept_vars <- regicode_vars()
  gvars <- c("regicode", "year", "sex", "agegrp", "cancer")

  supported_stats <- c(
    "fbs",
    "sws",
    "mv",
    "ub",
    "sub",
    "mvs",
    "dco",
    "ids",
    "mult"
  )
  statistic_sets <- lapply(data, function(x) {
    intersect(supported_stats, names(x$fbswicd))
  })
  same_schema <- vapply(
    statistic_sets,
    setequal,
    logical(1),
    y = statistic_sets[[1]]
  )
  if (!all(same_schema)) {
    stop("All `fbswicd` objects must contain the same statistic columns.")
  }
  svars <- supported_stats[supported_stats %in% statistic_sets[[1]]]
  if (!"fbs" %in% svars) {
    stop("Each `fbswicd` object must contain the required `fbs` column.")
  }

  fbswicd <- cmerge(data, nested = "fbswicd")
  fbswicd <- fbswicd |>
    group_by(!!!rlang::syms(gvars)) |>
    reframe(across(c(!!!rlang::syms(svars)), sum)) |>
    standardize_year_sex()
  covered_years <- unique(unlist(
    lapply(data, function(x) population_years(x$pop)),
    use.names = FALSE
  ))
  population_inputs <- lapply(data, function(x) {
    x$pop <- complete_merge_population(x, "pop", covered_years)
    x
  })
  pop <- cmerge(population_inputs, nested = "pop")
  sum_vars <- dplyr::setdiff(
    names(pop),
    c(accept_vars, "year", "sex", "agegrp")
  ) |>
    rlang::syms()
  pop <- pop |>
    group_by(!!!rlang::syms(dplyr::setdiff(gvars, "cancer"))) |>
    reframe(across(c(!!!sum_vars), sum_population)) |>
    standardize_year_sex()
  result <- list(regicode = regicode, fbswicd = fbswicd)
  has_sitemorp <- vapply(data, function(x) "sitemorp" %in% names(x), logical(1))
  if (any(has_sitemorp)) {
    sitemorp <- cmerge(data[has_sitemorp], nested = "sitemorp")
    result$sitemorp <- sitemorp |>
      group_by(!!!rlang::syms(dplyr::setdiff(gvars, "agegrp"))) |>
      reframe(
        !!site := list(combine_tp(!!site)),
        !!morp := list(combine_tp(!!morp))
      ) |>
      standardize_year_sex()
  }
  result$pop <- pop
  result$source_regicodes <- sources
  group_frames <- result[intersect(
    c("fbswicd", "pop", "sitemorp"),
    names(result)
  )]
  groups <- sort(
    unique(unlist(
      lapply(group_frames, function(frame) {
        as.character(frame$regicode)
      }),
      use.names = FALSE
    )),
    method = "radix"
  )
  if (any(!groups %in% union(regicode, sources))) {
    result$group_regicodes <- groups
  }
  has_exclude <- vapply(data, function(x) "exclude" %in% names(x), logical(1))
  if (any(has_exclude)) {
    result$exclude <- cmerge(data[has_exclude], nested = "exclude") |>
      standardize_year_sex()
  }
  structure(result, class = c("fbswicd", "list"))
}


#' @rdname cr_merge
#' @method cr_merge asrs
#' @export
#' @examples
#' # Merge obejct with class of `asrs` into object with class of `asr`
#' asrs <- create_asr(canregs, year, sex, cancer, collapse = FALSE)
#' asr <- cr_merge(asrs)
#'
cr_merge.asrs <- function(data, ...) {
  event <- asr_event(data)
  result <- cmerge(data)
  if (!is.null(event)) {
    attr(result, "event") <- event
  }
  result
}

#' @rdname cr_merge
#' @method cr_merge qualities
#' @export
#' @examples
#' # Merge obejct with class of `qualities` into object with class of `quality`
#' quas <- create_quality(canregs, year, sex, cancer, collapse = FALSE)
#' qua <- cr_merge(quas)
#'
cr_merge.qualities <- function(data, ...) {
  cmerge(data)
}

#' @rdname cr_merge
#' @method cr_merge age_rates
#' @export
#' @examples
#' # Merge obejct with class of `age_rates` into object with class of `age_rate`
#' agerates <- create_age_rate(canregs, year, sex, cancer, collapse = FALSE)
#' agerate <- cr_merge(agerates)
#'
cr_merge.age_rates <- function(data, ...) {
  cmerge(data)
}

#' @rdname cr_merge
#' @method cr_merge site_morps
#' @export
cr_merge.site_morps <- function(data, ...) {
  if (
    !is.data.frame(data[[1]]) &&
      is.list(data[[1]]) &&
      all(c("icd10", "morp") %in% names(data[[1]]))
  ) {
    return(list(
      icd10 = cmerge(data, nested = "icd10"),
      morp = cmerge(data, nested = "morp")
    ))
  }

  cmerge(data)
}

#' @rdname cr_merge
#' @method cr_merge checks
#' @export
#'
cr_merge.checks <- function(data, ...) {
  cmerge(data)
}

#' @rdname cr_merge
#' @method cr_merge summaries
#' @export
#' @examples
#' # Merge obejct with class of `summaries` into object with class of `summary`
#' summs <- summary(canregs, collapse = FALSE)
#' summ <- cr_merge(summs)
#'
cr_merge.summaries <- function(data, ...) {
  res <- purrr::map(data, function(f) {
    purrr::map(f, function(x) {
      if (length(x) > 1) {
        paste(x, collapse = ", ")
      } else if (length(x) == 0) {
        " "
      } else {
        x
      }
    }) |>
      as.data.frame()
  })

  structure(cmerge(res), class = c("summary", "list"))
}

#' Merge list
#'
#' @param data A list to be merged.
#' @param nested A nested list element name, if applicable.
#'
#' @return A merged data frame with an `regicode` column as the first column.
#' @noRd
cmerge <- function(data, nested = NULL) {
  frames <- lapply(seq_along(data), function(i) {
    frame <- if (is.null(nested)) data[[i]] else data[[i]][[nested]]
    if (!"regicode" %in% names(frame)) {
      code <- data[[i]][["regicode"]]
      if (is.null(code)) {
        code <- if (is.null(names(data))) as.character(i) else names(data)[[i]]
      }
      if (length(code) != 1L) {
        stop("Cannot recover source identifiers from an aggregated component.")
      }
      frame[["regicode"]] <- rep(as.character(code), nrow(frame))
    } else {
      frame[["regicode"]] <- as.character(frame[["regicode"]])
    }
    frame[c("regicode", setdiff(names(frame), "regicode"))]
  })
  standardize_year_sex(dplyr::bind_rows(frames))
}

registry_sources <- function(x) {
  sources <- x$source_regicodes
  if (is.null(sources)) {
    frames <- x[vapply(x, is.data.frame, logical(1))]
    sources <- unique(unlist(
      lapply(frames, function(frame) frame[["regicode"]]),
      use.names = FALSE
    ))
    if (!length(sources)) sources <- x$regicode
  }
  sources <- as.character(sources)
  if (!length(sources) || anyNA(sources) || any(!nzchar(trimws(sources)))) {
    stop("Registry sources must have non-empty identifiers.", call. = FALSE)
  }
  sort(unique(sources), method = "radix")
}

merge_source_codes <- function(data) {
  if (!length(data)) {
    stop("Cannot merge an empty registry list.", call. = FALSE)
  }
  sort(
    unique(unlist(lapply(data, registry_sources), use.names = FALSE)),
    method = "radix"
  )
}

merged_regicode <- function(sources, regicode = NULL) {
  if (!is.null(regicode)) {
    if (
      length(regicode) != 1L ||
        is.na(regicode) ||
        !nzchar(trimws(as.character(regicode)))
    ) {
      stop("`regicode` must be one non-empty identifier.", call. = FALSE)
    }
    return(as.character(regicode))
  }
  if (length(sources) == 1L) {
    return(sources)
  }
  if (all(grepl("^[0-9]{6}$", sources))) {
    if (length(unique(substr(sources, 1, 4))) == 1L) {
      return(paste0(substr(sources[[1]], 1, 4), "00"))
    }
    if (length(unique(substr(sources, 1, 2))) == 1L) {
      return(paste0(substr(sources[[1]], 1, 2), "0000"))
    }
  }
  paste0(
    "merged:",
    paste(
      vapply(
        sources,
        utils::URLencode,
        character(1),
        reserved = TRUE,
        repeated = TRUE
      ),
      collapse = "+"
    )
  )
}

# Split all components together; legacy pooled populations cannot be reversed.
split_registry_sources <- function(x, sources = registry_sources(x)) {
  parts <- names(x)[vapply(x, is.data.frame, logical(1))]
  for (part in parts) {
    frame <- x[[part]]
    if (!"regicode" %in% names(frame)) {
      if (length(sources) > 1L && nrow(frame)) {
        stop(
          "Cannot split `",
          part,
          "`: source regicode column is missing.",
          call. = FALSE
        )
      }
      frame$regicode <- rep(sources[[1]], nrow(frame))
    }
    code <- as.character(frame$regicode)
    if (anyNA(code) || any(!code %in% sources)) {
      stop("Invalid source regicode in `", part, "`.", call. = FALSE)
    }
    frame$regicode <- code
    x[[part]] <- frame
  }
  result <- lapply(sources, function(code) {
    out <- x
    out$regicode <- code
    out$source_regicodes <- NULL
    out$group_regicodes <- NULL
    for (part in parts) {
      frame <- x[[part]]
      out[[part]] <- frame[frame$regicode == code, , drop = FALSE]
    }
    out
  })
  stats::setNames(result, sources)
}
