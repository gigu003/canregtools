#' Split registry data by registry code
#'
#' @param x A `canreg` or `fbswicd` object.
#' @return A named `canregs` or `fbswicds` list, respectively, even for a
#'   single group. Each member's identifier matches its list name.
#' @details Splitting follows the identifiers stored in the component tables.
#'   Summary groups produced by [cr_reframe()] are returned at their current
#'   level of aggregation. A nonempty component without a registry column
#'   can only be assigned when there is one group. For multiple summary groups,
#'   exclusions are assigned by matching their row codes to group codes.
#'   Exclusions without a matching group are omitted with a warning.
#' @seealso [cr_merge()]
#' @export
#' @examples
#' cr_split(cr_merge(canregs))
cr_split <- function(x) {
  if (!is.list(x) || !inherits(x, c("canreg", "fbswicd"))) {
    stop("`x` must be a canreg or fbswicd object.", call. = FALSE)
  }
  counted <- inherits(x, "fbswicd")
  required <- if (counted) {
    c("fbswicd", "pop")
  } else {
    c("FBcases", "SWcases", "POP")
  }
  if (!all(vapply(x[required], is.data.frame, logical(1)))) {
    stop("Required component tables are missing or invalid.", call. = FALSE)
  }

  groups <- registry_sources(x)
  exclusions <- NULL
  summary_groups <- FALSE
  if (counted) {
    frames <- x[intersect(c(required, "sitemorp"), names(x))]
    codes <- unique(as.character(unlist(
      lapply(frames, "[[", "regicode"),
      use.names = FALSE
    )))
    if (length(x$group_regicodes) || any(!codes %in% groups)) {
      summary_groups <- TRUE
      groups <- sort(unique(c(x$group_regicodes, codes)), method = "radix")
      if (anyNA(groups) || any(!nzchar(trimws(groups)))) {
        stop(
          "Summary group codes must be non-empty identifiers.",
          call. = FALSE
        )
      }
      exclusions <- x$exclude
      x$exclude <- NULL
    }
  }

  result <- split_registry_sources(x, sources = groups)
  if (summary_groups && length(groups) == 1L) {
    result[[1]]$source_regicodes <- x$source_regicodes
  }
  if (is.data.frame(exclusions)) {
    if (length(groups) == 1L) {
      result[[1]]$exclude <- exclusions
    } else {
      codes <- exclusions[["regicode"]]
      matched <- if (is.null(codes)) {
        rep(FALSE, nrow(exclusions))
      } else {
        codes %in% groups
      }
      if (any(!matched)) {
        warning(
          "Some exclusion rows could not be assigned to a summary group.",
          call. = FALSE
        )
      }
      for (code in groups) {
        rows <- if (is.null(codes)) {
          integer()
        } else {
          which(matched & codes == code)
        }
        result[[code]]$exclude <- exclusions[rows, , drop = FALSE]
      }
    }
  }
  structure(result, class = c(if (counted) "fbswicds" else "canregs", "list"))
}
