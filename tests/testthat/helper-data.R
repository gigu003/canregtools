data("canregs", package = "canregtools")

# Compute the complete integration fixture only when a test first needs it.
delayedAssign("fbsws", count_canreg(canregs))

# Keep complete age schedules, both sexes, all registry mappings and total rows.
# Boundary tests do not need the full cancer classification grid.
delayedAssign("small_fbsws", {
  lapply(fbsws, function(x) {
    for (part in c("fbswicd", "sitemorp")) {
      x[[part]] <- x[[part]][
        x[[part]]$cancer %in% c("101", "114", "60", "61"),
      ]
    }
    x
  }) |>
    structure(class = class(fbsws))
})

# Preserve raw schemas and population, with four cases per sex and event.
delayedAssign("small_canregs", {
  lapply(canregs, function(x) {
    for (part in c("FBcases", "SWcases")) {
      rows <- unlist(
        lapply(c("1", "2"), function(sex) {
          head(which(as.character(x[[part]]$sex) == sex), 4L)
        }),
        use.names = FALSE
      )
      x[[part]] <- x[[part]][rows, , drop = FALSE]
    }
    x
  }) |>
    structure(class = class(canregs))
})
delayedAssign("small_raw_counts", count_canreg(small_canregs))
