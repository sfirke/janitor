#' Add `tabyl` attributes to a data.frame
#'
#' @description
#' A `tabyl` is a `data.frame` containing counts of a variable or
#' co-occurrences of two variables (a.k.a., a contingency table or crosstab).
#' This specialized kind of data.frame has attributes that enable `adorn_`
#' functions to be called for precise formatting and presentation of results.
#' E.g., display results as a mix of percentages, Ns, add totals rows or
#' columns, rounding options, in the style of Microsoft Excel PivotTable.
#'
#' A `tabyl` can be the result of a call to `janitor::tabyl()`, in which case
#' these attributes are added automatically.  This function adds `tabyl` class
#' attributes to a data.frame that isn't the result of a call to `tabyl` but
#' meets the requirements of a two-way tabyl: 1) First column contains values of
#' variable 1 2) Column names 2:n are the values of variable 2 3) Numeric values
#' in columns 2:n are counts of the co-occurrences of the two variables.*
#'
#' * = this is the ideal form of a `tabyl`, but janitor's `adorn_` functions tolerate
#'   and ignore non-numeric columns in positions 2:n.
#'
#' For instance, the result of [dplyr::count()] followed by [tidyr::pivot_wider()]
#' can be treated as a `tabyl`.
#'
#' The result of calling [tabyl()] on a single variable is a special class of
#' one-way tabyl; this function only pertains to the two-way tabyl.
#'
#' @param dat a data.frame with variable values in the first column and numeric
#'   values in all other columns.
#' @param axes is this a two_way tabyl or a one_way tabyl?  If this function is
#'   being called by a user, this should probably be "2".  One-way tabyls are
#'   created by `tabyl` but are a special case.
#' @param row_var_name (optional) the name of the variable in the row dimension;
#'   used by `adorn_title()`.
#' @param col_var_name (optional) the name of the variable in the column
#'   dimension; used by `adorn_title()`.
#' @return Returns the same data.frame, but with the additional class of "tabyl"
#'   and the attribute "core".  If `dat` is a `tabyl` that lost its attributes
#'   (e.g., after [dplyr::mutate()] or [dplyr::select()]) and no longer holds
#'   whole-number counts, no "core" is attached.
#' @export
#' @examples
#' as_tabyl(mtcars)
#'
as_tabyl <- function(dat, axes = 2, row_var_name = NULL, col_var_name = NULL) {
  if (!axes %in% 1:2) {
    stop("axes must be either 1 or 2")
  }

  # check whether input meets requirements
  if (!is.data.frame(dat)) {
    stop("input must be a data.frame")
  }
  if (sum(unlist(lapply(dat, is.numeric))[-1]) == 0) {
    stop("at least one one of columns 2:n must be of class numeric")
  }

  # An object can carry the tabyl class but have lost its attributes, e.g.,
  # after dplyr::mutate() or dplyr::select(), #527.  Treat it like a plain data.frame.
  has_core <- inherits(dat, "tabyl") && !is.null(attr(dat, "core"))
  lost_metadata <- inherits(dat, "tabyl") && !has_core

  # if a one_way tabyl has as_tabyl called on it, it should stay a one_way #523
  if (is.null(attr(dat, "tabyl_type"))) {
    # a one_way tabyl that lost its attributes should not become a two_way, #527
    one_way <- axes == 1 ||
      (lost_metadata && missing(axes) && looks_like_one_way(dat))
    attr(dat, "tabyl_type") <- if (one_way) "one_way" else "two_way"
  }
  # a totals row or column that was added before the attributes were lost should
  # still be treated as totals, not as data
  if (lost_metadata && is.null(attr(dat, "totals"))) {
    attr(dat, "totals") <- infer_totals(dat)
  }

  # assign core attribute and classes
  if (has_core) {
    # if already a tabyl, may have totals row.
    # Safest play is to simply reorder the core rows to match the dat rows
    attr(dat, "core") <- attr(dat, "core")[order(match(
      attr(dat, "core")[, 1],
      dat[, 1]
    )), ]
    row.names(attr(dat, "core")) <- 1:nrow(attr(dat, "core")) # if they're sorted in the prior step above, this resets
  } else {
    core <- as.data.frame(dat)
    # as.data.frame() drops the "tabyl" class, but not leftover tabyl attributes
    attr(core, "core") <- NULL
    attr(core, "totals") <- NULL
    attr(core, "tabyl_type") <- NULL
    attr(core, "var_names") <- NULL
    if ("row" %in% attr(dat, "totals")) {
      core <- core[-nrow(core), , drop = FALSE]
      if (is.factor(core[[1]])) {
        core[[1]] <- droplevels(core[[1]])
      }
    }
    if ("col" %in% attr(dat, "totals")) {
      core <- core[-ncol(core)]
    }
    # The values of a tabyl that lost its attributes may no longer be counts,
    # e.g., after adorn_percentages().  Leave such a tabyl without a core, so that
    # adorn_ns() errors instead of presenting percentages as Ns, #527.
    if (!lost_metadata || holds_counts(core, attr(dat, "tabyl_type"))) {
      attr(dat, "core") <- core
    }
  }
  class(dat) <- c("tabyl", setdiff(class(dat), "tabyl"))

  if (!missing(row_var_name) | !missing(col_var_name)) {
    if (!"two_way" %in% attr(dat, "tabyl_type")) {
      stop("variable names are only meaningful for two-way tabyls")
    }
    attr(dat, "var_names") <- list(row = row_var_name, col = col_var_name)
  }

  dat
}

# Is this a one-way tabyl, including one that lost its attributes, e.g., to
# dplyr::mutate() or dplyr::select(), #527?
is_one_way <- function(dat) {
  "one_way" %in% attr(dat, "tabyl_type") ||
    (inherits(dat, "tabyl") && is.null(attr(dat, "tabyl_type")) && looks_like_one_way(dat))
}

# Does a data.frame have the structure of a one-way tabyl?  Used to recover the
# tabyl_type of a one-way tabyl that lost its attributes.  The second column must
# be `n` and there must be a `percent` column that is in proportion to `n`, which
# tells it apart from a two-way tabyl whose column variable has the values "n"
# and "percent".  Scaling or rounding `percent`, or adding other columns, is fine.
looks_like_one_way <- function(dat) {
  if (ncol(dat) < 3 || !identical(names(dat)[2], "n") || !"percent" %in% names(dat)) {
    return(FALSE)
  }
  n <- dat[["n"]]
  percent <- dat[["percent"]]
  if (!is.numeric(n)) {
    return(FALSE)
  }
  if (!is.numeric(percent)) {
    return(TRUE) # e.g., formatted as a string
  }
  shares <- function(x) x / sum(x, na.rm = TRUE)
  isTRUE(all.equal(shares(n), shares(percent), tolerance = 0.01))
}

# Which totals does a tabyl that lost its attributes already have?  Only totals
# with the default name "Total" are recognized, and only if their values are in
# fact the sums of the other rows / columns.
infer_totals <- function(dat) {
  numeric_cols <- setdiff(which(vapply(dat, is.numeric, logical(1))), 1)
  last_row <- nrow(dat)
  last_col <- ncol(dat)
  same <- function(x, y) isTRUE(all.equal(as.numeric(x), as.numeric(y)))

  has_row <- last_row > 1 &&
    as.character(dat[[1]][last_row]) %in% "Total" &&
    all(vapply(
      numeric_cols,
      function(i) same(dat[[i]][last_row], sum(dat[[i]][-last_row], na.rm = TRUE)),
      logical(1)
    ))
  summed_cols <- setdiff(numeric_cols, last_col)
  has_col <- identical(names(dat)[last_col], "Total") &&
    last_col %in% numeric_cols &&
    length(summed_cols) > 0 &&
    same(dat[[last_col]], rowSums(as.data.frame(dat)[summed_cols], na.rm = TRUE))

  totals <- c("row", "col")[c(has_row, has_col)]
  if (length(totals) == 0) NULL else totals
}

# Are the values that would make up a rebuilt core whole numbers, i.e., plausibly counts?
holds_counts <- function(core, tabyl_type) {
  count_cols <- if ("one_way" %in% tabyl_type) {
    2
  } else {
    setdiff(which(vapply(core, is.numeric, logical(1))), 1)
  }
  all(vapply(
    core[count_cols],
    function(x) is.numeric(x) && all(x == round(x), na.rm = TRUE),
    logical(1)
  ))
}

#' Remove `tabyl` attributes from a data.frame.
#'
#' Strips away all `tabyl`-related attributes from a data.frame.
#'
#' @param dat a `data.frame` of class `tabyl`.
#' @return the same `data.frame`, but without the `tabyl` class and attributes.
#' @export
#' @examples
#'
#' mtcars %>%
#'   tabyl(am) %>%
#'   untabyl() %>%
#'   attributes() # tabyl-specific attributes are gone
untabyl <- function(dat) {
  # if input is a list, call purrr::map to recursively apply this function to each data.frame
  if (is.list(dat) && !is.data.frame(dat)) {
    purrr::map(dat, untabyl)
  } else {
    if (!inherits(dat, "tabyl")) {
      warning("untabyl() called on a non-tabyl")
    }
    class(dat) <- class(dat)[!class(dat) %in% "tabyl"]
    attr(dat, "core") <- NULL
    # These attributes may not exist, but simpler to declare them NULL regardless than to check to see if they exist:
    attr(dat, "totals") <- NULL
    attr(dat, "tabyl_type") <- NULL # may not exist, but simpler to declare it NULL regardless than to check to see if it exists
    attr(dat, "var_names") <- NULL # may not exist, but simpler to declare it NULL regardless than to check to see if it exists
    dat
  }
}
