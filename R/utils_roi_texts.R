#' Texts for an ROI's details (the popup on a click, #27)
#'
#' All texts the popup and the Figure card's header show, in one place, so
#' the wording can be checked and changed together. The tone: calm and
#' plain.
#'
#' @name roi_texts
#' @noRd
NULL

text_roi_details_title <- function(id) {
  sprintf("ROI %s", id)
}

#' "Proteins with a value: 3,210 of 4,749 (32% missing)"
#' @noRd
text_roi_values <- function(n_values, n_features, proteins = FALSE) {
  what <- if (proteins) "Proteins" else "Features"
  if (n_features == 0) return(sprintf("%s with a value: none (the table has none).", what))
  n_missing <- n_features - n_values
  missing <- if (n_missing == 0) "none missing" else paste(percent_text(n_missing / n_features), "missing")
  sprintf("%s with a value: %s of %s (%s)", what, format_count(n_values), format_count(n_features), missing)
}

#' A share as a whole percent, never 0% or 100% for a share in between
#' @noRd
percent_text <- function(x) {
  p <- round(100 * x)
  if (x > 0 && p == 0) return("under 1%")
  if (x < 1 && p == 100) return("over 99%")
  paste0(p, "%")
}

text_roi_no_row <- function() {
  "No values for this ROI in the table."
}

#' The feature shown, e.g. "Cd3e: 15,400, 4th highest of 24 ROIs"
#'
#' @param shown The `shown` part of [roi_summary()].
#' @param unit The unit of its legend (#42), after the value, e.g. "Cd3e:
#'   13.9 log2 intensity, 4th highest of 24 ROIs"; `NA` for none.
#' @noRd
text_roi_shown <- function(shown, unit = NA) {
  value <- value_with_unit(shown$value, unit)
  start <- sprintf("%s: %s", shown$feature, value)
  if (is.na(shown$rank)) return(start)
  of <- shown$of
  place <- if (of == 1) {
    "the only ROI with a value"
  } else if (shown$rank == 1) {
    sprintf("the highest of %s ROIs", format_count(of))
  } else if (shown$rank == of) {
    sprintf("the lowest of %s ROIs", format_count(of))
  } else {
    sprintf("%s highest of %s ROIs", ordinal(shown$rank), format_count(of))
  }
  paste0(start, ", ", place)
}

#' The marker's feature (#39), e.g. "Second feature: Vim_S72_norm: 0.4, 2nd highest
#' of 5 ROIs"; "no value" when this ROI has none (so no marker). With the
#' second feature's unit after the value (#42).
#' @noRd
text_roi_marker <- function(marker, unit = NA) {
  paste("Second feature:", text_roi_shown(marker, unit))
}

#' "1st", "2nd", "3rd", "4th", "11th", "21st"
#' @noRd
ordinal <- function(n) {
  last_two <- n %% 100
  suffix <- if (last_two %in% 11:13) "th" else switch(as.character(n %% 10), "1" = "st", "2" = "nd", "3" = "rd", "th")
  paste0(format_count(n), suffix)
}

#' A list's heading, e.g. "The 10 proteins most above the other ROIs" or
#' "The 10 highest proteins in this ROI"
#' @noRd
text_roi_list_title <- function(n, which = c("above", "highest"), proteins = FALSE) {
  which <- match.arg(which)
  what <- if (proteins) "proteins" else "features"
  if (which == "above") {
    sprintf("The %s %s most above the other ROIs", format_count(n), what)
  } else {
    sprintf("The %s highest %s in this ROI", format_count(n), what)
  }
}

#' How far above the other ROIs, e.g. "+2.3"
#' @noRd
text_roi_above <- function(x) {
  paste0("+", format_value(x, digits = 2))
}

#' A name's tooltip in the list above the other ROIs, e.g. "In this ROI:
#' 12.5; median of the other ROIs: 10.3"
#' @noRd
text_roi_above_tooltip <- function(value, median) {
  sprintf("In this ROI: %s; median of the other ROIs: %s", format_value(value), format_value(median))
}

#' When no feature is above the other ROIs
#' @noRd
text_roi_none_above <- function(proteins = FALSE) {
  sprintf("No %s to list: none is above the other ROIs with a value in at least half of them.", if (proteins) "proteins" else "features")
}

text_roi_none_ranked <- function() {
  "No number features have a value in this ROI."
}

#' The line under the lists (empty when there is nothing to say)
#'
#' @param fold_change `TRUE` when "most above the other ROIs" is a log2
#'   fold change (a Spectronaut report), `FALSE` for a difference in values.
#' @noRd
text_roi_lists_help <- function(ranked, n_categories, log2 = FALSE, n_measurements = 0, fold_change = FALSE, proteins = FALSE) {
  what <- if (proteins) "proteins" else "features"
  above <- if (fold_change) {
    sprintf("Most above the other ROIs: the log2 fold change from their median, for %s with a value in at least half of them.", what)
  } else {
    sprintf("Most above the other ROIs: the difference from their median (log values work best), for %s with a value in at least half of them.", what)
  }
  paste(c(
    if (ranked) c(above, "Click a name to show it on the map."),
    if (n_categories > 0) "Category features are not ranked.",
    if (n_measurements > 0) "QuPath measurements are not counted or ranked.",
    if (log2) "Values are log2, as on the map."
  ), collapse = " ")
}

text_roi_close <- function() {
  "Close"
}

#' The back link in the Figure card's header
#' @noRd
text_back_to <- function(feature) {
  sprintf("\u2190 Back to %s", feature)
}
