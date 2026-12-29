
#' Format method for fresh_output objects
#'
#' Controls the description displayed in the RStudio Environment pane.
#'
#' @param x A \code{fresh_output} object.
#' @param ... Not used.
#'
#' @export

format.fresh_output <- function(x, ...) {
  n_out <- count_fresh_output(x)
  area_unit <- x$inputs$output_area_unit
  paste0(
    'FRESH output [',
    n_out$patches, ' patch(es), ',
    n_out$forages, ' forage(s), ',
    'unit: ', area_unit,
    ']'
  )
}


#' Print method for fresh_output objects
#'
#' Controls console output when a \code{fresh_output} object is typed or
#' explicitly printed.
#'
#' @param x A \code{fresh_output} object.
#' @param ... Not used.
#'
#' @export

print.fresh_output <- function(x, ...) {
  n_out <- count_fresh_output(x)
  cat('FRESH output\n')
  cat('  Patches  :', n_out$patches, '\n')
  cat('  Forages  :', n_out$forages, '\n')
  cat('  Area unit:', x$inputs$output_area_unit, '\n')
  cat('\n$summary:\n')
  print(x$summary)
  invisible(x)
}


#' Count the patches and forages in a fresh_output object. Each part or
#' phenology of a plant counts as its own forage.
#'
#' @keywords internal
#' @noRd

count_fresh_output <- function(x) {
  forage_cols <- intersect(
    x = c('plant_id', 'plant_part', 'plant_phenology'),
    y = names(x$detail)
  )
  list(
    patches = length(unique(x$summary$patch_id)),
    forages = nrow(unique(as.data.frame(x$detail)[, forage_cols, drop = F]))
  )
}
