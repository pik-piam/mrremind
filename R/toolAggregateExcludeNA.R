#' toolAggregateExcludeNA
#'
#' Weighted aggregation which excludes NA data points. madrat's toolAggregate
#' propagates a single NA to the whole aggregation result, this function instead
#' drops the NA data points (setting their value and weight to zero), so the
#' aggregates are calculated from the remaining non-NA data points only.
#'
#' @return MAgPIE object aggregated to the resolution given by rel, without NAs
#'   unless all data points of an aggregate were NA
#'
#' @param x magclass object that should be aggregated, may contain NA
#' @param rel relation matrix or data.frame containing the aggregation mapping,
#'   with columns named as provided by madrat's calcOutput
#' @param weight magclass object containing the aggregation weights
#'
#' @export
toolAggregateExcludeNA <- function(x, rel, weight) {
  naItems <- getItems(x, dim = 1.1)[is.na(x[, 1, 1])]
  weight[naItems, , ] <- 0
  x[naItems, , ] <- 0
  madrat::toolAggregate(x, rel = rel, weight = weight, from = "country", to = "region")
}
