#' @title toolAggregateTemporal
#'
#' @description applies a temporal mapping to a magclass object. Useful to covert
#' a magpie object with yearly timesteps to REMIND timesteps.#'
#'
#' @param x a magpie object with one temporal sub-dimension
#' @param temporalmapping a temporal mapping, containing the columns "period", "year", "weight".
#' The function will map the magclass temporal dimension "year" to the "period", using the values in "weight".
#' Defaults to REMIND timesteps mapping defined in the quitte library.
#'
#' @author Falk Benke
#' @export
toolAggregateTemporal <- function(x, temporalmapping = NULL){

  if (is.null(temporalmapping)) {
    temporalmapping <- quitte::remind_timesteps
  }

  if (magclass::ndim(x, dim = 2) != 1)
    stop("`temporalmapping` expects a magclass object with exactly one temporal sub-dimension")

  if (!all(c("period", "year", "weight") %in% colnames(temporalmapping)))
    stop("`temporalmapping` must have columns 'period', 'year', 'weight'")

  if (!is.numeric(temporalmapping$weight))
    stop("`temporalmapping` column 'weight' must be numeric")

  if (is.numeric(temporalmapping$period))
    temporalmapping$period <- paste0("y", temporalmapping$period)

  if (is.numeric(temporalmapping$year))
    temporalmapping$year <- paste0("y", temporalmapping$year)

  if (!any(unique(temporalmapping$year) %in% getYears(x)))
    stop("None of the years in `temporalmapping` found in data")

  tmp <- paste(temporalmapping$period, temporalmapping$year, sep = "/")

  if (any(duplicated(tmp))) {
    tmp <- unique(tmp[duplicated(tmp)])
    stop(paste0("Duplicate period/year combinations in `temporalmapping`: ", paste(tmp, collapse = ", ")))
  }

  temporalmapping <- temporalmapping[temporalmapping$year %in% getYears(x), ]

  weight <- as.magpie(temporalmapping[, c("year", "weight")])

  x <- toolAggregate(x, dim = 2, rel = temporalmapping,
                       from = "year", to = "period", partrel = TRUE,
                       weight = weight, wdim = 2, verbosity = 2)

  return(magpiesort(x))

}





