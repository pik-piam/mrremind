calcRiskPremium <- function() {
  # Read risk class data from OECD
  x <- readSource("OECD")

  # set financing risk to zero for China as energy technologies in China often receive cheap state loans / guarantees
  # for nuclear see e.g. Liu et al. (2025), https://www.nature.com/articles/d41586-025-02341-z
  x["CHN", , ] <- 0

  # Convert into percent
  x <- x / 100

  # Delete dimensions that are same and not in the GAMS-code
  getNames(x) <- NULL
  getYears(x) <- NULL

  w <- calcOutput("GDP", scenario = "SSP2", aggregate = FALSE)[, 2025, ]

  list(x           = x,
       weight      = w,
       unit        = "Dimensionless",
       description = "Risk premium that lowers the use of capital imports",
       aggregationFunction = toolAggregateExcludeNA)
}
