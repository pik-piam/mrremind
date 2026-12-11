#' Check data consistency between IEA Energy Balances and FE Demands
#'
#' Identified consistencies throw a warning.
#'
#' Currently only covers industry (buildings and transport are planned soon)
#' @param scenarios vector of strings designating the scenarios, passed on to FE demand calculations
#' to reuse cached files
#'
#' @author Falk Benke
#'
#' @export
toolCheckIeaDataConsistency <- function(scenarios) {
  iea <- calcOutput("IoRemind", subtype = "output", round = 8, file = "f04_IO_output.cs4r")

  # industry comparison ----

  # for industry, we make sure that solids, liquids, gases, heat match for the years 2005-2015
  # we currently exclude 2020 because of deliberate manual corrections in calcFeDemandIndustry that
  # introduce inconsistencies to IEA Energy Balances

  fedemInd <- calcOutput("FeDemandIndustry", scenarios = scenarios, signif = 4, file = "f_fedemandInd.cs3r")

  # mapping of industry FE demand items to IEA items in REMIND terminology
  industryMapping <- data.frame(
    industry = c(
      "feso_otherInd", "feso_cement", "feso_steel", "feso_chemicals",
      "feli_otherInd", "feli_cement", "feli_steel", "feli_chemicals",
      "fega_otherInd", "fega_cement", "fega_steel", "fega_chemicals",
      "fehe_otherInd",
      "feel_cement", "feel_steel_primary", "feel_steel_secondary",
      "feelwlth_chemicals", "feelwlth_otherInd"
    ),
    remind = c(rep("fesoi", 4), rep("fehoi", 4), rep("fegai", 4), "fehei", rep("feeli", 5))
  )

  # aggregate energy balances and FE demands so they can be compared
  ieaComparison <- dimSums(iea[, seq(2005, 2015, 5), list(data = unique(industryMapping$remind))], dim = c(3.1, 3.3))
  fedemIndComparison <- toolAggregate(fedemInd[, , unique(industryMapping$industry)], industryMapping,
    from = "industry", to = "remind", dim = 3.2
  )[, seq(2005, 2015, 5), ]

  comp <- left_join(
    select(quitte::as.quitte(ieaComparison), "region", "period", "variable" = "data", "value"),
    select(quitte::as.quitte(fedemIndComparison), "region", "period", "variable" = "item", "value"),
    by = c("region", "period", "variable"),
    suffix = c("_iea", "_ind")
  ) %>%
    mutate(
      "absolute_diff" = .data$value_iea - .data$value_ind,
      "rel_diff" = .data$absolute_diff / .data$value_iea
    ) %>%
    filter(.data$rel_diff > 0.01)

  if (nrow(comp) > 0) {
    warning("Found discrepancies between historical IEA Energy Balances and Industry FE demands")
  }
}
