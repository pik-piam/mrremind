#' Aggregated investment cost data for REMIND regions (based on IEA_WorldEnergyOutlook)
#' @description Disaggregated investment cost data is aggregated and technologies renamed to REMIND names
#' @details We take the values from the IEA World Energy Outlook. For solar PV and wind, the costs of
#' 2025 are overwritten with the observed ones reported by IRENA wherever it covers the country or
#' its region, so that measured costs take precedence over estimated ones.
#' @return Magpie object with aggregated but differentiated investment costs for some technologies.

calcDiffInvestCosts <- function() {
  costsWEO <- readSource("IEA_WorldEnergyOutlook", subtype = "Invest_Costs")
  costsWEO[, , ] <- as.numeric(costsWEO[, , ]) # convert data values into numeric
  # convert the costs from $2024 to $2017
  costsWEO <- GDPuc::toolConvertGDP(
    gdp = costsWEO,
    unit_in = "constant 2024 US$MER",
    unit_out = mrdrivers::toolGetUnitDollar(),
    replace_NAs = "with_USA"
  )

  # use 2024 data for the 2025 time step
  costs2025 <- costsWEO[, "y2024", ]
  getYears(costs2025) <- "y2025"
  costsWEO <- mbind(costs2025, costsWEO[, c("y2035", "y2050"), ])

  # Various mapping files used to get needed mappings, for e.g., South Asia
  regiRemind <- toolGetMapping("regionmappingREMIND.csv", where = "mappingfolder", type = "regional")
  regiMagpie <- toolGetMapping("regionmappingMAgPIE.csv", where = "mappingfolder", type = "regional")
  regiSSP <- toolGetMapping("regionmappingSSP.csv", where = "mappingfolder", type = "regional")

  # REMIND does not have a classification of coal power plants e.g., sub-critical.
  # Therefore, countries are given coal plant costs assuming what type of coal plants are
  # expected to develop there.

  # For countries in Africa and South Asia (except India) use subcritical plant investment costs as coal plant costs
  costsWEO[c(
    regiRemind$CountryCode[regiRemind$RegionCode == "AFR"],
    regiMagpie$CountryCode[regiMagpie$RegionCode == "SAS" & regiMagpie$CountryCode != "IND"]
  ), , c(
    "Coal.Steam Coal - SUPERCRITICAL",
    "Coal.Steam Coal - ULTRASUPERCRITICAL"
  )] <- 0

  # For countries in IND, LAM, MEA and FSU use supercritical plant investment costs as standard coal plant costs
  costsWEO[c("IND",
    regiRemind$CountryCode[regiRemind$RegionCode == "LAM"],
    regiRemind$CountryCode[regiRemind$RegionCode == "MEA"],
    regiMagpie$CountryCode[regiMagpie$RegionCode == "FSU"]
  ), , c(
    "Coal.Steam Coal - SUBCRITICAL",
    "Coal.Steam Coal - ULTRASUPERCRITICAL"
  )] <- 0

  # For countries in OECD and CHN use ultrasupercritical investment costs
  costsWEO[c("CHN", "KOR", "MAC", "HKG", regiSSP$CountryCode[regiSSP$RegionCode == "OECD"]), , c(
    "Coal.Steam Coal - SUBCRITICAL",
    "Coal.Steam Coal - SUPERCRITICAL"
  )] <- 0

  # For remaining countries not covered above, use subcritical plant investment costs
  years <- getYears(costsWEO)
  for (y in years) {
    costsWEO[
      getRegions(costsWEO)[costsWEO[, y, "Coal.Steam Coal - SUBCRITICAL"] != 0 &
                      costsWEO[, y, "Coal.Steam Coal - SUPERCRITICAL"] != 0 &
                      costsWEO[, y, "Coal.Steam Coal - ULTRASUPERCRITICAL"] != 0], y,
      c(
        "Coal.Steam Coal - SUPERCRITICAL",
        "Coal.Steam Coal - ULTRASUPERCRITICAL"
      )
    ] <- 0
  }

  # create new magpie object with names of corresponding REMIND technologies
  tech_mapping <- toolGetMapping("techmappingIeaWeoPgAssumptions.csv", where = "mrremind", type = "sectoral") %>%
    filter(!is.na(.data$tech))
  costsRemind <- new.magpie(getRegions(costsWEO), names = unique(tech_mapping$tech), years = getYears(costsWEO), fill = 0)

  # for "pc" add all types of coal plants so each country has one value of "pc"
  costsRemind[, , "pc"] <- costsWEO[, , "Coal.Steam Coal - SUBCRITICAL"] + costsWEO[, , "Coal.Steam Coal - SUPERCRITICAL"] +
    costsWEO[, , "Coal.Steam Coal - ULTRASUPERCRITICAL"]

  # for "spv" take 3/4 costs from large-scale (utility scale) and 1/4 costs from small-scale (buildings)
  costsRemind[, , "spv"] <- 0.75 * costsWEO[, , "Renewables.Solar photovoltaics - Large scale unit"] +
    0.25 * costsWEO[, , "Renewables.Solar photovoltaics - Buildings"]

  # for "hydro" only consider large-scale
  costsRemind[, , "hydro"] <- costsWEO[, , "Renewables.Hydropower - large-scale unit"]

  # for biomass combined heat and power, WEO2025 only reports medium-scale CHP
  costsRemind[, , "biochp"] <- costsWEO[, , "Renewables.Bioenergy - Medium-scale CHP"]

  # for rest of technologies, simply match
  further_techs_to_map <- tech_mapping %>% filter(! .data$tech %in% c("pc", "spv", "hydro", "biochp"))
  costsRemind[, , further_techs_to_map$tech] <- as.numeric(costsWEO[, , further_techs_to_map$IEA])

  # Overwrite the costs of 2025 for solar PV and wind with the observed costs of
  # the IRENA report Renewable Power Generation Costs. Its convert function gives
  # them per country in the US dollars (2017 values) of the IEA data. The report
  # evaluates the power plants which were built, so its values tell what countries
  # paid instead of what IEA WEO assumes.
  costsIRENA <- readSource("IRENA_Cost")[, "y2025", c(
    "Solar PV|Weighted average", "Onshore wind|Weighted average",
    "Offshore wind|Weighted average"
  )]
  getNames(costsIRENA) <- c("spv", "windon", "windoff")
  costsIRENA <- costsIRENA[intersect(getItems(costsRemind, dim = 1), getItems(costsIRENA, dim = 1)), , ]

  # only the countries for which the report has a cost replace the one of IEA WEO
  for (tech in getNames(costsIRENA)) {
    covered <- getItems(costsIRENA, dim = 1)[!is.na(as.numeric(costsIRENA[, , tech]))]
    costsRemind[covered, "y2025", tech] <- costsIRENA[covered, "y2025", tech]
  }

  # The costs of 2030 to 2045 are interpolated linearly between the years which
  # IEA WEO states.
  costsRemind <- time_interpolate(costsRemind, c(2030, 2040, 2045), integrate_interpolated_years = TRUE)

  weight <- costsRemind

  # avoid zero weights, as they cause a warning in aggregation
  weight[weight == 0] <- 1e-10

  return(list(
    x = costsRemind,
    weight = weight,
    unit = "US$2017/KW",
    description = "Investment costs data"
  ))

}
