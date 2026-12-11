#' Convert IRENA renewable power generation costs to country level
#'
#' The IRENA report Renewable Power Generation Costs states some of its total
#' installed costs (TIC) for regions instead of countries, so those are
#' distributed to the countries of each region (regionmapping_IRENA_Cost.csv).
#'
#' @param x magclass object with the TIC in USD2025/kW as read by readIRENA_Cost()
#' @return magclass object with the same items and years for every country, in
#' US$2017/kW, NA for the countries and years which the report does not cover
#'
convertIRENA_Cost <- function(x) {
  # solar PV in Japan is dominated by rooftop systems, the average of Eurasia stands
  # for the small markets of Central Asia rather than for Russia. MEA is probably not covered well by Other Asia or Asia
  regmapping <- toolGetMapping("regionmappingH12.csv", where = "mappingfolder", type = "regional")
  noRegionalAverage <- c("JPN", "RUS", regmapping$CountryCode[regmapping$RegionCode == "MEA"])
  regmapIRENA <- toolGetMapping("regionmapping_IRENA_Cost.csv", where = "mrremind", type = "regional")
  # Brazil, China, India and the United States are named by the report itself, so
  # they are not part of that mapping. "North America" is part of it and stays
  # undistributed, because its values are identical to the United States.
  regionLabels <- intersect(getItems(x, dim = 1), c(regmapIRENA$Region_name, "North America"))
  countryLabels <- setdiff(getItems(x, dim = 1), regionLabels)
  countryISO <- toolCountry2isocode(countryLabels)
  stopifnot(!anyNA(countryISO))

  # Prefer a country value over a regional value if both exist
  data <- as.data.frame(x) %>%
    dplyr::select("Region", "Year", Item = "Data1", value = "Value") %>%
    dplyr::filter(!is.na(.data$value))
  dataCountry <- data %>%
    dplyr::filter(.data$Region %in% countryLabels) %>%
    dplyr::mutate(ISO3.code = countryISO[match(.data$Region, countryLabels)])
  dataRegion <- data %>%
    dplyr::filter(.data$Region %in% regmapIRENA$Region_name) %>%
    dplyr::left_join(regmapIRENA, by = c("Region" = "Region_name"), relationship = "many-to-many") %>%
    dplyr::filter(!is.na(.data$ISO3.code), !.data$ISO3.code %in% noRegionalAverage) %>%
    dplyr::anti_join(dataCountry, by = c("ISO3.code", "Year", "Item"))
  data <- dplyr::bind_rows(dataCountry[, c("ISO3.code", "Year", "Item", "value")],
                           dataRegion[, c("ISO3.code", "Year", "Item", "value")])
  # no country may receive two values for the same technology
  stopifnot(anyDuplicated(paste(data$ISO3.code, data$Year, data$Item)) == 0)
  x <- as.magpie(data, spatial = 1, temporal = 2, datacol = 4)

  # fill other countries with NA
  iso <- getISOlist()
  stopifnot(all(getItems(x, dim = 1) %in% iso))
  costs <- new.magpie(iso, getYears(x), getNames(x), fill = NA)
  covered <- intersect(iso, getItems(x, dim = 1))
  for (item in getNames(x)) costs[covered, , item] <- x[covered, , item]

  costs <- GDPuc::toolConvertGDP(
    gdp = costs,
    unit_in = "constant 2025 US$MER",
    unit_out = mrdrivers::toolGetUnitDollar(),
    replace_NAs = "with_USA"
  )
  return(costs)
}
