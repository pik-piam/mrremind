#' Converts IEA World Energy Outlook data
#'
#' @param x MAgPIE object to be converted
#' @param subtype data subtype. Only "Capacity"
#' @author Renato Rodrigues and Aman Malik
#'
convertIEA_WEO <- function(x, subtype) {

  if (subtype == "Capacity") {

    H12map <- toolGetMapping("regionmappingH12.csv", type = "regional", where = "mappingfolder")

    # Approximate Caspian countries (part of the REF)
    weight <- calcOutput("IO", subtype = "input", aggregate = FALSE)[, 2015, "pecoal.seel.pc"]
    caspian <- new.magpie(cells_and_regions = "Caspian", names = getNames(x), years = 2015, fill = as.vector(x["EURASIA", 2015, getNames(x)]) - as.vector(x["RUS", 2015, getNames(x)]))
    caspianMap <- data.frame(CountryCode = c("ARM", "AZE", "GEO", "KAZ", "KGZ", "TJK", "TKM", "UZB"), RegionCode = "Caspian")
    caspianCountries <- toolAggregate(caspian, caspianMap, weight[c("ARM", "AZE", "GEO", "KAZ", "KGZ", "TJK", "TKM", "UZB"), , ])

    # Approximate Latin America countries (minus MEX)
    LAM <- new.magpie(cells_and_regions = "LAM", names = getNames(x), years = 2015, fill = as.vector(x["CSAM", 2015, getNames(x)]) - as.vector(x["BRAZIL", 2015, getNames(x)]))
    LAMCountryCode <- H12map[which(H12map$RegionCode == "LAM"), ]$CountryCode
    LAMCountries <- toolAggregate(LAM, H12map[which(H12map$CountryCode %in% LAMCountryCode[!LAMCountryCode %in% c("MEX", "BRA")]), ], weight[LAMCountryCode[!LAMCountryCode %in% c("MEX", "BRA")], , ])

    # Approximate OAS countries
    AUS_Coal <- 20 # Australia coal capacity in 2015 (GW)
    NZL_Coal <- 0.55 # New zealand coal capacity in 2015 (GW)
    OAStotal <- as.vector(x["ASIAPAC", 2015, "Coal"]) - as.vector(x["CHINA", 2015, "Coal"]) - as.vector(x["INDIA", 2015, "Coal"]) - as.vector(x["JPN", 2015, "Coal"]) - AUS_Coal - NZL_Coal
    OAS <- new.magpie(cells_and_regions = "OAS", names = c("Coal"), years = 2015, fill = OAStotal)
    OASCountries <- toolAggregate(OAS, H12map[which(H12map$RegionCode == "OAS"), ], weight[H12map[which(H12map$RegionCode == "OAS"), ]$CountryCode, , ])

    # get other regions directly from WEO data
    otherCap <- x[c("US", "BRAZIL", "RUS", "CHINA", "INDIA", "JPN"), 2015, ] # countries only
    getItems(otherCap, dim = 1) <- toolCountry2isocode(getItems(otherCap, dim = 1), mapping = c("US" = "USA", "RUS" = "RUS", "JPN" = "JPN"))

    # merge data
    reg <- unique(c(getItems(otherCap, dim = 1), getItems(OASCountries, dim = 1), getItems(caspianCountries, dim = 1), getItems(LAMCountries, dim = 1), "MEX"))
    names <- unique(c(getNames(otherCap), getNames(OASCountries), getNames(caspianCountries), getNames(LAMCountries)))
    years <- unique(c(getYears(otherCap), getYears(OASCountries), getYears(caspianCountries), getYears(LAMCountries)))
    out <- new.magpie(cells_and_regions = reg, names = names, years = years)
    out[getItems(otherCap, dim = 1), , ] <- otherCap
    out[getItems(OASCountries, dim = 1), , "Coal"] <- OASCountries[, , "Coal"]
    out[getItems(caspianCountries, dim = 1), , "Coal"] <- caspianCountries[, , "Coal"]
    out[getItems(LAMCountries, dim = 1), , "Coal"] <- LAMCountries[, , "Coal"]
    out["MEX", , "Coal"] <- 5.378 # Mexico coal capacity in 2015 (GW)

    # fill countries with no data
    out <- toolCountryFill(out, fill = 0, verbosity = 2)

    # replace NAs with 0
    out[is.na(out)] <- 0

    x <- out

  } else {
    stop("Not a valid subtype!")
  }

  return(x)
}
