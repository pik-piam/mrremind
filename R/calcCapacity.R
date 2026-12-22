#' @title calc Capacity
#' @description provides historical capacity values in TW
#'
#' @param subtype data subtype. Either "capacityByTech" or "capacityByPE"
#' @return magpie object of capacity data
#' @author Renato Rodrigues, Stephen Bi, Fabrice Lécuyer
#' @examples
#' \dontrun{
#' calcOutput("Capacity", subtype = "capacityByTech")
#' }
calcCapacity <- function(subtype) {

  MW_2_TW <- 1e-6
  GW_2_TW <- 1e-3
  # assume a flat efficiency for all past capacity for MW_el to MW_H2
  electrolysisEfficiency <- 0.65

  if (subtype == "capacityByTech") {

    # for period 2025, only use the year 2025, as 2026, 2027 are not in the data yet
    timesteps <- quitte::remind_timesteps %>%
      filter(.data$year <= 2025, !.data$year %in% c(2023, 2024))

    description <- "Historical capacity by technology."

    # Use IRENA data for world renewables capacity ----
    # Year: 2000-2025, interpreted as years
    mapping <- tibble::tribble(
      ~remind,   ~irena,
      "geohdr",  "Geothermal",
      "hydro",   "Hydropower", # contains renewable hydropower and mixed hydro plants, but not pure pumped storage
      "windon",  "Onshore wind energy",
      "windoff", "Offshore wind energy",
      "spv",     "Solar photovoltaic",
      "csp",     "Concentrated solar power"
    )

    capIRENA <- readSource(type = "IRENA", subtype = "Capacity")[, , mapping$irena] %>%
      # renaming to remind names
      toolAggregate(dim = 3, rel = mapping, from = "irena", to = "remind") %>%
      # aggregating to REMIND timesteps
      toolAggregateTemporal(timesteps)

    capIRENA <- capIRENA * MW_2_TW

    # Use IEA data for electrolysis capacities ----
    # Year: 2000-2025, interpreted as years

    # this filter is not strictly necessary since only electrolysis have electric capacity
    electrolysisTechs = c("AEM", "ALK", "Other Electrolysis", "PEM", "SOEC")

    capElh2 <- readSource(type = "IEA_HydrogenProduction")[, , electrolysisTechs][, , "electric"] %>%
      dimSums(dim = 3.1) %>%
      # aggregating to REMIND timesteps
      toolAggregateTemporal(timesteps)

    # filter REMIND timesteps before 2000
    capElh2 <- capElh2[, getYears(capElh2, as.integer = TRUE) >= 2000, ]

    # renaming to remind names
    getNames(capElh2) <- "elh2"
    capElh2 <- capElh2 * MW_2_TW * electrolysisEfficiency

    output <- mbind(capIRENA, capElh2)

    # Use Openmod capacity values updated by the LIMES team for the European countries ----
    # Years: 2010, 2015, interpreted as REMIND timesteps
    mappingOpenmod <- tibble::tribble(
      ~openmod, ~remind,
      "tnr",    "tnrs",
      "ngcc",   "ngcc",
      "ngt",    "ngt",
      "oil",    "dot"
    )

    capOpenmod <- readSource(type = "Openmod")
    openmodCountries <- c("FIN", "NOR", "SWE", "EST", "LVA", "LTU", "DNK", "GBR", "IRL", "NLD", "POL",
                          "DEU", "BEL", "LUX", "CZE", "SVK", "AUT", "CHE", "HUN", "ROU", "SVN", "FRA",
                          "HRV", "BGR", "ITA", "ESP", "PRT", "GRC")

    capOpenmod <- capOpenmod[openmodCountries, , mappingOpenmod$openmod] %>%
      toolAggregate(dim = 3, rel = mappingOpenmod, from = "openmod", to = "remind")

    capOpenmod <- capOpenmod * GW_2_TW
    capOpenmod <- magclass::matchDim(capOpenmod, output, dim = c(1, 2), fill = 0)

    output <- mbind(output, capOpenmod)

    # Use WEO 2017 data for countries: "USA","BRA","RUS","CHN","IND","JPN" ----
    # Year: 2015, interpreted as REMIND timestep
    mappingWEO <- tibble::tribble(
      ~weo,      ~remind,
      "Nuclear", "tnrs",
      "Oil",     "dot"
    )

    capWEO <- readSource(type = "IEA_WEO", subtype = "Capacity")
    capWEO <- capWEO[c("USA", "BRA", "RUS", "CHN", "IND", "JPN"), 2015, mappingWEO$weo] %>%
      toolAggregate(dim = 3, rel = mappingWEO, from = "weo", to = "remind")
    capWEO <- capWEO * GW_2_TW
    output[getItems(capWEO, dim = 1), 2015, getNames(capWEO)] <- capWEO

    # Use manual data with expert judgement ----
    # Years: 2010-2020, interpreted as REMIND timestep

    # CG: fix CHA gas power capacities: 97 GW by September 2020 (Oxford Institute for Energy Studies:
    # Natural gas in China’s power sector: Challenges and the road ahead
    # (https://www.oxfordenergy.org/wpcms/wp-content/uploads/2020/12/Insight-80-Natural-gas-in-Chinas-power-sector.pdf)
    # ~50% is peaking (= ngt), the other 50 is called cogeneration but contains ngcc and gaschp
    # for 2018-2022, take 90GW, 90GW*0.5=50GW ngt, the rest is split between ngcc and gaschp 70:30 (from IEA EB energy output)
    capManual <- as.magpie(tibble::tribble(
      ~region,   ~year,   ~data,      ~value,
      "CHN",     2010,    "gaschp",   0.004,
      "CHN",     2015,    "gaschp",   0.011,
      "CHN",     2020,    "gaschp",   0.014,
      "CHN",     2010,    "ngcc",     0.009,
      "CHN",     2015,    "ngcc",     0.025,
      "CHN",     2020,    "ngcc",     0.032,
      "CHN",     2010,    "ngt",      0.013,
      "CHN",     2015,    "ngt",      0.036,
      "CHN",     2020,    "ngt",      0.045
    ))

    output <- magclass::add_columns(output, addnm = "gaschp", dim = 3, fill = 0)
    output["CHN", getYears(capManual), getNames(capManual)] <- capManual

  } else if (grepl("capacityByPE", subtype)) {
    # Pe -> peoil, pegas, pecoal, peur, pegeo, pehyd, pewin, pesol, pebiolc, pebios, pebioil
    description <- "Historical capacity by primary energy."

    # Secondary Energy Electricity capacities by primary energy source
    # Data for non-RE techs from Ember
    # Except coal, which comes from Global Coal Plant Tracker

    ## Primary Energies
    mappingEmber <- tibble::tribble(
      ~ember,                            ~remind,
      "Cap|Electricity|Biomass (GW)",    "pebiolc",
      "Cap|Electricity|Gas (GW)",        "pegas",
      "Cap|Electricity|Nuclear (GW)",    "peur",
      # "Cap|Electricity|Coal (GW)",       "pecoal",
      # "Cap|Electricity|Oil (GW)",        "peoil",
      # "Cap|Electricity|Hydro (GW)",      "pehyd",
      # "Cap|Electricity|Solar (GW)",      "pesol",
      # "Cap|Electricity|Wind (GW)",       "pewin"
    )

    capEmber <- calcOutput("Ember", subtype = "capacity", aggregate = FALSE)[, , mappingEmber$ember] %>%
      toolAggregate(rel = mappingEmber, dim = 3.1, from = "ember", to = "remind") * # renaming to remind names
      1e-3 # converting GW to TW

    # estimating lower bound coal capacity to remaining countries assuming
    # (1) capacity factors are given by REMIND pc capacity factor in 2015,
    # (2) generation is given by IEA 2015 generation values,
    # (3) all 2015 coal capacity is provided by the pc technology.
    # SB Use coal capacity data from Global Coal Plant Tracker (GCPT)

    # historical coal capacity data
    coalHist <- readSource("GCPT", subtype = "historical") * 1e-03
    coalHist <- setNames(coalHist, nm = "pecoal")

    if (grepl("annual", subtype)) {
      output <- new.magpie(cells_and_regions = c(getItems(capEmber, dim = 1)),
                           years = c(min(c(getYears(capEmber, as.integer = TRUE), getYears(coalHist, as.integer = TRUE)))
                                     :max(c(getYears(capEmber, as.integer = TRUE), getYears(coalHist, as.integer = TRUE)))),
                           names = c("pecoal", "pegas", "pebiolc", "peur"),
                           fill = 0)

      output[, intersect(getYears(coalHist), getYears(output)), "pecoal"] <- coalHist[, intersect(getYears(coalHist), getYears(output)), ]

      output[, intersect(getYears(capEmber), getYears(output)), getItems(output, dim = 3) != "pecoal"] <- capEmber[, intersect(getYears(capEmber), getYears(output)), ]

    } else {
      yearLast <- max(intersect(getYears(coalHist, as.integer = TRUE), seq(2010, 2050, 5)))

      coalHist <- setNames(coalHist[, getYears(coalHist) >= "y2007", ], nm = "pecoal")

      output <- new.magpie(cells_and_regions = c(getItems(capEmber, dim = 1)), years = seq(2010, yearLast, 5),
                           names = c("pecoal", "pegas", "pebiolc", "peur"), fill = 0)

      # Fill in output with GCPT and Ember data, averaging across each 5 (or 3 or 4) year period
      yearsCoal <- getYears(coalHist, as.integer = TRUE)
      yearsEmber <- getYears(capEmber, as.integer = TRUE)

      for (yr in getYears(output, as.integer = TRUE)) {
        if ((yr + 2) %in% yearsCoal) {                      ## Fill in coal separately because data is more recent
          output[, yr, "pecoal"] <- dimSums(coalHist[, (yr - 2):(yr + 2), ], dim = 2) / 5
        } else if ((yr + 1) %in% yearsCoal) {
          output[, yr, "pecoal"] <- dimSums(coalHist[, (yr - 2):(yr + 1), ], dim = 2) / 4
        } else {
          output[, yr, "pecoal"] <- dimSums(coalHist[, (yr - 2):yr, ], dim = 2) / 3
        }
        if ((yr + 2) %in% yearsEmber) {
          output[, yr, getItems(output, dim = 3) != "pecoal"] <- dimSums(capEmber[, (yr - 2):(yr + 2), ], dim = 2) / 5
        } else if ((yr + 1) %in% yearsEmber) {
          output[, yr, getItems(output, dim = 3) != "pecoal"] <- dimSums(capEmber[, (yr - 2):(yr + 1), ], dim = 2) / 4
        } else {
          output[, yr, getItems(output, dim = 3) != "pecoal"] <- dimSums(capEmber[, (yr - 2):yr, ], dim = 2) / 3
        }
      }
    }

    output  <- toolCountryFill(output, fill = 0, verbosity = 2) # fill missing countries

    output <- magclass::add_dimension(output, dim = 3.2, add = "enty", nm = "seel") # add secondary energy dimension

  } else {
    stop("Not a valid subtype!")
  }

  # Returning capacity values
  return(list(
    x = output,
    weight = NULL,
    unit = "TW",
    description = description
  ))
}
