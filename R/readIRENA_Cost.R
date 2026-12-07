#' Read IRENA renewable power generation costs
#'
#' Read total installed costs (TIC) from the data file of the IRENA report
#' Renewable Power Generation Costs in 2025. The returned magclass object
#' combines the weighted-average TIC of onshore wind by country (report figure
#' 2.4), the weighted-average TIC of offshore wind by region and country
#' (figure 4.4) and the TIC of utility-scale solar PV by region and country as
#' weighted average with 5th and 95th percentiles for 2015 and 2025 (table 3.1).
#' Regions which are not covered by a certain exhibit are NA for that exhibit, as
#' are years outside the reporting range of an exhibit.
#'
#' @return magclass object with total installed costs (TIC) in USD2025/kW
#'
#' @examples
#' \dontrun{
#' a <- readSource("IRENA_Cost")
#' }
#'
readIRENA_Cost <- function() {
  # madrat runs a reader in the source folder of its data, where the file lies
  # directly. Those folders are siblings, so the two paths upwards find the file
  # as well, wherever the function is run from.
  fileName <- "IRENA_TEC_RPGC_in_2025_data_file_2026.xlsx"
  searchPath <- file.path(c(".", "../IRENA_Cost", "../../IRENA_Cost"), fileName)
  stopifnot("the data file is not in the source folder IRENA_Cost" = any(file.exists(searchPath)))
  fileName <- searchPath[file.exists(searchPath)][[1]]

  # Turn the values of a Region/Year/value table into numbers. as.numeric makes
  # unconvertible strings NA, which must not pass unnoticed.
  numericValues <- function(block) {
    rawValues <- block$value
    block$value <- suppressWarnings(as.numeric(block$value))
    stopifnot(identical(is.na(rawValues), is.na(block$value)))
    return(block)
  }

  # The onshore wind figure states its data as a block with the country names in
  # column B, below a header row which labels column B with "Country" and holds
  # one four-digit year per data column. The block ends with the first empty row.
  data <- as.data.frame(
    readxl::read_excel(fileName, sheet = "Fig 2.4", col_names = FALSE, .name_repair = "minimal")
  )
  headerRow <- which(data[[2]] == "Country")
  years <- suppressWarnings(as.numeric(as.character(unlist(data[headerRow, , drop = TRUE]))))
  yearColumns <- which(years >= 1990)
  stopifnot(length(headerRow) > 0, length(yearColumns) > 0)
  rows <- (headerRow + 1):nrow(data)
  rows <- rows[cumsum(is.na(data[[2]][rows])) == 0]
  windOn <- data[rows, c(2, yearColumns), drop = FALSE]
  colnames(windOn) <- c("Region", as.character(years[yearColumns]))
  # the columns mix text and numbers, so keep them as text until reshaping
  windOn[] <- lapply(windOn, as.character)
  windOn <- windOn %>%
    tidyr::pivot_longer(-"Region", names_to = "Year", values_to = "value") %>%
    dplyr::mutate(Year = as.integer(.data$Year), Item = "Onshore wind|Weighted average") %>%
    numericValues()

  # The offshore wind figure uses the same layout, with regions instead of
  # countries in column B.
  data <- as.data.frame(
    readxl::read_excel(fileName, sheet = "Fig 4.4", col_names = FALSE, .name_repair = "minimal")
  )
  headerRow <- which(data[[2]] == "Region")
  years <- suppressWarnings(as.numeric(as.character(unlist(data[headerRow, , drop = TRUE]))))
  yearColumns <- which(years >= 1990)
  stopifnot(length(headerRow) > 0, length(yearColumns) > 0)
  rows <- (headerRow + 1):nrow(data)
  rows <- rows[cumsum(is.na(data[[2]][rows])) == 0]
  windOff <- data[rows, c(2, yearColumns), drop = FALSE]
  colnames(windOff) <- c("Region", as.character(years[yearColumns]))
  windOff[] <- lapply(windOff, as.character)
  windOff <- windOff %>%
    tidyr::pivot_longer(-"Region", names_to = "Year", values_to = "value") %>%
    dplyr::mutate(Year = as.integer(.data$Year), Item = "Offshore wind|Weighted average") %>%
    numericValues()

  # Table 3.1 lists the solar PV TIC for two years, each with three statistics.
  # Its year row sits above the statistic names, which are repeated once per
  # year, so the years have to be propagated to the right across the columns of
  # each group. The row below the header states the units and is not data.
  data <- as.data.frame(
    readxl::read_excel(fileName, sheet = "Table 3.1", col_names = FALSE, .name_repair = "minimal")
  )
  headerRow <- which(data[[2]] == "Region/country")
  statistics <- as.character(unlist(data[headerRow, , drop = TRUE]))
  statColumns <- which(!is.na(statistics) & seq_along(statistics) > 2)
  yearRow <- as.character(unlist(data[headerRow - 1, , drop = TRUE]))
  years <- zoo::na.locf(replace(yearRow, yearRow == "", NA_character_), na.rm = FALSE)[statColumns]
  stopifnot(length(headerRow) == 1,
            identical(statistics[statColumns], rep(c("5th percentile", "Weighted average",
                                                     "95th percentile"), 2)),
            identical(years, rep(c("2015", "2025"), each = 3)))
  rows <- (headerRow + 2):nrow(data)
  rows <- rows[cumsum(is.na(data[[2]][rows])) == 0]
  solarPV <- data[rows, c(2, statColumns), drop = FALSE]
  colnames(solarPV) <- c("Region", paste(years, statistics[statColumns], sep = "_"))
  solarPV[] <- lapply(solarPV, as.character)
  solarPV <- solarPV %>%
    tidyr::pivot_longer(-"Region", names_to = c("Year", "Statistic"), names_sep = "_", values_to = "value") %>%
    dplyr::mutate(Year = as.integer(.data$Year), Item = paste("Solar PV", .data$Statistic, sep = "|")) %>%
    numericValues()

  # Combine the exhibits into one long table (region, year, item, value) and
  # convert it to a magclass object; region/year combinations which are not
  # reported by an exhibit become NA.
  data <- dplyr::bind_rows(windOn, windOff, solarPV) %>%
    dplyr::select(c("Region", "Year", "Item", "value"))
  x <- as.magpie(data, spatial = 1, temporal = 2, datacol = 4)
  return(x)
}
