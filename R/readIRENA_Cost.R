#' Read IRENA renewable power generation costs
#'
#' Read total installed costs (TIC) from the data file of the IRENA report
#' Renewable Power Generation Costs in 2025. The returned magclass object
#' combines the weighted-average TIC of onshore wind by country (report figure
#' 2.4), the weighted-average TIC of offshore wind by region and country
#' (figure 4.4) and the weighted-average TIC of utility-scale solar PV by region
#' and country for 2015 and 2025 (table 3.1).
#' Regions which are not covered by a certain exhibit are NA for that exhibit, as
#' are years outside the reporting range of an exhibit.
#'
#' @return magclass object with total installed costs (TIC) in USD2025/kW
#'
#'
readIRENA_Cost <- function() {
  fileName <- "IRENA_TEC_RPGC_in_2025_data_file_2026.xlsx"

  readSheet <- function(sheet) {
    as.data.frame(
      readxl::read_excel(fileName, sheet = sheet, col_names = FALSE, .name_repair = "minimal")
    )
  }

  # The data rows of an exhibit start below its header and end with the first empty row.
  dataRows <- function(data, firstRow) {
    rows <- firstRow:nrow(data)
    return(rows[cumsum(is.na(data[[2]][rows])) == 0])
  }

  # Turn the values of a Region/Year/Item/value table into numbers. as.numeric
  # makes unconvertible strings NA, which must not pass unnoticed.
  numericValues <- function(block) {
    rawValues <- block$value
    block$value <- suppressWarnings(as.numeric(block$value))
    stopifnot(identical(is.na(rawValues), is.na(block$value)))
    return(block)
  }

  # Turn a block which holds the regions in its first column and one value column
  # per year into a Region/Year/Item/value table, the columns in the order which
  # as.magpie expects. The block mixes text and numbers, so its columns are kept
  # as text until the reshaping is done.
  longForm <- function(block, years, item) {
    colnames(block) <- c("Region", years)
    block[] <- lapply(block, as.character)
    x <- block %>%
      tidyr::pivot_longer(-"Region", names_to = "Year", values_to = "value") %>%
      dplyr::mutate(Year = as.integer(.data$Year), Item = item) %>%
      dplyr::select("Region", "Year", "Item", "value") %>%
      numericValues()
    return(x)
  }

  # The onshore wind figure states its data in a block whose header row labels
  # column B with "Country" and holds one four-digit year per data column.
  data <- readSheet("Fig 2.4")
  headerRow <- which(data[[2]] == "Country")
  years <- suppressWarnings(as.numeric(as.character(unlist(data[headerRow, , drop = TRUE]))))
  yearColumns <- which(years >= 1990)
  stopifnot(length(headerRow) == 1, length(yearColumns) > 0)
  rows <- dataRows(data, headerRow + 1)
  windOn <- longForm(data[rows, c(2, yearColumns), drop = FALSE], years[yearColumns], "Onshore wind")

  # The offshore wind figure uses the same layout, with regions instead of
  # countries in column B.
  data <- readSheet("Fig 4.4")
  headerRow <- which(data[[2]] == "Region")
  years <- suppressWarnings(as.numeric(as.character(unlist(data[headerRow, , drop = TRUE]))))
  yearColumns <- which(years >= 1990)
  stopifnot(length(headerRow) == 1, length(yearColumns) > 0)
  rows <- dataRows(data, headerRow + 1)
  windOff <- longForm(data[rows, c(2, yearColumns), drop = FALSE], years[yearColumns], "Offshore wind")

  # Table 3.1 lists the solar PV TIC for two years, each with three statistics.
  # Its year row sits above the statistic names, which are repeated once per
  # year, so the years have to be propagated to the right across the columns of
  # each group. The row below the header states the units and is not data.
  data <- readSheet("Table 3.1")
  headerRow <- which(data[[2]] == "Region/country")
  statistics <- as.character(unlist(data[headerRow, , drop = TRUE]))
  statColumns <- which(!is.na(statistics) & seq_along(statistics) > 2)
  yearRow <- as.character(unlist(data[headerRow - 1, , drop = TRUE]))
  years <- zoo::na.locf(replace(yearRow, yearRow == "", NA_character_), na.rm = FALSE)[statColumns]
  # the whole header is checked, even though only the weighted average is read,
  # so a changed layout of the table does not pass unnoticed
  stopifnot(length(headerRow) == 1,
            identical(statistics[statColumns], rep(c("5th percentile", "Weighted average",
                                                     "95th percentile"), 2)),
            identical(years, rep(c("2015", "2025"), each = 3)))
  isWeightedAverage <- statistics[statColumns] == "Weighted average"
  statColumns <- statColumns[isWeightedAverage]
  years <- years[isWeightedAverage]
  rows <- dataRows(data, headerRow + 2)
  solarPV <- longForm(data[rows, c(2, statColumns), drop = FALSE], years, "Solar PV")

  # Combine the exhibits into one long table and convert it to a magclass object;
  # region/year combinations which are not reported by an exhibit become NA.
  x <- as.magpie(dplyr::bind_rows(windOn, windOff, solarPV), spatial = 1, temporal = 2, datacol = 4)
  return(x)
}
