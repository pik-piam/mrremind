#' Read OECD
#'
#' Read-in risk premium
#'
#' @order 1
#' @inherit madrat::readSource return
#' @seealso [madrat::readSource()]
#' @examples \dontrun{
#' readSource("OECD")
#' }
readOECD <- function() {
  filename <- "cre-crc-current-english-2026-10-16.xlsx"
  x <- readxl::read_excel(filename, na = "-", progress = FALSE, .name_repair = "minimal") %>%
    dplyr::select(
      "iso3c" = "Country Code\r\nISO Alpha 3",
      "Current Prevailing Classification",
      Notes = "Notes"
    ) %>%
    dplyr::mutate("Current Prevailing Classification" = as.numeric(.data$`Current Prevailing Classification`)) %>%
    dplyr::filter(!is.na(.data$iso3c))
  # Countries without a classification are treated as category 0 (lowest risk premium), since
  # footnotes (6) to (8) identify them as high income OECD/Euro area. Countries flagged with
  # footnote (5) "Currently not reviewed or classified" instead stay NA.
  unclassified <- is.na(x$`Current Prevailing Classification`)
  x$`Current Prevailing Classification`[unclassified & !grepl("(5)", x$Notes, fixed = TRUE)] <- 0
  x$Notes <- NULL
  x <- as.magpie(x)
  x
}

#' @rdname readOECD
#' @order 2
#' @param x MAgPIE object returned from readOECD
convertOECD <- function(x) {
  x <- toolCountryFill(x, fill = NA)
  x
}
