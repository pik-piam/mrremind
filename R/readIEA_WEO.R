#' Read IEA World Energy Outlook data
#'
#' @description Read-in IEA WEO 2017 data for historical electricity capacities (GW).
#' Investment costs previously read with subtype "Invest_Costs" are now read
#' from newer WEO data by [readIEA_WorldEnergyOutlook()].
#' @param subtype data subtype. Only "Capacity"
#' @author Renato Rodrigues, Aman Malik, and Jerome Hilaire
#'
readIEA_WEO <- function(subtype) {

  if (subtype == "Capacity") {

    data <- utils::read.csv("WEO_2017/WEO-capacity.csv", sep = ";")[, c(2, 3, 4, 5)]

    # creating capacity, generation or emissions magpie object
    x <- as.magpie(data, temporal = 2, spatial = 1, datacol = 4)

  } else {
    stop("Not a valid subtype!")
  }

  return(x)
}
