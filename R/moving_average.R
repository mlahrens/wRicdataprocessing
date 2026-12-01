#' Moving Average Derivative Estimate
#'
#' Signal processes the derivative terms using moving average
#' @param timevar character: indicates name of variable that the time variable is stored within data.
#' The corresponding variable must be POSITXct type.
#' @param outflow_o2var,outflow_co2var character: indicates name of variable that stores the Oxygen/CO2 Outflow data within data
#' @param data data frame: data frame containing the raw human data
#' the first row of this data frame should be the first time point of usable data
#' @param window_length scalar: how many total minutes the moving averages should be calculated with. Higher values will "smooth" the data more
#' @return The estimated derivatives using moving averages. A data frame with 4 columns -- time, dO2, dCO2, dN2
#' @examples
#' library(wRicdataprocessing)
#' data(human_data_example)
#' human_data_derivatives <- moving_average(timevar = "time",
#'                                          outflow_o2var = "OutflowO2",
#'                                          outflow_co2var = "OutflowCO2",
#'                                          human_data_example, window_length = 8)
#' @import lubridate
#' @export
moving_average <- function(timevar, outflow_o2var, outflow_co2var, data, window_length) {

  ##### Check the classes of specified variables in the data
  if(!is.POSIXct(data[,timevar])){
    stop("The specified 'timevar' is not of type POSIXct.")
  }

  if(!is.numeric(data[,outflow_o2var])){
    stop("The specified 'outflow_o2var' is not numeric.")
  }

  if(!is.numeric(data[,outflow_co2var])){
    stop("The specified 'outflow_co2var' is not numeric.")
  }

  data$corrected_out_o2 <- data[,outflow_o2var]
  data$corrected_out_co2 <- data[,outflow_co2var]
  data$corrected_out_n2 <- with(data, 100 - corrected_out_o2 - corrected_out_co2)

  data$corrected_out_co2_ma <- stats::filter(data$corrected_out_co2, rep(1, window_length)/window_length, method = "convolution", sides = 2)
  data$corrected_out_o2_ma <- stats::filter(data$corrected_out_o2, rep(1, window_length)/window_length, method = "convolution", sides = 2)
  data$corrected_out_n2_ma <- stats::filter(data$corrected_out_n2, rep(1, window_length)/window_length, method = "convolution", sides = 2)

  tmp  <- lapply(1:nrow(data), function(i) {
    if (i < 2 | i > nrow(data) - 1) {
      return(data.frame(timevar = data[i,timevar], dO2 = NA, dCO2 = NA, dN2 = NA))
    }

    data.frame(timevar = data[i,timevar],
               dO2  = (data$corrected_out_o2_ma[i + 1] - data$corrected_out_o2_ma[i - 1]) / 2,
               dCO2 = (data$corrected_out_co2_ma[i + 1] - data$corrected_out_co2_ma[i - 1]) / 2,
               dN2  = (data$corrected_out_n2_ma[i + 1] - data$corrected_out_n2_ma[i - 1]) / 2)
  })

  outdf <- do.call(rbind, tmp)
  rownames(outdf) <- NULL
  colnames(outdf)[1] <- timevar
  outdf
}
