#' Centered Derivative Derivative Estimate
#'
#' Signal processes the derivative terms using centered derivative
#' @param data data frame: data frame containing the raw human data
#' the first row of this data frame should be the first time point of usable data
#' @param timevar character: indicates name of variable that the time variable is stored within data.
#' The corresponding variable must be POSITXct type.
#' @param outflow_o2var,outflow_co2var character: indicates name of variable that stores the Oxygen/CO2 Outflow data within data
#' @param derivative scalar: how many total minutes the derivative should be. Higher values will "smooth" the data more
#' @param rate_unit scalar: the time unit being used in seconds (i.e. minute = 60, second = 1)
#' @return The estimated derivatives the centered derivative method. A data frame with 4 columns -- time, dO2, dCO2, dN2
#' @examples
#' library(wRicdataprocessing)
#' data(human_data_example)
#' human_data_derivatives <- centered_derivative(timevar = "time",
#'                                               outflow_o2var = "OutflowO2",
#'                                               outflow_co2var = "OutflowCO2",
#'                                               human_data_example, derivative = 8,
#'                                               rate_unit = 60)
#' @importFrom stats lm
#' @export
centered_derivative <- function(timevar, outflow_o2var, outflow_co2var, data,
                                derivative, rate_unit) {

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


  data$data_log_rate <- seq(1, nrow(data), by = 60 / rate_unit)
  data$corrected_out_o2 <- data[,outflow_o2var]
  data$corrected_out_co2 <- data[,outflow_co2var]
  data$corrected_out_no2 <- with(data, 100 - corrected_out_o2 - corrected_out_co2)

  tmp  <- lapply(1:nrow(data), function(i) {
    iters <- max(1, i - derivative * (60 / rate_unit) / 2) :
      min(nrow(data), i + derivative * (60 / rate_unit) / 2)
    if (length(iters) < derivative * (60 / rate_unit) + 1) {
      return(data.frame(timevar = data[i,timevar], dO2 = NA, dCO2 = NA, dN2 = NA))
    }

    data.frame(timevar = data[i,timevar],
               dO2  = lm(corrected_out_o2[iters]  ~ data_log_rate[iters], data = data)$coefficients[2],
               dCO2 = lm(corrected_out_co2[iters] ~ data_log_rate[iters], data = data)$coefficients[2],
               dN2  = lm(corrected_out_no2[iters] ~ data_log_rate[iters], data = data)$coefficients[2])
  })

  outdf <- do.call(rbind, tmp)
  rownames(outdf) <- NULL
  colnames(outdf)[1] <- timevar
  outdf
}
