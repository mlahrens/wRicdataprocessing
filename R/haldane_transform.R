#' Implement Haldane Equations
#'
#' Calculate Volume of Oxygen and Carbon Dioxide using the Haldane Equations
#'
#' @param timevar character: indicates name of variable that the time variable is stored within data.
#' The corresponding variable must be POSITXct type.
#' @param dO2var,dCO2var,dN2var character: indicates the name of the variable that stores the derivative
#' for outflow of oxygen, carbon dioxide, and nitrogen
#' @param inflow_ratevar character: indicates name of variable that stores the Inflow Rate information
#' @param inflow_o2var,inflow_co2var character: indicates name of variable that stores the oxygen/carbon dioxide Inflow data within data
#' @param outflow_o2var,outflow_co2var character: indicates name of variable that stores the oxygen/carbon dioxide Outflow data within data
#' @param data data frame: data frame containing the raw human data
#' the first row of this data frame should be the first time point of usable data
#' @param volume scalar: volume, in liters, of the chamber
#' @return Data frame with the calculated volumes of oxygen and carbon dioxide based on the Haldane equations
#' with four columns. Time (same as variable name in original data), Haldane Estimated Outflow Rate (haldane_outflow_rate),
#' Calculated VO2 (calc_vo2), Calculated VCO2 (calc_vco2)
#' @examples
#' library(wRicdataprocessing)
#' data(human_data_example)
#' human_data_derivatives <- centered_derivative(timevar = "time",
#'                                               outflow_o2var = "OutflowO2",
#'                                               outflow_co2var = "OutflowCO2",
#'                                               human_data_example, derivative = 8,
#'                                               rate_unit = 60)
#'
#' human_data_with_derivatives <- merge(human_data_example, human_data_derivatives, by = "time")
#' haldane_transformation("time", dO2var = "dO2", dCO2var = "dCO2", dN2var = "dN2",
#'                        "InflowRate", "InflowO2", "InflowCO2",
#'                        "OutflowO2", "OutflowCO2",
#'                        data = human_data_with_derivatives,
#'                        volume = 5730)
#' @import lubridate
#' @export
haldane_transformation <- function(timevar, dO2var, dCO2var, dN2var, inflow_ratevar,
                                   inflow_o2var, inflow_co2var,
                                   outflow_o2var, outflow_co2var, data, volume) {

  ##### Check the classes of specified variables in the data
  if(!is.POSIXct(data[,timevar])){
    stop("The specified 'timevar' is not of type POSIXct.")
  }

  if(!is.numeric(data[,dO2var])){
    stop("The specified 'dO2var' is not numeric.")
  }

  if(!is.numeric(data[,dCO2var])){
    stop("The specified 'dCO2var' is not numeric.")
  }

  if(!is.numeric(data[,dN2var])){
    stop("The specified 'dN2var' is not numeric.")
  }

  if(!is.numeric(data[,inflow_o2var])){
    stop("The specified 'inflow_o2var' is not numeric.")
  }

  if(!is.numeric(data[,inflow_co2var])){
    stop("The specified 'inflow_co2var' is not numeric.")
  }

  if(!is.numeric(data[,outflow_o2var])){
    stop("The specified 'outflow_o2var' is not numeric.")
  }

  if(!is.numeric(data[,outflow_co2var])){
    stop("The specified 'outflow_co2var' is not numeric.")
  }

  if(!is.numeric(data[,inflow_ratevar])){
    stop("The specified 'inflow_ratevar' is not numeric.")
  }

  ## Haldane calculation
  data$haldane_outflow_rate <- (-data[,dN2var] * volume + data[,inflow_ratevar] *
                                     (100 - data[, inflow_o2var] - data[, inflow_co2var])) /
    (100 - data[,outflow_o2var] - data[,outflow_co2var])
  ## The haldane transformed values
  data$calc_vo2 <- (data[,inflow_ratevar] * data[, inflow_o2var] -
                         data$haldane_outflow_rate * data[, outflow_o2var] -
                         data[,dO2var] * volume) * 10
  data$calc_vco2 <- (data$haldane_outflow_rate * data[, outflow_co2var] -
                          data[,inflow_ratevar] * data[, inflow_co2var] +
                          data[, dCO2var] * volume) * 10

  return(data[,c(timevar, "haldane_outflow_rate", "calc_vo2", "calc_vco2")])
}
