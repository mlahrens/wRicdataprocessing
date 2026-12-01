
#' Chamber Validation Processing
#'
#' Estiamte volumes of oxygen and carbon dioxide across time from a chamber validation
#' experiment with specified analyzer calibration file and specified signal processing
#' method
#'
#' @param data data frame: data frame containing the raw chamber calibration data
#' the first row of this data frame should be the first time point where the MFC is set to be non-zero
#' @param timevar character: indicates name of variable that the time variable is stored within data.
#' The corresponding variable must be POSITXct type.
#' @param inflow_o2var,inflow_co2var character: indicates name of variable that stores the Oxygen/CO2 Inflow data within data
#' @param outflow_o2var,outflow_co2var character: indicates name of variable that stores the Oxygen/CO2 Outflow data within data
#' @param inflow_ratevar character: indicates name of variable that stores the Inflow Rate information
#' @param co2_known,n2_known character: indicates the variable that contains the values of gas volumes created by the Mass Flow Controllers
#' @param volume scalar: value of the volume of the chamber (in liters)
#' @param signal_processing_method character: indicates the processing method to be used to increase signal to noise ratio in the derivative estimate.
#' Available methods are: "centered derivative", "moving average", and "tvd"
#' @param profiledurations vector: indicates the length of time (in the unit of number of rows of the raw data) for each chunk of the infusion
#' @param profile_section_names vector: indicates the different sections of the infusion. Typically an infusion will test a variety of potential testing conditions
#' and each section can represent each of the conditions. Each section can be multiple chunks/entries in the profileduration vector
#' @param analyzer_calibration_o2,analyzer_calibration_co2 data.frame: ignored if method_o2/method_co2 is 0. Analyzer calibration summary for oxygen and carbon dioxide
#' @param inflow_o2var_calibration,inflow_co2var_calibration character: ignored if method_o2/method_co2 is 0. Indicates name of variables that store the Oxygen/CO2 Inflow data within analyzer calibration data
#' @param outflow_o2var_calibration,outflow_co2var_calibration character: ignored if method_o2/method_co2 is 0. Indicates name of variables that store the Oxygen/CO2 Outflow data within analyzer calibration data
#' @param true_o2var_calibration,true_co2var_calibration character: ignored if method_o2/method_co2 is 0. Indicates name of variables that store the true Oxygen/CO2 data which is known from the chamber
#' @param ... extra arguments required for the selected signal processing method
#' @examples
#' library(wRicdataprocessing)
#' data(chamber_validation_data_example)
#' data(analyzer_calibration_data_example)
#'
#' profile_info <- c(60, 60, 20, 20, 20, 20, 20, 20, 20, 20, 20, 60, 60, 20)
#' calibration_data <- analyzer_calibration_processing(
#'                                    analyzer_calibration_data_example, "Time",
#'                                    "InflowO2", "InflowCO2",
#'                                    profiledurations = profile_info,
#'                                    percent_remove = 10)
#'
#'
#' durations <- c(64, 64, 32, 32, 16, 16, 8, 8, 4, 4, rep(32, 15), 16, rep(2, 9),
#'                32, rep(2, 9), 16)
#' sections = c(rep("Small Steps", 10),
#'              rep("Slope Up", 15), rep("End Section", 21))
#'
#' chamber_validation_processing(chamber_validation_data_example, "Time",
#'                  inflow_o2var = "InflowO2", outflow_o2var = "OutflowO2",
#'                  inflow_co2var = "InflowCO2", outflow_co2var = "OutflowCO2",
#'                  inflow_ratevar = "InflowRate",
#'
#'                  co2_known = "MFCFlow_2", n2_known = "MFCFlow_3",
#'
#'                  profiledurations = durations, profile_section_names = sections,
#'
#'                  volume = 4730, signal_processing_method = "centered derivative",
#'
#'                  analyzer_calibration_o2 = calibration_data$summary_o2,
#'                  analyzer_calibration_co2 = calibration_data$summary_co2,
#'                  inflow_o2var_calibration = "InflowO2",
#'                  inflow_co2var_calibration = "InflowCO2",
#'                  outflow_o2var_calibration = "OutflowO2",
#'                  outflow_co2var_calibration = "OutflowCO2",
#'                  true_o2var_calibration = "CalGasO2",
#'                  true_co2var_calibration = "CalGasCO2",
#'
#'                  derivative = 8, rate_unit = 60)
#' @importFrom stats na.omit lm predict.lm
#' @import lubridate dplyr
#' @return list with summary information (summary) and data for graphing (graph_data)
#' @export
chamber_validation_processing <- function(data, timevar, inflow_o2var, outflow_o2var,
                                         inflow_co2var, outflow_co2var,
                                         inflow_ratevar,

                                         co2_known, n2_known,

                                         volume,

                                         signal_processing_method,

                                         profiledurations, profile_section_names,

                                         analyzer_calibration_o2, inflow_o2var_calibration, outflow_o2var_calibration, true_o2var_calibration,
                                         analyzer_calibration_co2, inflow_co2var_calibration, outflow_co2var_calibration, true_co2var_calibration,

                                         ...) {

  if (!signal_processing_method %in% c("centered derivative", "moving average", "tvd")) {
    stop(paste0("The ", signal_processing_method, " signal processing method is not implemented"))
  }

  ##### Check the classes of specified variables in the data
  if(!is.POSIXct(data[,timevar])){
    stop("The specified 'timevar' is not of type POSIXct.")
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


  profiledata <- data.frame(duration = profiledurations,
                            section = profile_section_names)

  ## read in the profile used for the infusion
  profiledata$section <- factor(profiledata$section, unique(profiledata$section))
  tot <- sum(profiledata$duration)

  analyzer_calibration_o2 <- analyzer_calibration_o2[rownames(analyzer_calibration_o2) != "R2", ]
  analyzer_calibration_co2 <- analyzer_calibration_co2[rownames(analyzer_calibration_co2) != "R2", ]

  ############ First, Method 2
  data$corrected_in_o2   <- sapply(data[,inflow_o2var], function(x)
    interpolate(x, na.omit(analyzer_calibration_o2[,inflow_o2var_calibration]),
                na.omit(analyzer_calibration_o2[,true_o2var_calibration])))
  data$corrected_in_co2  <- sapply(data[,inflow_co2var], function(x)
    interpolate(x, na.omit(analyzer_calibration_co2[,inflow_co2var_calibration]),
                na.omit(analyzer_calibration_co2[,true_co2var_calibration])))
  data$corrected_out_o2  <- sapply(data[,outflow_o2var], function(x)
    interpolate(x, na.omit(analyzer_calibration_o2[,outflow_o2var_calibration]),
                na.omit(analyzer_calibration_o2[,true_o2var_calibration])))
  data$corrected_out_co2 <- sapply(data[,outflow_co2var], function(x)
    interpolate(x, na.omit(analyzer_calibration_co2[,outflow_co2var_calibration]),
                na.omit(analyzer_calibration_co2[,true_co2var_calibration])))

  out6_list <- haldane_and_summary(data, timevar = timevar, inflow_ratevar = inflow_ratevar,
                                   co2_known = co2_known, n2_known = n2_known,
                                   profile = profiledata, volume = volume,
                                   signal_processing_method = signal_processing_method, ...)
  out6 <- out6_list$summary


  data$corrected_in_o2   <- slope(xnow = data[,inflow_o2var],
                                     xrates = na.omit(analyzer_calibration_o2[,inflow_o2var_calibration]),
                                     yrates = na.omit(analyzer_calibration_o2[,true_o2var_calibration]))
  data$corrected_in_co2  <- slope(data[,inflow_co2var],
                                     xrates = na.omit(analyzer_calibration_co2[,inflow_co2var_calibration]),
                                     yrates = na.omit(analyzer_calibration_co2[,true_co2var_calibration]))
  data$corrected_out_o2  <- slope(data[,outflow_o2var],
                                     xrates = na.omit(analyzer_calibration_o2[,outflow_o2var_calibration]),
                                     yrates = na.omit(analyzer_calibration_o2[,true_o2var_calibration]))
  data$corrected_out_co2 <- slope(data[,outflow_co2var],
                                     xrates = na.omit(analyzer_calibration_co2[,outflow_co2var_calibration]),
                                     yrates = na.omit(analyzer_calibration_co2[,true_co2var_calibration]))

  out7_list <- haldane_and_summary(data, timevar = timevar, inflow_ratevar = inflow_ratevar,
                                   co2_known = co2_known, n2_known = n2_known,
                                   profile = profiledata, volume = volume,
                                   signal_processing_method = signal_processing_method, ...)
  out7 <- out7_list$summary

  # Interpolate Inflow O2, CO2, outflow O2, CO2 using the calibration summary
  data$corrected_in_o2   <- data[,inflow_o2var]
  data$corrected_in_co2  <- data[,inflow_co2var]
  data$corrected_out_o2  <- data[,outflow_o2var]
  data$corrected_out_co2 <- data[,outflow_co2var]

  out8_list <- haldane_and_summary(data, timevar = timevar, inflow_ratevar = inflow_ratevar,
                                   co2_known = co2_known, n2_known = n2_known,
                                   profile = profiledata, volume = volume,
                                   signal_processing_method = signal_processing_method, ...)
  out8 <- out8_list$summary


  graph_data <- merge(out6_list$calculated_values, out7_list$calculated_values,
                      by = timevar, suffixes = c("interpolate", "slope"))
  graph_data1 <- merge(graph_data, out8_list$calculated_values,
                       by = timevar)
  graph_data2 <- merge(graph_data1, data[,c("Time", "MFCFlow_3", "MFCFlow_2")],
                       by = timevar)
  graph_data2 <- graph_data2 %>% mutate(chamber_volume = volume) %>%
    relocate(.data$chamber_volume, .after = .data$Time)

  out2 <- cbind(Volume = graph_data2$chamber_volume[1],
                rbind(cbind(method = "Interpolation", out6),
                      cbind(method = "Slope", out7),
                      cbind(method = "Nothing", out8)))

  return(list(graph_data = graph_data2, summary = out2))
}
