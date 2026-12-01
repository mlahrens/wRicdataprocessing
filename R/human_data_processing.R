#' Process Whole Room Indirect Calorimetry Human Data
#'
#' Process data from a human study with specified analyzer calibration data
#' and specified signal processing methods
#'
#' @param data data frame: data frame containing the raw human subject data
#' the first row of this data the time-point after any potential wash-out data
#' @param timevar character: indicates name of variable that the time variable is stored within data.
#' The corresponding variable must be POSITXct type.
#' @param inflow_o2var,inflow_co2var character: indicates name of variable that stores the oxygen/carbon dioxide Inflow data within data
#' @param outflow_o2var,outflow_co2var character: indicates name of variable that stores the oxygen/carbon dioxide data within data
#' @param inflow_ratevar character: indicates name of variable that stores the Inflow Rate information
#' @param signal_processing_method character: indicates the processing method to be used to increase signal to noise ratio in the derivative estimate.
#' Available methods are: "centered derivative", "moving average", and "tvd"
#' @param volume scalar: volume, in liters, of the chamber
#' @param method_o2,method_co2 0, 1, or 2: If there is no need for a analyzer calibration correction of the data, set to 0. If the data needs to be corrected with chamber calibration information, use 1 or 2. 1 will use the
#' calibration summary and use the line of best fit to correct oxygen/carbon dioxide values, 2 will use linear interpolation between each data point in the
#' calibtration summary
#' @param analyzer_calibration_o2,analyzer_calibration_co2 data.frame: ignored if method_o2/method_co2 is 0. Analyzer calibration summary for oxygen and carbon dioxide
#' @param inflow_o2var_calibration,inflow_co2var_calibration character: ignored if method_o2/method_co2 is 0. Indicates name of variables that store the Oxygen/CO2 Inflow data within the analyzer calibration data
#' @param outflow_o2var_calibration,outflow_co2var_calibration character: ignored if method_o2/method_co2 is 0. Indicates name of variables that store the Oxygen/CO2 Outflow data within the analyzer calibration data
#' @param true_o2var_calibration,true_co2var_calibration character: ignored if method_o2/method_co2 is 0. Indicates name of variables that store the true Oxygen/CO2 data which is known from the chamber
#' @param ... : extra arguments for the signal processsing method
#' @return The processed data including estimated respiratory quotient (calc_rq),
#'  energy expenditure (estimated using the modified Weir method) (calc_ee),
#'  calculated volume of oxygen (calc_vo2),
#'  and calculated volume of carbon dioxide (calc_vco2)
#' @examples
#' library(wRicdataprocessing)
#' data(human_data_example)
#' human_data_processing(human_data_example, "time", "InflowO2", "InflowCO2",
#'                       "OutflowO2", "OutflowCO2", "InflowRate", volume = 5730,
#'                       signal_processing_method = "centered derivative",
#'
#'                      derivative = 8, rate_unit = 60)
#'
#' data(analyzer_calibration_data_example)
#'
#' # The below example uses the supplied calibration data to correct the data with the 'slope'
#' # method
#' profile_info <- c(60, 60, 20, 20, 20, 20, 20, 20, 20, 20, 20, 60, 60, 20)
#' calibration_data <- analyzer_calibration_processing(analyzer_calibration_data_example,
#'                                                  "Time", "InflowO2", "InflowCO2",
#'                                                   profiledurations = profile_info,
#'                                                   percent_remove = 10)
#'
#' human_data_processing(human_data_example, "time", "InflowO2", "InflowCO2",
#'                       "OutflowO2", "OutflowCO2", "InflowRate", volume = 5730,
#'
#'                        signal_processing_method = "centered derivative",
#'
#'                        method_o2 = 1, method_co2 = 1,
#'                        analyzer_calibration_o2 = calibration_data$summary_o2,
#'                        analyzer_calibration_co2 = calibration_data$summary_co2,
#'                        inflow_o2var_calibration = "InflowO2",
#'                         inflow_co2var_calibration = "InflowCO2",
#'                        outflow_o2var_calibration = "OutflowO2",
#'                        outflow_co2var_calibration = "OutflowCO2",
#'                        true_o2var_calibration = "CalGasO2",
#'                        true_co2var_calibration = "CalGasCO2",
#'                        derivative = 8, rate_unit = 60)
#' @import lubridate
#' @export
human_data_processing <- function(data, timevar,
                                  inflow_o2var, inflow_co2var,
                                  outflow_o2var, outflow_co2var,
                                  inflow_ratevar,

                                  volume,

                                  signal_processing_method,

                                  method_o2 = 0, method_co2 = 0,

                                  analyzer_calibration_o2 = NULL, analyzer_calibration_co2 = NULL,
                                  inflow_o2var_calibration = NULL, inflow_co2var_calibration = NULL,
                                  outflow_o2var_calibration = NULL, outflow_co2var_calibration = NULL,
                                  true_o2var_calibration = NULL, true_co2var_calibration = NULL,
                                  ...
) {
  param_list <- list(...)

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


  # inflow_o2var_calibration = NULL, inflow_co2var_calibration = NULL,
  # outflow_o2var_calibration = NULL, outflow_co2var_calibration = NULL,
  # true_o2var_calibration = NULL, true_co2var_calibration = NULL

  if (method_o2 %in% 1:2) {
    if (is.null(analyzer_calibration_o2)) {
      stop('In order to apply a software correction to O2, you must provide a "analyzer_calibration_o2" data frame.')
    } else {
      if(!is.numeric(analyzer_calibration_o2[,inflow_o2var_calibration])){
        stop("The specified 'inflow_o2var_calibration' is not numeric.")
      }

      if(!is.numeric(analyzer_calibration_o2[,outflow_o2var_calibration])){
        stop("The specified 'outflow_o2var_calibration' is not numeric.")
      }

      if(!is.numeric(analyzer_calibration_o2[,true_o2var_calibration])){
        stop("The specified 'true_o2var_calibration' is not numeric.")
      }
    }
  }

  if (method_o2 == 2) {

    ## remove the R2 column
    analyzer_calibration_o2 <- analyzer_calibration_o2[rownames(analyzer_calibration_o2) != "R2",]

    ############################## Linear interpolation of the calibration summary
    ################ applied to the observed data for error correction
    data$corrected_in_o2  <- sapply(data[,inflow_o2var], function(x)
      interpolate(x, na.omit(analyzer_calibration_o2[,inflow_o2var_calibration]),
                  na.omit(analyzer_calibration_o2[,true_o2var_calibration])))
    data$corrected_out_o2  <- sapply(data[,outflow_o2var], function(x)
      interpolate(x, na.omit(analyzer_calibration_o2[,outflow_o2var_calibration]),
                  na.omit(analyzer_calibration_o2[,true_o2var_calibration])))
  } else if (method_o2 == 1){
    ## remove the R2 column
    analyzer_calibration_o2 <- analyzer_calibration_o2[rownames(analyzer_calibration_o2) != "R2",]

    data$corrected_in_o2   <- slope(xnow = data[,inflow_o2var],
                                    xrates = na.omit(analyzer_calibration_o2[,inflow_o2var_calibration]),
                                    yrates = na.omit(analyzer_calibration_o2[,true_o2var_calibration]))
    data$corrected_out_o2  <- slope(xnow = data[,outflow_o2var],
                                    na.omit(analyzer_calibration_o2[,outflow_o2var_calibration]),
                                    na.omit(analyzer_calibration_o2[,true_o2var_calibration]))
  } else if (method_o2 == 0){
    data$corrected_in_o2   <- data[,inflow_o2var]
    data$corrected_out_o2  <- data[,outflow_o2var]
  } else {
    stop("Invalid O2 Method")
  }

  if (method_co2 %in% 1:2) {
    if (is.null(analyzer_calibration_co2)) {
      stop('In order to apply a software correction to CO2, you must provide a "analyzer_calibration_co2" data frame.')
    } else {
      if(!is.numeric(analyzer_calibration_co2[,inflow_co2var_calibration])){
        stop("The specified 'inflow_co2var_calibration' is not numeric.")
      }

      if(!is.numeric(analyzer_calibration_co2[,outflow_co2var_calibration])){
        stop("The specified 'outflow_co2var_calibration' is not numeric.")
      }

      if(!is.numeric(analyzer_calibration_co2[,true_co2var_calibration])){
        stop("The specified 'true_co2var_calibration' is not numeric.")
      }
    }
  }

  if (method_co2 == 2) {  ############################## Linear interperpolation of the calibration summary
    analyzer_calibration_co2 <- analyzer_calibration_co2[rownames(analyzer_calibration_co2) != "R2",]

    ################ applied to the observed data for error correction
    data$corrected_in_co2  <- sapply(data[,inflow_co2var], function(x)
      interpolate(x, na.omit(analyzer_calibration_co2[,inflow_co2var_calibration]),
                  na.omit(analyzer_calibration_co2[,true_co2var_calibration])))
    data$corrected_out_co2  <- sapply(data[,outflow_co2var], function(x)
      interpolate(x, na.omit(analyzer_calibration_co2[,outflow_co2var_calibration]),
                  na.omit(analyzer_calibration_co2[,true_co2var_calibration])))
  } else if (method_co2 == 1){
    analyzer_calibration_co2 <- analyzer_calibration_co2[rownames(analyzer_calibration_co2) != "R2",]

    data$corrected_in_co2  <- slope(xnow = data[,outflow_co2var],
                                    xrates = na.omit(analyzer_calibration_co2[,inflow_co2var_calibration]),
                                    yrates = na.omit(analyzer_calibration_co2[,true_co2var_calibration]))
    data$corrected_out_co2 <- slope(xnow = data[,inflow_co2var],
                                    na.omit(analyzer_calibration_co2[,outflow_co2var_calibration]),
                                    na.omit(analyzer_calibration_co2[,true_co2var_calibration]))
  } else if (method_co2 == 0){
    data$corrected_in_co2  <- data[,inflow_co2var]
    data$corrected_out_co2 <- data[,outflow_co2var]
  } else {
    stop("Invalid CO2 Method")
  }

  if (signal_processing_method == "centered derivative"){
    if (length(param_list$rate_unit) == 0) {
      param_list$rate_unit <- 60
      warning("'rate_unit' parameter wasn't specified for the 'centered derivative' signal processing method.
              Setting to the default of 60.")
    }

    if (length(param_list$derivative) == 0){
      stop("The 'derivative' parameter for the 'centered derivative' signal processing method was not specified.")
    }

    ## calculate derivatives for O2, CO2, and N2
    tmp <- centered_derivative(timevar = timevar,
                               outflow_o2var = "corrected_out_o2",
                               outflow_co2var = "corrected_out_co2",
                               data, derivative = param_list$derivative,
                               rate_unit = param_list$rate_unit
    )
    data <- merge(data, tmp, by = timevar)
  } else if (signal_processing_method == "moving average") {
    if (length(param_list$window_length) == 0){
      stop("The 'window_length' parameter for the 'moving average' signal processing method was not specified.")
    }

    tmp <- moving_average(timevar, outflow_o2var = "corrected_out_o2",
                          outflow_co2var = "corrected_out_co2", data,
                          window_length = param_list$window_length
    )
    data <- merge(data, tmp, by = timevar)
  } else if (signal_processing_method == "tvd") {
    if (param_list$cv == NULL | length(param_list$cv) == 0 | param_list$cv == FALSE) {
      param_list$cv <- FALSE
      param_list$regularization_param <- NULL
    }

    if (length(param_list$regularization_param) > 0){
      param_list$cv <- FALSE
    }

    if (length(param_list$max_iter) == 0 | length(param_list$tol) == 0) {
      stop("Make sure to specify both 'max_iter' and 'tol' parameters for the 'total variation denoising' signal processing method.")
    }

    tmp <- tvd(timevar, outflow_o2var = "corrected_out_o2",
               outflow_co2var = "corrected_out_co2", data,
               regularization_param = param_list$regularization_param,
               max_iter = param_list$max_iter, tol = param_list$tol
    )

    data <- merge(data, tmp, by = timevar)
  }

  #### If i decide that the moving average/smoothed vars should be the inflow, instead of the raw/hardware corrected values,
  ####.   then, we can move the next two commands into the ifelse statements
  tmp <- haldane_transformation(timevar,
                                dO2var = "dO2", dCO2var = "dCO2", dN2var = "dN2",
                                inflow_ratevar = inflow_ratevar,

                                inflow_o2var = "corrected_in_o2", inflow_co2var = "corrected_in_co2",
                                outflow_o2var = "corrected_out_o2", outflow_co2var = "corrected_out_co2",
                                data = data, volume = volume)

  data <- merge(data, tmp, by = timevar)

  data$o2_correction <- method_o2
  data$co2_correction <- method_co2

  data$calc_rq <- data$calc_vco2 / data$calc_vo2
  data$calc_ee <- (3.941 * data$calc_vo2 + 1.104 * data$calc_vco2) / 1000

  data <- data %>% mutate(chamber_volume = volume) %>%
    relocate(.data$chamber_volume, .after = all_of(timevar))

  return(data)
}

