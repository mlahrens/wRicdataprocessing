
#' Process Analyzer Calibration Data
#'
#' Summarize the results of a analyzer calibration run. Output from this function can be used to correct human data.
#' On occasion, WRICs automatically apply these corrections. If that is the case, this step can be
#' skipped
#'
#' @param rawdata data frame: data frame containing the raw analyzer calibration data
#' the first row of this data frame should be the first time point where the mass flow controller value is set to be non-zero
#' @param timevar character: indicates name of variable that the time variable is stored within rawdata.
#' The corresponding variable must be POSITXct type.
#' @param inflow_o2var character: indicates name of variable that stores the Oxygen Inflow data within rawdata
#' @param inflow_co2var character: indicates name of variable that stores the Carbon Dioxide Inflow data within rawdata
#' @param profiledurations vector: numeric vector containing the number of minutes that each value of the calibration run
#' @param percent_remove numeric between 0 and 100: indicates what percent of data from each section of the calibration run should be removed
#' from both the beginning and end of section.
#' This helps with finding more accurate estimations of error
#' @return list with three elements:
#' - which contains cleaned data that is ready for figure creation (cleandata)
#' - the summary information for each section of the analyzer calibration for oxygen (summary_o2) and for carbon dioxide (summary_co2)
#' @examples
#' library(wRicdataprocessing)
#' data(chamber_validation_data_example)
#'
#' profile_info <- c(60, 60, 20, 20, 20, 20, 20, 20, 20, 20, 20, 60, 60, 20)
#' analyzer_calibration_processing(chamber_validation_data_example, "Time", "InflowO2", "InflowCO2",
#'                                 profiledurations = profile_info, percent_remove = 10)
#' @importFrom stats aggregate na.pass
#' @import dplyr lubridate
#' @export
analyzer_calibration_processing <- function(rawdata, timevar, inflow_o2var, inflow_co2var,
                                            profiledurations, percent_remove){

  profiledata <- data.frame(profiles = 1:length(profiledurations),
                            durations = profiledurations)

  if (!is.numeric(profiledurations)) {
    stop("The specified 'profiledurations' is not numeric.")
  }

  ##### Check the classes of specified variables in the rawdata
  if(!is.POSIXct(rawdata[,timevar])){
    stop("The specified 'timevar' is not of type POSIXct.")
  }

  if(!is.numeric(rawdata[,inflow_o2var])){
    stop("The specified 'inflow_o2var' is not numeric.")
  }

  if(!is.numeric(rawdata[,inflow_co2var])){
    stop("The specified 'inflow_co2var' is not numeric.")
  }

  if(percent_remove < 1){
    warning("Value for 'percent_remove' is less than 1, resulting in less than 1% of each calibration section being removed.")
  }


  ## last row should be the number of minutes specified in the profile file
  final_minute <- min(rawdata[,timevar]) + minutes(sum(profiledata$durations))

  ############################ Start Calculations ##############################

  ## keep only rows that have time less than the final calculated minute
  dat2 <- rawdata %>% dplyr::filter(.data[[timevar]] < final_minute + minutes(1))
  ## use the profile file to specify which section each row of the data
  ## is in
  dat2$profiles <- as.numeric(cut(dat2[,timevar],
                                  min(rawdata[,timevar]) +
                                    minutes(c(0, cumsum(profiledata$durations)))))

  dat3 <- merge(dat2, profiledata, by = "profiles")

  dat3 <- dat3 %>% group_by(.data$profiles) %>%
    mutate(remove = !(min(.data[[timevar]]) + seconds((percent_remove * .data$durations / 100) * 60) <= .data[[timevar]] &
                        .data[[timevar]] <= max(.data[[timevar]]) - seconds((percent_remove * .data$durations / 100) * 60))) %>%
    arrange(.data[[timevar]]) %>% as.data.frame()

  ## trim each section remove the
  dat4 <- dat3 %>% dplyr::filter(!remove)

  ############################# Start Summarizing ##############################
  # get mean values for all columns by each profile section
  dat4_a <- aggregate(. ~ profiles,
                      data = dat4 %>% select(where(is.numeric)),
                      mean, na.rm = TRUE, na.action = na.pass)
  ## get the first and last time points for each section
  dat4_min <- dat4 %>% group_by(.data$profiles) %>%
    reframe(time = min(.data[[timevar]], na.rm = T))
  dat4_max <- dat4 %>% group_by(.data$profiles) %>%
    reframe(time = max(.data[[timevar]], na.rm = T))

  ## merge the means and mins and maxes together
  dat4a1 <- merge(dat4_a, dat4_min, by = c("profiles"))
  dat4a2 <- merge(dat4a1, dat4_max, by = c("profiles"),
                  suffixes = c("_start", "_end"))

  ## Oxygen data set.
  o2data <- dat4a2 %>%
    select(.data$time_start, .data$time_end, contains("O2") & !contains("CO2")) %>%
    arrange(desc(.data[[inflow_o2var]]))

  ## carbon dioxide data set.
  co2data <- dat4a2 %>%
    select(.data$time_start, .data$time_end, contains("CO2")) %>%
    arrange(desc(.data[[inflow_co2var]]))

  ## add a row to the very bottom that has the R^2 values
  o2r2 <- apply(o2data %>% select(where(is.numeric)), 2, function(x) cor(as.numeric(x), 1:nrow(o2data), use = "co")) ^ 2
  co2r2 <- apply(co2data %>% select(where(is.numeric)), 2, function(x) cor(as.numeric(x), 1:nrow(co2data), use = "co")) ^ 2

  summary_o2 <- bind_rows(o2data, o2r2)
  rownames(summary_o2)[nrow(summary_o2)] <- "R2"

  summary_co2 <- bind_rows(co2data, co2r2)
  rownames(summary_co2)[nrow(summary_co2)] <- "R2"

  ## return the cleaned data (used for graphing later) and the summary data
  list(cleandata = dat3, summary_o2 = summary_o2, summary_co2 = summary_co2)
}
