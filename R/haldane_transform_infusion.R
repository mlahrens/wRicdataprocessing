haldane_and_summary <- function(data, timevar, inflow_ratevar, co2_known, n2_known,
                                profile, volume, signal_processing_method, ...) {
  param_list <- list(...)

  total <- sum(profile$duration)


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
                          outflow_co2var = "corrected_out_co2",
                          data, window_length = param_list$window_length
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
               cv = param_list$cv, max_iter = param_list$max_iter,
               regularization_param = param_list$regularization_param,
               tol = param_list$tol
    )
    data <- merge(data, tmp, by = timevar, all.x = TRUE)
  }
  data$dN2  <- - data$dO2 - data$dCO2
  data$outflow_rate <- data[,inflow_ratevar] + data[, n2_known] + data[, co2_known]

  ## haldane calculation
  data$haldane_inflow_rate <- with(data, (dN2 * volume + outflow_rate *
                                          (100 - corrected_out_co2 - corrected_out_o2)) /
                                    (100 - corrected_in_co2 - corrected_in_o2))

  ## haldane transformation
  data$calc_vo2 <- with(data, (haldane_inflow_rate * corrected_in_o2 -
                               outflow_rate * corrected_out_o2 -
                               dO2 * volume) * 10)
  data$calc_vco2 <- with(data, (outflow_rate * corrected_out_co2 -
                                haldane_inflow_rate * corrected_in_co2 +
                                dCO2 * volume) * 10)

  ## Expected values based on corrections + the Mass Flow controllers
  ### MFC2 = CO2, MFC3 = N2
  data <- data %>%
    mutate(expected_vo2 = ((.data[[n2_known]] * .data$corrected_in_o2) / (100 - .data$corrected_in_o2 - .data$corrected_in_co2)) * 1000,
           expected_vco2 = ((.data[[co2_known]] * (100 - .data$corrected_in_o2 - .data$corrected_in_co2) -
                               .data$corrected_in_co2 * .data[[n2_known]]) / (100 - .data$corrected_in_o2 - .data$corrected_in_co2)) * 1000)

  # sections of the infusion // steps and stuff
  data$sections <- rep(profile$section, profile$duration)

  ## percent difference calculations
  data$vo2_per_diff  <- with(data, (calc_vo2  - expected_vo2)  / expected_vo2)
  data$vco2_per_diff <- with(data, (calc_vco2 - expected_vco2) / expected_vco2)

  ## absolute difference calculations
  data$vo2_ad  <- with(data, (calc_vo2  - expected_vo2))
  data$vco2_ad <- with(data, (calc_vco2 - expected_vco2))

  ## calculate means of the expected and observed over each infusion section
  mean_sections <- aggregate(cbind(calc_vo2, calc_vco2,
                                   expected_vo2, expected_vco2) ~ sections, data = data,
                             mean, na.rm = TRUE, na.action = na.pass)
  ## percent differences based on the means
  mean_sections$vo2_per_diff <- with(mean_sections, 100 * (calc_vo2 - expected_vo2) / expected_vo2)
  mean_sections$vco2_per_diff <- with(mean_sections, 100 * (calc_vco2 - expected_vco2) / expected_vco2)
  ## average entire infusion
  total_mean <- aggregate(cbind(calc_vo2, calc_vco2,
                                expected_vo2, expected_vco2) ~ 1, data = data,
                          mean, na.rm = TRUE, na.action = na.pass)
  total_mean$vo2_per_diff <- with(total_mean, 100 * (calc_vo2 - expected_vo2) / expected_vo2)
  total_mean$vco2_per_diff <- with(total_mean, 100 * (calc_vco2 - expected_vco2) / expected_vco2)
  ## give the overall average a name -- if the other sections have numbers, give it a number,
  ### otherwise give it a character name
  total_mean$sections <- ifelse(is.numeric(mean_sections$sections), nrow(mean_sections) + 1, "Total")


  ## calculated standard deviations over the sections
  sd_sections <- aggregate(cbind(sd_vo2 = vo2_ad, sd_vco2 = vco2_ad) ~ sections,
                           data = data, sd, na.rm = TRUE, na.action = na.pass)
  ## calculate the overall standard deviation
  total_sd <- aggregate(cbind(sd_vo2 = vo2_ad, sd_vco2 = vco2_ad) ~ 1, data = data,
                        sd, na.rm = TRUE, na.action = na.pass)
  total_sd$sections <- ifelse(is.numeric(sd_sections$sections),
                              nrow(sd_sections) + 1, "Total")
  sections <- merge(mean_sections, sd_sections, by = "sections")
  total <- merge(total_mean, total_sd, by = "sections")

  ## Time ranges
  data$time <- data[,timevar]#sapply(strsplit(as.character(data[,timevar]), " "), function(x){
  #  paste0(x[1], " ", ifelse(nchar(x[2]) == 4, "0", ""), x[2])
  #})
  min_sections <- aggregate(time ~ sections, data = data,
                            min, na.rm = TRUE, na.action = na.pass)
  max_sections <- aggregate(time ~ sections, data = data,
                            max, na.rm = TRUE, na.action = na.pass)
  min_total <- aggregate(time ~ 1, data = data,
                         min, na.rm = TRUE, na.action = na.pass)
  max_total <- aggregate(time ~ 1, data = data,
                         max, na.rm = TRUE, na.action = na.pass)
  min_total$sections <- ifelse(is.numeric(min_sections$sections),
                               nrow(min_sections) + 1, "Total")
  max_total$sections <- ifelse(is.numeric(max_sections$sections),
                               nrow(max_sections) + 1, "Total")
  mindat <- bind_rows(min_sections, min_total)
  maxdat <- bind_rows(max_sections, max_total)

  ## merge all the summaries calculated above together and write out to a csv
  out <- bind_rows(sections, total)
  out1 <- merge(maxdat, out, by = c("sections"))
  out2 <- merge(mindat, out1, by = c("sections"), suffixes = c("_min", "_max"))

  return(list(summary = out2,
              calculated_values = data[,c("Time", "expected_vo2", "expected_vco2",
                                         "calc_vo2", "calc_vco2")]))
}
