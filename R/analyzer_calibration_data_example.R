#' Example Analyzer Calibration Data
#'
#' This is an example of an analyzer calibration data set that can be used to assess any
#' ranges of oxygen or carbon dioxide gases that are error prone or lack analyzer
#' linearity when collecting data in a WRIC
#'
#' @format A data frame with 4,512 rows and 7 variables:
#' \describe{
#'   \item{Time}{Time data was collected for each row -- down to minute and second}
#'   \item{InflowO2}{Measured amount of oxygen that is flowing into the WRIC}
#'   \item{InflowCO2}{Measured amount of carbon dioxide that is flowing into the WRIC}
#'   \item{OutflowO2}{Measured amount of oxygen that is flowing out of the WRIC}
#'   \item{OutflowCO2}{Measured amount of carbon dioxide that is flowing out of the WRIC}
#'   \item{CalGasO2}{Pre-determined amount of oxygen released into the WRIC by the mass flow controler}
#'   \item{CalGasCO2}{Pre-determined amount of carbon dioxide released into the WRIC by the mass flow controler}
#' }
#' @source Select columns from https://doi.org/10.7294/25438624.v1.
#' @examples
#' data(analyzer_calibration_data_example)
#' head(analyzer_calibration_data_example)
"analyzer_calibration_data_example"
