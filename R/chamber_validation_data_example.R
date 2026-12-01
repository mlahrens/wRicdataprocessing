#' Example Chamber Validation Data
#'
#' This is an example of an chamber validation data set that can be used to assess any
#' regions that are error prone when collecting data in a WRIC
#'
#' @format A data frame with 828 rows and 10 variables:
#' \describe{
#'   \item{Time}{Time data was collected for each row -- down to minute and second}
#'   \item{InflowO2}{Measured amount of oxygen that is flowing into the WRIC}
#'   \item{InflowCO2}{Measured amount of carbon dioxide that is flowing into the WRIC}
#'   \item{OutflowO2}{Measured amount of oxygen that is flowing out of the WRIC}
#'   \item{OutflowCO2}{Measured amount of carbon dioxide that is flowing out of the WRIC}
#'   \item{InflowRate}{The rate at which all gases are flowing into the WRIC}
#'   \item{MFCFlow_1}{Value of gas being put into the WRIC from the mass flow controler 1}
#'   \item{MFCFlow_2}{Value of gas being put into the WRIC from the mass flow controler 2 (CO2)}
#'   \item{MFCFlow_3}{Value of gas being put into the WRIC from the mass flow controler 3 (N2)}
#'   \item{MFCFlow_4}{Value of gas being put into the WRIC from the mass flow controler 4}
#'   ...
#' }
#' @source Select columns from data generated in 10.1016/j.physbeh.2025.115037
#' @examples
#' data(chamber_validation_data_example)
#' head(chamber_validation_data_example)
"chamber_validation_data_example"
