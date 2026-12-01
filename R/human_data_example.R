#' Example Human WRIC Dataset
#'
#' This is an example of a raw human data set that can be used to practice
#' the processing steps required for WRIC data
#'
#' @format A data frame with 331 rows and 9 variables:
#' \describe{
#'   \item{time}{Time data was collected for each row -- down to minute and second}
#'   \item{InflowO2}{Measured amount of oxygen that is flowing into the WRIC}
#'   \item{InflowCO2}{Measured amount of carbon dioxide that is flowing into the WRIC}
#'   \item{InflowRH}{}
#'   \item{InflowRate}{The rate at which all gases are flowing into the WRIC}
#'   \item{OutflowO2}{Measured amount of oxygen that is flowing out of the WRIC}
#'   \item{OutflowCO2}{Measured amount of carbon dioxide that is flowing out of the WRIC}
#'   \item{ChamberTemp}{Temperature of the interior of the WRIC}
#'   \item{Notes_Corrected}{Column that denotes when events (such as eating, moving, etc) occur in the WRIC session}
#'
#' }
#' @source Select columns from data generated in 10.1016/j.physbeh.2025.115037
#' @examples
#' data(human_data_example)
#' head(human_data_example)
"human_data_example"


