#' Linearly interpolate values within the points (xrates, yrates)
#'
#' @param xnow scalar: the x value at which to interpolate
#' @param xrates vector: the vector of x values to interpolate between
#' @param yrates vector: must be the same length as xrates. the vector of y values to interpolate between
#' @return scalar value that corresponds to the linearly interpolated y from the xnow input
#' @noRd
interpolate <- function(xnow, xrates, yrates){
  if (length(xrates) != length(yrates)) {
    warning("Ranges need to be the same size")
    return(NA)
  }

  ## check if increasing or decreasing
  if (all(diff(xrates) < 0)) { # decreasing
    # pick what the lower time range this particular point is in
    lo <- suppressWarnings(max(which(xnow < xrates)))
    if (!is.finite(lo)) {
      ## if it is below the lowest, then return the smallest value observed
      ## in the data that we're interpolating
      return(yrates[1])
    } else if (lo == length(xrates)) {
      ## if it is above the highest value, then return the largest value
      ## observed in the data we are interpolating
      return(yrates[length(xrates)])
    }
    ## the upper value of the range is one above the lower
    hi <- lo + 1
  } else if (all(diff(xrates) > 0)) { #increasing
    ## find the highest value in the range
    hi <- suppressWarnings(min(which(xnow < xrates)))
    if (!is.finite(hi)) {
      ## if the highest value is above the larges interpolation value,
      ## then return the largest value
      return(yrates[length(xrates)])
    } else if (hi == 1) {
      ## if it is below the lowest, then return the smallest value observed
      ## in the data that we're interpolating
      return(yrates[1])
    }
    ## the lower range will be one below the upper
    lo <- hi - 1
  } else {
    stop("not sorted")
  }

  ## x and y values of the range found above
  x1 <- xrates[lo]
  x2 <- xrates[hi]
  y1 <- yrates[lo]
  y2 <- yrates[hi]
  ## calcualte the slope of the line
  slope <- (y1 - y2) / (x1 - x2)
  ## calculate the corrected value based on the line between the two points chosen (x1, y1) and (x2, y2)
  interpolate <- slope * (xnow - x1) + y1
  return(interpolate)
}




#' Use line of best fit with (xrates, yrates) to predict what xnow should be
#'
#' @param xnow scalar: the x value at which to interpolate
#' @param xrates vector: the vector of x values to interpolate between
#' @param yrates vector: must be the same length as xrates. the vector of y values to interpolate between
#' @return scalar value that corresponds to the linearly interpolated y from the xnow input
#' @importFrom stats lm predict.lm
#' @noRd
slope <- function(xnow, xrates, yrates){
  if (length(xrates) != length(yrates)) {
    return("Ranges need to be the same size")
  }

  fit <- lm(yrates ~ xrates)
  # print(fit$coefficients)
  interpolate <- predict(fit, data.frame(xrates = xnow))

  return(interpolate)
}
