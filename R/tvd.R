
predict_tvd <- function(t, x, t0) {

    where_t0 <- c(max(which(t0 >= t)), min(which(t0 <= t)))
    s <- x[where_t0]
    t_loc <- t[where_t0]
    slope <- (s[2] - s[1]) / (t_loc[2] - t_loc[1])
    out <- slope * (t0 - t_loc[1]) + s[1]
    out
}

#' @import Matrix
tvd_mm <- function(y, lam, Nit, tol) {

  stopifnot(is.numeric(y), length(y) >= 2)
  if (!is.numeric(lam) || length(lam) != 1 || lam <= 0) {
    stop("'lam' must be a positive scalar.")
  }
  if (!is.numeric(Nit) || length(Nit) != 1 || Nit < 1) {
    stop("'Nit' must be a positive integer.")
  }

  # Ensure column form (dense) for y
  y <- as.numeric(y)
  N <- length(y)
  y <- Matrix::Matrix(y, ncol = 1, sparse = FALSE)  # dgeMatrix (dense)

  # First-order difference operator D (size (N-1) x N)
  # Each row i has [-1, +1] at columns (i, i+1)
  D <- Matrix::sparseMatrix(
    i = c(1:(N-1), 1:(N-1)),
    j = c(1:(N-1), 2:N),
    x = c(rep(-1, N-1), rep(1, N-1)),
    dims = c(N - 1, N)
  )

  # DDT is (N-1) x (N-1), tridiagonal with [2 on diag, -1 on off-diagonals]
  DDT <- D %*% Matrix::t(D)

  # Initialization
  x <- y
  Dx <- D %*% x
  Dy <- D %*% y
  cost <- rep(0, Nit)

  for (k in seq_len(Nit)) {
    # F = diag(|Dx|/lam) + D D'
    Fmat <- Matrix::Diagonal(n = N - 1, x = as.numeric(abs(Dx)) / lam) + DDT

    # Solve the banded sparse system: F * z = Dy
    z <- Matrix::solve(Fmat, Dy)  # returns a (N-1) x 1 dense matrix

    # Update x
    x <- y - Matrix::t(D) %*% z

    # Update Dx and cost
    Dx <- D %*% x
    diff_xy <- x - y
    cost[k] <- 0.5 * sum(as.numeric(diff_xy)^2) + lam * sum(abs(as.numeric(Dx)))

    if (k > 3 && abs((cost[k] - cost[k-1]) / cost[k-1]) < tol) break
  }

  list(x = as.vector(as.numeric(x)), cost = cost[1:k], niter = k)
}


#' Total Variation Denoising Derivative Estimate
#'
#' Signal processes the derivative terms using total variation denonising (TVD)
#'
#' @param timevar character: indicates name of variable that the time variable is stored within data.
#' The corresponding variable must be POSITXct type.
#' @param outflow_o2var,outflow_co2var character: indicates name of variable that stores the Oxygen/CO2 Outflow data within data
#' @param data data frame: data frame containing the raw human data
#' the first row of this data frame should be the first time point of usable data
#' @param cv logical: TRUE if you would like to use leave-one-out cross validation to estimate the regularization parameter
#' @param regularization_param scalar: value of the regularization parameter to be used in the TVD algorithm
#' @param max_iter integer: maximum number of iterations to fit
#' @param tol scalar: tolerance for convergence
#' @return The estimated derivatives using the TVD method. A data frame with 4 columns -- time, dO2, dCO2, dN2
#' @examples
#' library(wRicdataprocessing)
#' data(human_data_example)
#' human_data_derivatives <- tvd(timevar = "time",
#'                               outflow_o2var = "OutflowO2",
#'                               outflow_co2var = "OutflowCO2",
#'                               human_data_example, regularization_param = .002,
#'                               max_iter = 50, tol = 1e-5)
#' @import Matrix
#' @export
tvd <- function(timevar, outflow_o2var, outflow_co2var, data, cv = TRUE,
                regularization_param = NULL, max_iter = 100, tol = 1e-3) {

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

  data$corrected_out_o2 <- data[,outflow_o2var]
  data$corrected_out_co2 <- data[,outflow_co2var]
  data$corrected_out_n2 <- with(data, 100 - corrected_out_o2 - corrected_out_co2)


  tmp  <- lapply(1:nrow(data), function(i) {
    if (i < 2 | i > nrow(data) - 1) {
      return(data.frame(timevar = data[i,timevar], dO2 = NA, dCO2 = NA, dN2 = NA))
    }

    data.frame(timevar = data[i,timevar],
               dO2  = (data$corrected_out_o2[i] - data$corrected_out_o2[i - 1]),
               dCO2 = (data$corrected_out_co2[i] - data$corrected_out_co2[i - 1]),
               dN2  = (data$corrected_out_n2[i] - data$corrected_out_n2[i - 1]))
  })

  outdf <- do.call(rbind, tmp)
  rownames(outdf) <- NULL
  colnames(outdf)[1] <- timevar

  outdf <- na.omit(outdf)
  outdf$new_tmp_timevar <- outdf[,timevar] - min(outdf[,timevar])

  if (cv == TRUE) {
    lambda_grid <- seq(0.00025, .1, length.out = 40)
    track_errors <- rep(NA, length(lambda_grid))

    for (j in 1:length(lambda_grid)){
      ## Split into leave-one out sets
      sum_val <- 0
      lambda <- lambda_grid[j]
      for (i in 2:(nrow(outdf) - 1)){
        truth <- outdf[i,]

        estO2 <- tvd_mm(y = outdf$dO2[-i], lam = lambda, Nit = max_iter, tol = tol)$x
        predO2 <- predict_tvd(as.numeric(outdf$new_tmp_timevar[-i]), estO2, as.numeric(outdf$new_tmp_timevar[i]))

        estCO2 <- tvd_mm(y = outdf$dCO2[-i], lam = lambda, Nit = max_iter, tol = tol)$x
        predCO2 <- predict_tvd(as.numeric(outdf$new_tmp_timevar[-i]), estCO2, as.numeric(outdf$new_tmp_timevar[i]))

        estN2 <- tvd_mm(y = outdf$dN2[-i], lam = lambda, Nit = max_iter, tol = tol)$x
        predN2 <- predict_tvd(as.numeric(outdf$new_tmp_timevar[-i]), estN2, as.numeric(outdf$new_tmp_timevar[i]))

        sum_val <- sum_val + (predO2 - truth$dO2)^2 + (predCO2 - truth$dCO2)^2 + (predN2 - truth$dN2)^2
      }

      track_errors[j] <- sum_val #### If current value is higher than last, stop

      if (j > 1) {
        if (track_errors[j] > track_errors[j-1]) {
          break
        }
      }
    }
    regularization_param <- lambda_grid[which.min(track_errors)]
  }

  outdf$dO2  <- tvd_mm(y = outdf$dO2, lam = regularization_param, Nit = max_iter, tol = tol)$x
  outdf$dCO2 <- tvd_mm(y = outdf$dCO2, lam = regularization_param, Nit = max_iter, tol = tol)$x
  outdf$dN2  <- tvd_mm(y = outdf$dN2, lam = regularization_param, Nit = max_iter, tol = tol)$x

  outdf
}
