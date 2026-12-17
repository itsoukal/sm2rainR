#' Negative Nash-Sutcliffe efficiency for calibration
#'
#' @inheritParams sm2rain
#'
#' @return Negative Nash-Sutcliffe efficiency (NSE), computed using the
#'   same finite observation-estimate pairs for both sums of squares.
#'   Returns `Inf` when NSE is undefined, including with fewer than two
#'   pairs or constant observed rainfall.
#' @export
#'
#' @examples
#' ts_df <- sm2rainR::data[[1]]
#' efficiency <- -sm2rainNSE(c(64.65, 2.09, 10.41), ts_df, NN = 24)
#' print(efficiency)
sm2rainNSE <- function(PAR, data, NN = 24, deltaSM = 0.005) {
  result <- sm2rain(PAR, data, NN, deltaSM)
  paired <- is.finite(result$Pobs) & is.finite(result$Psim)
  observed <- result$Pobs[paired]
  simulated <- result$Psim[paired]
  if (length(observed) < 2L) {
    return(Inf)
  }

  total <- sum((observed - mean(observed))^2)
  if (!is.finite(total) || total == 0) {
    return(Inf)
  }
  sum((simulated - observed)^2) / total - 1
}
