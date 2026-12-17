#' Calibrate SM2RAIN parameters using differential evolution
#'
#' @param fn Objective function to minimize, called with the parameter vector
#'   as its first argument and the named arguments `data`, `NN`, and
#'   `deltaSM`. The default, `sm2rainNSE`, minimizes negative
#'   Nash-Sutcliffe efficiency.
#' @inheritParams sm2rain
#' @param lb,ub Three finite nonnegative lower and upper bounds in the same
#'   parameter order as \code{PAR} in \code{\link{sm2rain}}.
#' @param itermax Positive integer maximum number of optimization iterations.
#' @param NP Integer population size of at least four.
#' @param parallelType Parallel backend passed to DEoptim. Use 0 for serial
#'   (default), 1 for a socket cluster, or 2 for a foreach backend.
#'
#' @return A list with `params` (the fitted parameters) and `obj`
#'   (the negative of the minimized objective, which is NSE with the default
#'   objective). Calibration fails if it finds no finite objective value.
#' @export
#'
#' @examples
#' ts_df <- head(sm2rainR::data[[1]], 2400)
#' set.seed(1)
#' fit <- sm2rainCalib(data = ts_df, itermax = 5)
#' print(fit$obj)
sm2rainCalib <- function(fn = sm2rainNSE, data, NN = 24, deltaSM = 0.005,
                         lb = c(1, 0, 1), ub = c(200, 1800, 150),
                         itermax = 100, NP = 30, parallelType = 0) {
  if (!is.function(fn)) {
    stop("fn must be an objective function.", call. = FALSE)
  }
  if (!sm2rain_valid_parameters(lb) || !sm2rain_valid_parameters(ub) || any(lb > ub)) {
    stop("lb and ub must contain three finite, nonnegative bounds with lb <= ub.",
         call. = FALSE)
  }
  if (!sm2rain_whole_number(itermax, 1) || !sm2rain_whole_number(NP, 4)) {
    stop("itermax must be positive and NP must be at least four, both integers.",
         call. = FALSE)
  }
  if (!sm2rain_whole_number(parallelType, 0) || parallelType > 2L) {
    stop("parallelType must be 0, 1, or 2.", call. = FALSE)
  }

  if (identical(fn, sm2rainNSE) && !is.finite(fn(c(0, 0, 1), data, NN, deltaSM))) {
    stop("NSE requires at least two finite rainfall pairs and varying observed rainfall.",
         call. = FALSE)
  }
  control <- DEoptim::DEoptim.control(NP = NP, itermax = itermax,
                                       parallelType = parallelType, trace = FALSE)
  fit <- DEoptim::DEoptim(fn, lower = lb, upper = ub, control = control,
                         data = data, NN = NN, deltaSM = deltaSM)$optim
  if (!is.finite(fit$bestval)) {
    stop("Calibration found no finite objective value.", call. = FALSE)
  }
  list(params = fit$bestmem, obj = -fit$bestval)
}
