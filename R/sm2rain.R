#' Estimate rainfall from soil moisture
#'
#' @param PAR Numeric vector of three finite, nonnegative parameters in order
#'   `c(Z, a, b)`. `Z` scales changes in soil moisture, `a` scales drainage
#'   per sampling interval, and `b` is the drainage exponent.
#' @param data Data frame whose first three columns are the timestamp, relative
#'   soil moisture (0 to 1), and observed interval rainfall (mm). Timestamps
#'   can be numeric, Date, or POSIXt. Rainfall in row `i` refers to the
#'   interval from timestamp `i` to timestamp `i + 1`.
#' @param NN Positive integer number of intervals per output block. The
#'   default of 24 gives 24-hour totals for hourly input. Blocks start at the
#'   first row, and an incomplete final block is dropped.
#' @param deltaSM Finite, nonnegative soil-moisture increase threshold.
#'   An interval is assigned zero rainfall unless the increase exceeds this
#'   threshold. Simulated totals of at most 1 mm are set to zero.
#'
#' @return A list with `Date` (interval start or mean block start time),
#'   `SM` (starting soil moisture or its block mean), `Psim` (estimated
#'   rainfall), `Pobs` (observed rainfall), and `R` (Pearson correlation
#'   from finite paired values, or `NA` when undefined). A series too
#'   short for one block returns empty vectors and `R = NA`.
#'
#' @details Use approximately equally spaced observations. The nominal step
#'   is the median positive timestamp difference. Simulated intervals are
#'   missing if either endpoint is missing, if time does not increase, or if
#'   the step is outside 0.5 to 1.5 times the nominal step. Negative and
#'   nonfinite observed rainfall is treated as missing. Sums and means
#'   propagate missing values in the corresponding block.
#' @export
#'
#' @examples
#' ts_df <- sm2rainR::data[[1]]
#' sim <- sm2rain(c(64.65, 2.09, 10.41), ts_df, NN = 24)
#' plot(sim$Pobs, type = "l")
#' lines(sim$Psim, col = "red")
sm2rain <- function(PAR, data, NN = 24, deltaSM = 0.005) {
  if (!sm2rain_valid_parameters(PAR)) {
    stop("PAR must contain three finite, nonnegative parameters.", call. = FALSE)
  }
  if (!sm2rain_whole_number(NN, 1)) {
    stop("NN must be a positive integer.", call. = FALSE)
  }
  if (!is.numeric(deltaSM) || length(deltaSM) != 1L ||
      !is.finite(deltaSM) || deltaSM < 0) {
    stop("deltaSM must be a finite, nonnegative number.", call. = FALSE)
  }
  if (!is.data.frame(data) || ncol(data) < 3L) {
    stop("data must be a data frame with timestamp, soil moisture, and rainfall columns.",
         call. = FALSE)
  }

  dates <- data[[1L]]
  if (inherits(dates, "POSIXlt")) {
    dates <- as.POSIXct(dates)
  }
  if (!is.null(dim(dates)) ||
      !((is.numeric(dates) && !is.complex(dates)) ||
        inherits(dates, c("Date", "POSIXct")))) {
    stop("Timestamps must be numeric, Date, or POSIXt values.", call. = FALSE)
  }

  moisture <- data[[2L]]
  observed <- data[[3L]]
  if (is.logical(moisture) && all(is.na(moisture))) {
    storage.mode(moisture) <- "double"
  }
  if (is.logical(observed) && all(is.na(observed))) {
    storage.mode(observed) <- "double"
  }
  if (!is.numeric(moisture) || is.complex(moisture) || !is.null(dim(moisture)) ||
      !is.numeric(observed) || is.complex(observed) || !is.null(dim(observed))) {
    stop("Soil moisture and rainfall must be numeric columns.", call. = FALSE)
  }
  moisture[!is.finite(moisture)] <- NA_real_
  if (any(moisture < 0 | moisture > 1, na.rm = TRUE)) {
    stop("Soil moisture must be scaled to the interval [0, 1].", call. = FALSE)
  }

  intervals <- seq_len(max(0L, nrow(data) - 1L))
  if (length(intervals) < NN) {
    return(list(Date = dates[integer(0)], SM = numeric(0),
                Psim = numeric(0), Pobs = numeric(0), R = NA_real_))
  }

  start_moisture <- moisture[intervals]
  end_moisture <- moisture[intervals + 1L]
  change <- end_moisture - start_moisture
  steps <- diff(as.numeric(dates))
  forward <- is.finite(steps) & steps > 0
  typical_step <- stats::median(steps[forward])
  regular <- forward & steps >= typical_step / 2 & steps <= 1.5 * typical_step
  valid <- regular & is.finite(change)
  wet <- valid & change > deltaSM

  simulated <- rep(NA_real_, length(intervals))
  simulated[valid] <- 0
  drainage <- (start_moisture[wet]^PAR[3L] + end_moisture[wet]^PAR[3L]) / 2
  simulated[wet] <- PAR[1L] * change[wet] + PAR[2L] * drainage

  dates <- dates[intervals]
  dates[!is.finite(as.numeric(dates))] <- NA
  observed <- observed[intervals]
  observed[!is.finite(observed) | observed < 0] <- NA_real_

  if (NN > 1L) {
    blocks <- length(intervals) %/% NN
    keep <- seq_len(blocks * NN)
    simulated <- colSums(matrix(simulated[keep], nrow = NN))
    observed <- colSums(matrix(observed[keep], nrow = NN))
    start_moisture <- colMeans(matrix(start_moisture[keep], nrow = NN))
    mean_dates <- colMeans(matrix(as.numeric(dates[keep]), nrow = NN))
    if (inherits(dates, "Date")) {
      mean_dates <- as.Date(mean_dates, origin = "1970-01-01")
    } else if (inherits(dates, "POSIXct")) {
      mean_dates <- .POSIXct(mean_dates, tz = attr(dates, "tzone"))
    }
    dates <- mean_dates
  }

  simulated[which(simulated <= 1)] <- 0
  paired <- is.finite(observed) & is.finite(simulated)
  x <- observed[paired]
  y <- simulated[paired]
  correlation <- NA_real_
  if (length(x) >= 2L && any(x != x[1L]) && any(y != y[1L])) {
    correlation <- stats::cor(x, y)
  }
  list(Date = dates, SM = start_moisture, Psim = simulated,
       Pobs = observed, R = correlation)
}

sm2rain_valid_parameters <- function(x) {
  is.numeric(x) && !is.complex(x) && is.null(dim(x)) && length(x) == 3L &&
    all(is.finite(x)) && all(x >= 0)
}

sm2rain_whole_number <- function(x, minimum) {
  is.numeric(x) && !is.complex(x) && length(x) == 1L && is.finite(x) &&
    x >= minimum && x <= .Machine$integer.max && x == floor(x)
}
