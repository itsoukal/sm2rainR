library(sm2rainR)

par <- c(10, 0, 1)
series <- data.frame(time = 1:5, sm = c(0, 0.2, 0.4, 0.6, 1),
                     rain = c(2, 2, 2, 4, 99))
result <- sm2rain(par, series, NN = 1)
stopifnot(identical(result$Date, 1:4), identical(result$SM, series$sm[1:4]),
          isTRUE(all.equal(result$Psim, c(2, 2, 2, 4))),
          identical(result$Pobs, c(2, 2, 2, 4)),
          isTRUE(all.equal(result$R, 1)))

one <- sm2rain(par, series[1:2, ], NN = 1)
stopifnot(isTRUE(all.equal(one$Psim, 2)), is.na(one$R))
for (n in 0:2) {
  empty <- sm2rain(par, series[seq_len(n), ], NN = 2)
  stopifnot(all(lengths(empty[1:4]) == 0L), is.na(empty$R))
}

for (timestamps in list(as.Date("2024-01-01") + 0:4,
                        as.POSIXct("2024-01-01", tz = "UTC") + 3600 * (0:4))) {
  timed <- series
  timed$time <- timestamps
  result <- sm2rain(par, timed, NN = 2)
  expected <- (as.numeric(timestamps[c(1, 3)]) + as.numeric(timestamps[c(2, 4)])) / 2
  stopifnot(identical(class(result$Date), class(timestamps)),
            identical(attr(result$Date, "tzone"), attr(timestamps, "tzone")),
            isTRUE(all.equal(as.numeric(result$Date), expected)),
            isTRUE(all.equal(result$Psim, c(4, 6))))
}

incomplete <- series
incomplete$sm[3] <- NA
incomplete$sm[5] <- 0.8
incomplete$rain <- c(4, 100, 100, 2, 0)
result <- sm2rain(par, incomplete, NN = 1)
stopifnot(identical(which(is.na(result$Psim)), 2:3),
          isTRUE(all.equal(sm2rainNSE(par, incomplete, NN = 1), 1)),
          is.na(sm2rain(par, incomplete, NN = 2)$Psim[1]))
incomplete$sm <- NA
stopifnot(is.na(sm2rain(par, incomplete, NN = 1)$R),
          identical(sm2rainNSE(par, incomplete, NN = 1), Inf))
unobserved <- series
unobserved$rain <- NA
result <- sm2rain(par, unobserved, NN = 1)
stopifnot(isTRUE(all.equal(result$Psim, c(2, 2, 2, 4))),
          all(is.na(result$Pobs)), is.na(result$R))

gap <- series
gap$time <- c(1, 2, 99, 99, 100)
gap$rain[2] <- -999
result <- sm2rain(par, gap, NN = 1)
stopifnot(identical(which(is.na(result$Psim)), 2:3),
          is.na(sm2rain(par, gap, NN = 2)$Pobs[1]))

dry <- series
dry$rain[] <- 0
stopifnot(is.na(sm2rain(par, dry, NN = 1)$R),
          identical(sm2rainNSE(par, dry, NN = 1), Inf))
assert_error <- function(expr, expected) {
  error <- tryCatch(force(expr), error = identity)
  stopifnot(inherits(error, "error"), grepl(expected, conditionMessage(error), fixed = TRUE))
}
assert_error(sm2rainCalib(data = dry, NN = 1), "NSE requires")
assert_error(sm2rain(par, series, NN = 1.5), "positive integer")
assert_error(sm2rain(c(1, 1), series, NN = 1), "three finite")

objective <- function(x, data, NN, deltaSM) {
  data[[1L]][1L] + NN + deltaSM
}
set.seed(1)
fit <- sm2rainCalib(fn = objective, data = series, NN = 2, deltaSM = 0.5,
                    itermax = 2, parallelType = 0)
stopifnot(identical(fit$obj, -3.5))
fit <- sm2rainCalib(data = series, NN = 1, itermax = 2)
stopifnot(isTRUE(all.equal(fit$obj, -sm2rainNSE(fit$params, series, NN = 1))))
