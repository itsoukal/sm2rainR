#' Soil moisture and rainfall series for 16 sites
#'
#' @format A named list of 16 data frames with subdaily observations.
#'   Some series have gaps or use a sampling interval other than one hour.
#'   Each data frame contains the following columns.
#'   \describe{
#'     \item{Date}{Numeric serial date in days, with fractions for time of day.}
#'     \item{SM}{Relative soil moisture, between 0 and 1.}
#'     \item{Rain}{Observed interval rainfall in mm.}
#'   }
#' @source Personal communication from Luca Brocca.
"data"
