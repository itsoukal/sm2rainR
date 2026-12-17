# sm2rainR

`sm2rainR` estimates rainfall from soil moisture using the SM2RAIN algorithm of
[Brocca et al. (2013)](https://doi.org/10.1002/grl.50173) and
[Brocca et al. (2014)](https://doi.org/10.1002/2014JD021489).
The package includes soil moisture and rainfall series from 16 sites.

## Installation and tutorial

The [package vignette](vignettes/sm2rainR.Rmd) walks through input
preparation, parameter fitting, and evaluation on a held-out period. To
install the package and build the HTML vignette, use Pandoc and run the
following in R.

```r
# install.packages("remotes")
remotes::install_github("itsoukal/sm2rainR", dependencies = TRUE,
                        build_vignettes = TRUE)
vignette("sm2rainR", package = "sm2rainR")
```

## Quick start

```r
library(sm2rainR)
ts_df <- sm2rainR::data[[1]]

set.seed(1)
fit <- sm2rainCalib(data = ts_df, NN = 24)
print(fit$obj)

sim <- sm2rain(PAR = fit$params, data = ts_df, NN = 24)
plot(sim$Pobs, type = "l", xlab = "Block", ylab = "Rainfall (mm)")
lines(sim$Psim, col = "red")
legend("topleft", c("Observed", "Simulated"), col = c("black", "red"), lty = 1)
```

Supply timestamps, relative soil moisture on a 0 to 1 scale, and observed
interval rainfall in mm, in that column order. The rainfall in each row
covers the interval from that row's timestamp to the following timestamp.
Use `NN = 1` for estimates at the input sampling interval. Use `NN = 24` for
24-hour totals from hourly data, with blocks starting at the first row.
Simulation marks intervals that cross timestamp gaps as missing and drops
any incomplete final block.

`fit$obj` is the calibration NSE for the default objective. The standalone
`sm2rainNSE()` function returns negative NSE for use in minimization. Both
correlation and NSE use finite observation-estimate pairs.
