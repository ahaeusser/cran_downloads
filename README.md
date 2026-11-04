
<!-- README.md is generated from README.Rmd. Please edit that file -->

# Download Statistics

Download statistics are retrieved with the
[`cranlogs`](https://CRAN.R-project.org/package=cranlogs) package using
`cranlogs::cran_downloads()`. The data contain raw daily download counts
recorded by the RStudio CRAN mirror.

No adjustments are applied for automated downloads or repeated downloads
following package updates. The counts cover this mirror only and do not
measure unique users or installations.

The analysis is implemented in [`cran_downloads.R`](cran_downloads.R)
and starts on each package’s first CRAN release date. The figures show
daily downloads with a 7-day rolling average, cumulative downloads, the
daily download distribution, monthly totals for completed months, and
downloads in the 30 days before and after eligible package releases.
Monthly curves are interpolated with base R’s `spline()`; points and
annotations show observed monthly totals.

## <sub><img src="figures/logo_echos.png" width="30"></sub> R package {echos}

The package `echos` ([CRAN](https://cran.r-project.org/package=echos) \|
[GitHub](https://github.com/ahaeusser/echos/tree/master) \|
[Website](https://ahaeusser.github.io/echos/)) provides a lightweight
implementation of functions and methods for fast and fully automatic
time series modeling and forecasting using Echo State Networks (ESNs).

<img src="figures/downloads_echos.png" alt="" width="100%" style="display: block; margin: auto;" />

## <sub><img src="figures/logo_tscv.png" width="30"></sub> R package {tscv}

The package `tscv` ([CRAN](https://cran.r-project.org/package=tscv) \|
[GitHub](https://github.com/ahaeusser/tscv/tree/master) \|
[Website](https://ahaeusser.github.io/tscv/)) provides functions and
tools for tidy time series analysis and forecasting as well as time
series cross-validation. This is mainly a set of wrapper and helper
functions as well as some extensions for the packages `tsibble`,
`fable`, and `fabletools`.

<img src="figures/downloads_tscv.png" alt="" width="100%" style="display: block; margin: auto;" />
