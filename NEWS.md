# mxcc 0.0.7

## Bug fixes
* `mxm()`: the k-sigma multiplier is now calibrated so that the in-control ARL
  equals 1/alpha (solved numerically for the stated false-alarm probability).
  Earlier versions returned the lower alpha-quantile of the Gamma/chi
  distribution tabulated in Hossain et al. (2017) and Shah et al. (2021), which
  does not attain the nominal alpha. The previous values remain available with
  `method = "published"`. k-sigma limits in `mxrpc()` and `mxspc()` change
  accordingly; probability limits are unaffected.
* `mxp()`, `mxrl()`, `mxarl()`, `mxpw()`: the VSQ power and ARL computation
  applied the shift in the wrong direction. Power, ARL and power curves for
  `type = "VSQ"` are corrected. `delta` now multiplies sigma^2 for the V chart
  and sigma for the VSQ chart, so the V chart at `delta^2` equals the VSQ
  chart at `delta` (probability limits).
* `mxrl()`: SDRL and MRL are now computed in closed form from the geometric
  run-length distribution instead of by simulation (MRL was off by one in some
  cases).
* Power is computed by adding the two tail probabilities directly, which keeps
  results accurate for very small `alpha`.
* `plot()` methods: points outside the control limits are no longer cut off by
  the y-axis range; legend label "LPC" corrected to "LPL".
* `mxarl()`, `mxpw()`: line types in the plot now match the legend.
* `print()` for `summary` objects now shows the chart type; `print()` and
  `summary()` for `mxspc` objects use the `sigma` element explicitly.

## Changes
* `mxrpc()` and `mxspc()`: added input checks (alpha range, limit type,
  numeric non-negative data without missing values, positive sigma, integer
  `m` and `n`); lower k-sigma limits are truncated at zero.
* Added unit tests (testthat) with independent reference values.
* Added scripts in `inst/scripts/` for the Phase I estimation study, the
  misspecification study and the Monte Carlo validation.

## Removed
* `mxewma()` has been removed. Its centre line was computed incorrectly and it
  was not calibrated to a stated in-control ARL. A corrected Maxwell EWMA chart
  may be added in a future version.
