#-----------------------------------------------------------------------------#
#                                                                             #
#R Package for Maxwell Control Charts                             #
#                                                                             #
#  Written by: Zahid Khan, Zsolt T. Kosztyan                                  #
#              Department of Quantitative Methods                             #
#              University of Pannonia, Hungary                                #
#              kosztyan.zsolt@gtk.uni-pannon.hu                               #
#                                                                             #
# Last modified: December 2026                                                  #
#-----------------------------------------------------------------------------#
  #' @import stats
  #' @export
  # k-sigma multiplier for V chart and VSQ chart
  #  method = "exact"     : k solves P(stat < LCL) + P(stat > UCL) = alpha for the limits
  #                         E(stat) -/+ k*SD(stat), with LCL truncated at 0.
  #  method = "published" : lower alpha-quantile of Gamma(3n/2,1) (V) or chi_{3n} (VSQ), as
  #                         tabulated in Hossain et al. (2017) and Shah et al. (2021).
  #                         It does NOT attain alpha; kept only to reproduce those tables.
  mxm <- function(n = 1, alpha = 0.0027, type = "V",
                  method = c("exact", "published")) {
    method <- match.arg(method)
    if (!type %in% c("V", "VSQ")) stop("Invalid chart type. Please choose 'V' or 'VSQ'.")
    if (!is.numeric(n) || any(n < 1)) stop("'n' must be numeric and >= 1.")
    if (!is.numeric(alpha) || any(alpha <= 0 | alpha >= 1)) stop("'alpha' must be in (0, 1).")
    
    one <- function(n, alpha) {
      d <- 3 * n
      if (method == "published") {
        if (type == "V") return(qgamma(alpha, shape = d / 2, rate = 1))
        return(sqrt(qchisq(alpha, df = d)))
      }
      B <- sqrt(2 / d) * exp(lgamma((d + 1) / 2) - lgamma(d / 2))
      fap <- function(k) {
        if (type == "V") {
          w <- k * sqrt(2 / d); lo <- 1 - w; up <- 1 + w
          (if (lo > 0) pgamma(lo * d / 2, shape = d / 2) else 0) +
            pgamma(up * d / 2, shape = d / 2, lower.tail = FALSE)
        } else {
          w <- k * sqrt(1 - B^2); lo <- B - w; up <- B + w
          (if (lo > 0) pchisq(d * lo^2, df = d) else 0) +
            pchisq(d * up^2, df = d, lower.tail = FALSE)
        }
      }
      uniroot(function(k) fap(k) - alpha, interval = c(1e-8, 60), tol = 1e-12)$root
    }
    unname(mapply(one, n, alpha))
  }
