#-----------------------------------------------------------------------------#
#                                                                             #
#R Package for Maxwell Control Charts                             #
#                                                                             #
#  Written by: Zahid Khan, Zsolt T. Kosztyan                                  #
#              Department of Quantitative Methods                             #
#              University of Pannonia, Hungary                                #
#              kosztyan.zsolt@gtk.uni-pannon.hu                               #
#                                                                             #
# Last modified: December 2026                                                #
#-----------------------------------------------------------------------------#

# Internal helper: signal probability (power) of the V and VSQ charts with
# probability limits, when the process shifts by the constant 'delta'.
#   type = "V"  : delta multiplies sigma^2
#   type = "VSQ": delta multiplies sigma
# With probability limits the two charts signal on the same samples, so
# .mxpow(n, alpha, delta^2, "V") equals .mxpow(n, alpha, delta, "VSQ").
# The two tail probabilities are added directly (no 1 - ... cancellation),
# which keeps the result accurate for very small alpha and for delta = 1.
.mxpow <- function(n, alpha, delta, type) {
  if (!is.numeric(n) || length(n) != 1 || is.na(n) || n < 1 || n != round(n))
    stop("'n' must be a positive integer.")
  if (!is.numeric(alpha) || length(alpha) != 1 || is.na(alpha) || alpha <= 0 || alpha >= 1)
    stop("'alpha' must be a number in (0, 1).")
  df <- 3 * n
  if (type == "V") {
    a <- (1 / delta) * qgamma(alpha / 2, shape = df / 2, rate = 1)
    b <- (1 / delta) * qgamma(alpha / 2, shape = df / 2, rate = 1, lower.tail = FALSE)
    pgamma(a, shape = df / 2, rate = 1) + pgamma(b, shape = df / 2, rate = 1, lower.tail = FALSE)
  } else if (type == "VSQ") {
    a <- qchisq(alpha / 2, df = df) / delta^2
    b <- qchisq(alpha / 2, df = df, lower.tail = FALSE) / delta^2
    pchisq(a, df = df) + pchisq(b, df = df, lower.tail = FALSE)
  } else {
    stop("Invalid chart type. Use 'V' or 'VSQ'.")
  }
}
