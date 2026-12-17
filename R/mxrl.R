#-----------------------------------------------------------------------------#
#                                                                             #
#R Package for Maxwell Control Charts                             #
#                                                                             #
#  Written by: Zahid Khan, Zsolt T. Kosztyan                                  #
#              Department of Quantitative Methods                             #
#              University of Pannonia, Hungary                                #
#              kosztyan.zsolt@gtk.uni-pannon.hu                               #
#                                                                             #
# Last modified: December 2026                                                   #
#-----------------------------------------------------------------------------#

#' @export
# Run length distribution characteristics of V Chart and VSQ Chart
mxrl<- function(n = 1, alpha = 0.0027, delta = 1, type = "V") {
  if (delta < 1 || delta > 6) {
    stop("Delta should be between 1 and 6, inclusive.")
  }
  if (!type %in% c("V", "VSQ")) {
    stop("Invalid chart type. Use 'V' or 'VSQ'.")
  }
  # The run length is geometric with success probability p = power
  power <- .mxpow(n, alpha, delta, type = type)
  ARL <- 1 / power
  SDRL <- sqrt(1 - power) / power
  MRL <- max(1, ceiling(log(0.5) / log1p(-power)))   # lower median
  list(ARL = round(ARL, 4), SDRL = round(SDRL, 4), MRL = round(MRL, 4))
}
