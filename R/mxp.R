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
# Power Computation of V Chart and VSQ Chart
mxp <- function(n = 1, alpha = 0.0027, delta = 1, type = "V") {
  if (delta < 1 || delta > 6) {
    stop("Delta should be between 1 and 6, inclusive.")
  }
  
  if (type == "V") {
    power <- .mxpow(n, alpha, delta, type = "V")
    return(power)
    
  } else if (type == "VSQ") {
    power <- .mxpow(n, alpha, delta, type = "VSQ")
    return(power)
  } else {
    stop("Invalid chart type. Use 'V' or 'VSQ'.")
  }
}