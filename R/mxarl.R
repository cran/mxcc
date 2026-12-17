#-----------------------------------------------------------------------------#
#R Package for Maxwell Control Charts                                         #
#  Written by: Zahid Khan, Zsolt T. Kosztyan                                  #
#              Department of Quantitative Methods                             #
#              University of Pannonia, Hungary                                #
#              kosztyan.zsolt@gtk.uni-pannon.hu                               #
# Last modified: December 2026                                                #
#-----------------------------------------------------------------------------#

#' @export
#  Plot ARL curves for V or VSQ chart
mxarl <- function(n = 1,
                  delta = seq(1, 3, length.out = 100),
                  alpha = 0.0027,
                  type = "V") {

  if (!type %in% c("V", "VSQ")) {
    stop("Invalid chart type. Please choose 'V' or 'VSQ'.")
  }

  arl_data <- sapply(n, function(nn) {
    sapply(delta, function(dd) 1 / .mxpow(nn, alpha, dd, type = type))
  })

  if (is.vector(arl_data)) {
    arl_data <- matrix(arl_data, ncol = length(n))
  }

  line_types <- c("solid", "dashed", "dotted", "dotdash")
  lt <- line_types[(seq_along(n) - 1) %% length(line_types) + 1]

  plot(delta, arl_data[, 1], type = "l", lty = lt[1], lwd = 2,
       xlab = "Shift constant", ylab = "ARL", main = "")

  if (length(n) > 1) {
    for (i in 2:length(n)) {
      lines(delta, arl_data[, i], lty = lt[i], lwd = 2)
    }
    legend("topright", legend = paste("n =", n), lty = lt, lwd = 2)
  }
}
