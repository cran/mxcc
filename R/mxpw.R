#-----------------------------------------------------------------------------#
#R Package for Maxwell Control Charts                                         #
#  Written by: Zahid Khan, Zsolt T. Kosztyan                                  #
#              Department of Quantitative Methods                             #
#              University of Pannonia, Hungary                                #
#              kosztyan.zsolt@gtk.uni-pannon.hu                               #
# Last modified: December 2026                                                #
#-----------------------------------------------------------------------------#

#' @import graphics
#' @export
#  Plot power curves for V or VSQ chart
mxpw <- function(n = 1,
                 delta = seq(1, 3, length.out = 100),
                 alpha = 0.0027,
                 type = "V") {

  if (!type %in% c("V", "VSQ")) {
    stop("Invalid chart type. Please choose 'V' or 'VSQ'.")
  }

  pd <- sapply(n, function(nn) {
    sapply(delta, function(dd) .mxpow(nn, alpha, dd, type = type))
  })

  if (is.vector(pd)) {
    pd <- matrix(pd, ncol = length(n))
  }

  line_types <- c("solid", "dashed", "dotted", "dotdash")
  lt <- line_types[(seq_along(n) - 1) %% length(line_types) + 1]

  plot(delta, pd[, 1], type = "l", lty = lt[1], lwd = 2,
       xlab = "Shift constant", ylab = "Power", ylim = c(0, 1), main = "")

  if (length(n) > 1) {
    for (i in 2:length(n)) {
      lines(delta, pd[, i], lty = lt[i], lwd = 2)
    }
    legend("topleft", legend = paste("n =", n), lty = lt, lwd = 2)
  }
}
