################################################################################
# Returns x as string with leading zero to the left of decimal point dropped and
#   with trailing zeros also dropped 
# Author: Alexis Dinno
# Date: Jan 28, 2026
# Takes: A numeric value x.
trim0 <- function(x, digits=2) {
  sub("0+$", "", sub("^(-?)0.", "\\1.", sprintf(paste0("%.",digits,"f",sep=""), as.numeric(x))))
  }