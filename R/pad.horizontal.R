################################################################################
# pad.horizontal returns a string containing the number of light horizontal box-
# drawing bars given as an argument.
# Author: Alexis Dinno
# Date: 09-14-2024
# Takes: A single positive integer
pad.horizontal <- function(n) {
# Returns a string of n hyphens.
  return(paste0(rep("\U2500",n),collapse=""))
  }
