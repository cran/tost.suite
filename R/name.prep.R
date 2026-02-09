################################################################################
# Returns s prepared for display as a variable name minus syntactic cruft 
# Author: Alexis Dinno
# Date: Dec 11, 2025
# Takes: A string s

name.prep <- function(s) {
  s <- gsub("\\)","=",s)
  s <- gsub(".*factor\\(","",s)
  return(gsub(".*\\$","",s))
  }