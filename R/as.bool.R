################################################################################
# Returns a proper boolean value to variables with some text or numeric 
# representations of boolean values, otherwise returns x
# Author: Alexis Dinno
# Date: Sep 20, 2024
# Takes: A variable x

as.bool <- function(x) {
  if (tolower(x)=="true") {
    return(TRUE)
    }
  if (tolower(x)=="t") {
    return(TRUE)
    }
  if (x=="1") {
    return(TRUE)
    }
  if (x==1) {
    return(TRUE)
    }
  if (tolower(x)=="false") {
    return(FALSE)
    }
  if (tolower(x)=="f") {
    return(FALSE)
    }
  if (x=="0") {
    return(FALSE)
    }
  if (x==0) {
    return(FALSE)
    }
  return(x)
  }