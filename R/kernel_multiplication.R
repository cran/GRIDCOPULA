#' @title Calculates the multiplication of gaussian kernel densities
#' @description Returns a vector with the values of the product of densities.
#' @param x a vector with the values of the variable x.
#' @param y a vector with the values of the variable y.
#' @param parameters a vector with the values of the mean and the standard
#' deviation
#' @examples


kernel.multiplication <- function(x, y) {
  f.x <- kde1d(x=x)
  f.y <- kde1d(x=y)
  value <- dkde1d(x,f.x) * dkde1d(y,f.y)
  return(value)
}
