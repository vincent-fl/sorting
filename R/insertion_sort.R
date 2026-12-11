#' Insertion Sort
#'
#' @description
#' Sorts a vector in ascending order using the insertion sort algorithm.
#' Missing values (NA or NaN) are moved to the end of the resulting vector.
#'
#' Works best for (almost) sorted vectors and worst for (almost) reversed sorted vectors.
#'
#' @param x A numeric, integer, character or logical vector to be sorted.
#'
#' @return A sorted vector of the same type as the input vector,
#' with missing values (NA or NaN) placed at the end.
#' @export
#'
#' @examples
#' insertion_sort(c(4,12,1,NA,-Inf))
#' insertion_sort(c("Justus", "Ali", "Zuckerberg"))
#' insertion_sort(c(TRUE, FALSE, TRUE))
insertion_sort <- function(x) {
  if (length(x) < 2) return(x)
  missing <- x[is.na(x)]
  x <- x[!is.na(x)]
  # for every idx of the vector, starting by idx 2
  for (i in 2:(length(x))) {
    temp <- x[i]
    j <- i-1
    # if the current idx is not 1 and the
    # left value is smaller, change positions and
    # check next left neighbor.
    # (works very well in "the farmer was replaced")
    while (j >= 1 && x[j] > temp) {
      x[j+1] <- x[j]
      j <- j-1
    }
    x[j+1] <- temp
  }
  return(c(x, missing))
}
