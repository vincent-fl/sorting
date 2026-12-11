#' Selection Sort
#'
#' @description
#' Sorts a vector in ascending order using the selection sort algorithm.
#' Missing values (NA or NaN) are moved to the end of the resulting vector.
#'
#' The performance of selection sort is independent of the distribution of
#' the input vector. The algorithm is generally slower than many
#' alternatives, but it also reliably requires little memory.
#'
#' @param x A numeric, integer, character or logical vector to be sorted.
#'
#' @return A sorted vector of the same type as the input vector,
#' with missing values (NA or NaN) placed at the end.
#' @export
#'
#' @examples
#' selection_sort(c(4,12,1,NA,-Inf))
#' selection_sort(c("Justus", "Ali", "Zuckerberg"))
#' selection_sort(c(TRUE, FALSE, TRUE))
selection_sort <- function(x) {
  if (length(x) < 2) return(x)
  missing <- x[is.na(x)]
  x <- x[!is.na(x)]
  # beginning at the first idx,
  # for each idx (i) compare all other right sided idx values
  # and store a new minimum value, if a value (idx=j) is smaller
  # than the current stored minimum value.
  for (i in 1:(length(x)-1)) {
    minIdx = i
    for (j in (i+1):length(x)) {
      if (x[j] < x[minIdx]) {
        minIdx <- j
      }
    }
    # if the current i not also the found minimum value,
    # swap the values at position minIdx and i.
    # repeat for all other i.
    if (i != minIdx) {
      temp <- x[i]
      x[i] <- x[minIdx]
      x[minIdx] <- temp
    }
  }
  return(c(x, missing))
}
