#' Bubble Sort
#'
#' @description
#' Sorts a vector in ascending order using the bubble sort algorithm.
#' Missing values (NA or NaN) are moved to the end of the resulting vector.
#'
#' Bubble sort works well for small or nearly sorted arrays, but
#' otherwise has rather poor time complexity.
#'
#' @param x A numeric, integer, character or logical vector to be sorted.
#'
#' @return A sorted vector of the same type as the input vector,
#' with missing values (NA or NaN) placed at the end.
#' @export
#'
#' @examples
#' bubble_sort(c(4,12,1,NA,-Inf))
#' bubble_sort(c("Justus", "Ali", "Zuckerberg"))
#' bubble_sort(c(TRUE, FALSE, TRUE))
bubble_sort <- function(x) {
  if (length(x) < 2) return(x)
  missing <- x[is.na(x)]
  x <- x[!is.na(x)]
  # for as many rounds - 1, as there are entries in the vector
  for (i in 1:(length(x)-1)) {
    swapped <- F
    # start left (idx 1 - or 0 in normal programming languages)
    # and compare value with value of next index.
      # if value of idx is larger than value of idx+1, swap entries
    # since largest unsorted value will always end up at the right
    # place, every round the max idx is reduced by one.
    for (j in 1:(length(x)-i)) {
      if (x[j] > x[j+1]) {
        temp <- x[j]    # Manual swapping avoids the overhead of calling replace(),
        x[j] <- x[j+1]  # but does not necessarily avoid vector copies in R.
        x[j+1] <- temp
        swapped <- T
      }
    }
    # if there is a round, where nothing needed to be swapped,
    # the vector is sorted already.
    if (!swapped) break
  }
  return(c(x, missing))
}
