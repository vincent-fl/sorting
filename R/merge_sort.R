#' Merge Sort
#'
#' @description
#' Sorts a vector in ascending order using the merge sort algorithm.
#' Missing values (NA or NaN) are moved to the end of the resulting vector.
#'
#' The performance of merge sort is independent of the distribution of the
#' input vector, which makes it robust but also means it does not offer
#' any particular advantages in certain situations.
#'
#' @param x A numeric, integer, character or logical vector to be sorted.
#'
#' @return A sorted vector of the same type as the input vector,
#' with missing values (NA or NaN) placed at the end.
#' @export
#'
#' @examples
#' merge_sort(c(4,12,1,NA,-Inf))
#' merge_sort(c("Justus", "Ali", "Zuckerberg"))
#' merge_sort(c(TRUE, FALSE, TRUE))
merge_sort <- function(x) {
  missing <- x[is.na(x)]
  x <- x[!is.na(x)]

  merge_sort_recursive <- function(x) {
    if (length(x) < 2) return(x)
    # function to later sort sub vectors
    merge <- function(left, right) {
      result <- c()
      while (length(left) > 0 && length(right) > 0) {
        # store smaller value in results and remove it from left or right.
        # repeat as long as both, left and right, are longer then zero.
        if (left[1] <= right[1]) {
          result <- c(result, left[1])
          left <- left[-1]  # note: removes first element instead of returning last element
        } else {
          result <- c(result, right[1])
          right <- right[-1]
        }
      }
      # insert left over values, which are larger then the before sorted values,
      # to the results (right site)
      if (length(left) > 0) result <- c(result, left)
      if (length(right) > 0) result <- c(result, right)
      return(result)
    }
    # divide vector in the middle to create two smaller sub vectors.
    len <- length(x)
    mid <- floor(len/2)
    # do this recursive until all sub vectors only have length of 1 (return at beginning of function)
    left <- merge_sort_recursive(x[1:mid])
    right <- merge_sort_recursive(x[(mid+1):len])  # mid+1 in brackets, since R always uses same operator order (: before +) -> stack overflow
    # small optimization to not sort already sorted parts. Otherwise sort sub vectors with merge()
    if (left[length(left)] <= right[1]) {
      return(c(left, right))
    } else {
      return(merge(left, right))
    }
  }

  return(c(merge_sort_recursive(x), missing))
}
