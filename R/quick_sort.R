#' Quick Sort
#'
#' @description
#' Sorts a vector in ascending order using the quick sort algorithm.
#' Missing values (NA or NaN) are moved to the end of the resulting vector.
#'
#' For the here chosen pivot, quick sort works best for randomized vectors
#' and worst for (almost) sorted vectors.
#'
#' @param x A numeric, integer, character or logical vector to be sorted.
#'
#' @return A sorted vector of the same type as the input vector,
#' with missing values (NA or NaN) placed at the end.
#' @export
#'
#' @examples
#' quick_sort(c(4,12,1,NA,-Inf))
#' quick_sort(c("Justus", "Ali", "Zuckerberg"))
#' quick_sort(c(TRUE, FALSE, TRUE))
quick_sort <- function(x) {
  missing <- x[is.na(x)]
  x <- x[!is.na(x)]
  # choose max depth, since quick sort always has
  # edge cases which could otherwise result in stack overflow!!!
  max_depth <- 4*ceiling(log2(length(x)))
  # recursion in its own function, to only search for NA and calculate max_depth once
  quick_sort_recursive <- function(x, depth=0) {
    if (length(x) < 2) return(x)
    if (depth > max_depth) {
      stop(
        "Quick Sort: Maximum recursion depth exceeded. ",
        "Possible worst-case partitioning."
      )
    }
    # pivot can be also chosen in other ways.
    # Here the edge case are already sorted vectors.
    pivot <- x[length(x)]
    # new pivot idx starts left of smallest idx.
    i <- 0
    # for all indexes which are not the old pivot position
    for (j in 1:(length(x)-1)) {
      # if value at idx j is larger than pivot increment new pivot idx
      # and swap current values at current i and j
      if (x[j] < pivot) {
        i <- i+1
        temp <- x[i]
        x[i] <- x[j]
        x[j] <- temp
      }
    }
    # increment i one last time
    i <- i+1
    # swap pivot with value at new pivot position i
    temp <- x[i]
    x[i] <- pivot
    x[length(x)] <- temp
    pivot_idx <- i
    # all values left of the pivot are now smaller then the pivot
    # and all values right are larger
    # extract those smaller and larger parts and make sure
    # no error occurs due to empty sites
    left <- if (pivot_idx > 1) {
      x[1:(pivot_idx-1)]
    } else x[0]
    right <- if (pivot_idx < length(x)) {
      x[(pivot_idx+1):length(x)]
    } else x[0]
    # call the function recursive until all sub vectors
    # are of length 1, so the function does not get to this point but
    # returns at the beginning.
    left <- quick_sort_recursive(left, depth+1)
    right <- quick_sort_recursive(right, depth+1)
    # return the vector sorted by small value site, pivot and large value site
    return(c(left, x[pivot_idx], right))
  }

  return(c(quick_sort_recursive(x), missing))
}
