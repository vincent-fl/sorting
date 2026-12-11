#' Heap Sort
#'
#' @description
#' Sorts a vector in ascending order using the heap sort algorithm.
#' Missing values (NA or NaN) are moved to the end of the resulting vector.
#'
#' In theory, heap sort uses little memory, which is not the case here.
#' Presumably, the implementation of the algorithm could still be optimized
#' for memory allocations, but because of R's “copy-and-modify” approach,
#' it never achieves the memory advantages that heap sort actually
#' offers - advantages that Python (using mutable lists or NumPy arrays
#' with in-place modification), for example, would have.
#'
#' @param x A numeric, integer, character or logical vector to be sorted.
#'
#' @return A sorted vector of the same type as the input vector,
#' with missing values (NA or NaN) placed at the end.
#' @export
#'
#' @examples
#' heap_sort(c(4,12,1,NA,-Inf))
#' heap_sort(c("Justus", "Ali", "Zuckerberg"))
#' heap_sort(c(TRUE, FALSE, TRUE))
heap_sort <- function(x) {
  if (length(x) < 2) return(x)
  missing <- x[is.na(x)]
  x <- x[!is.na(x)]
  len <- length(x)
  # function to create sorted "tree", where all
  # children are smaller than the parents
  heapify <- function(x, len, i) {
    # parent
    largest <- i
    # children
    left <- 2*i
    right <- 2*i+1
    # check if one of the children is larger than the parent
    if (left <= len && x[left] > x[largest]) largest <- left
    if (right <= len && x[right] > x[largest]) largest <- right
    # if that's the case, swap this children with the old parent
    if (largest != i) {
      temp <- x[i]
      x[i] <- x[largest]
      x[largest] <- temp
      #print(tracemem(x))
      # recursive call of the function to sort whole tree
      # use old idx of swapped child, to check if swapping
      # did unsort something there
      x <- heapify(x, len, largest)
    }
    return(x)
  }
  # create sorted tree first time for all indexes which
  # can be a parent. start at the deepest level and move
  # towards root
  for (i in floor(len/2):1) x <- heapify(x, len, i)
  # root is the largest number now.
  # swap root (1) with last idx (i) of unsorted part of vector/tree
  # and repair tree afterwards, excluding the sorted part. repeat until
  # tree is of length 1 (smallest number at idx 1)
  for (i in len:2) {
    temp <- x[1]
    x[1] <- x[i]
    x[i] <- temp
    x <- heapify(x, i-1, 1)
  }
  return(c(x, missing))
}
