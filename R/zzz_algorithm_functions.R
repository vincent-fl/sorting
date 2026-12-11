#' Internal Mapping of Sorting Algorithms
#'
#' This internal named list is used by \code{\link{compare_sorts}}
#' to map algorithm names to their corresponding functions.
#'
#' @keywords internal
algorithm_functions <- list(
  base_sort = sort,
  insertion_sort = insertion_sort,
  bubble_sort = bubble_sort,
  selection_sort = selection_sort,
  merge_sort = merge_sort,
  quick_sort = quick_sort,
  heap_sort = heap_sort
)
