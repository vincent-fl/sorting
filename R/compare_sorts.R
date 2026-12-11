#' Compare Sorting Algorithms
#'
#' Benchmarks multiple sorting algorithms by measuring their execution
#' time and memory allocation. The algorithms are evaluated using the
#' same input vector, and their performance is compared based on the
#' median execution time across multiple iterations.
#' Algorithms are also bench marked against sort() from base R.
#'
#' Algorithms that encounter an error during execution are skipped.
#' This is particularly important for \code{\link{quick_sort}}, which does
#' not provide a fallback method in the event of a stack overflow, but
#' instead has a maximum recursion depth.
#'
#' @param x A vector to be sorted by the selected algorithms.
#'
#' @param iterations An integer specifying the number of times each
#'   algorithm is executed for measuring its execution time.
#'   The default is 5.
#'
#' @return A data frame containing the performance measurements for
#'   each successfully evaluated algorithm:
#'   \describe{
#'     \item{Algorithm}{Name of the sorting algorithm.}
#'     \item{Time_ms}{Median execution time in milliseconds.}
#'     \item{Memory_MB}{Total memory allocated during a single execution,
#''       measured in megabytes.}
#'     \item{Largest_Allocation_MB}{Size of the largest individual memory
#'       allocation in megabytes.}
#'   }
#'   The results are sorted in ascending order by median execution time.
#'
#' @examples
#' compare_sorts(sample(1:1000), iterations = 10)
#'
#' @export
compare_sorts <- function(x, iterations=5) {
  # extract function names as strings, e.g., for iterations
  algorithms <- names(algorithm_functions)
  # function to measure memory usage
  measure_memory <- function(fun, x) {
    file <- tempfile()
    utils::Rprofmem(file, threshold = 0)
    invisible(fun(x))
    utils::Rprofmem(NULL)
    lines <- readLines(file, warn=F)
    unlink(file)
    allocations <- grep("^\\s*[0-9]+", lines, value=T)
    sizes <- as.numeric(sub("^\\s*([0-9]+).*", "\\1", allocations))
    list(
      total = sum(sizes, na.rm=T),
      largest = if (length(sizes) > 0) max(sizes) else 0
    )
  }
  # create result vector with lists to store benchmarks
  results <- vector("list", length(algorithms))
  # benchmarking
  for (i in seq_along(algorithms)) {
    fun <- algorithm_functions[[algorithms[i]]]
    times <- tryCatch({  # since the algorithm fails at special conditions (with this pivot, when the list is sorted already)
      replicate(iterations, {
        unname(system.time(fun(x))[["elapsed"]])
      })
    }, error=function(e) {
      message("Algorithm ", algorithms[i], " failed: ",
              conditionMessage(e))
      NULL
    })
    if (is.null(times)) next
    memory <- measure_memory(fun, x)
    results[[i]] <- data.frame(
      Algorithm = algorithms[i],
      Time_ms = stats::median(times)*1000,
      Memory_MB = memory$total/1024^2,
      Largest_Allocation_MB = memory$largest/1024^2
    )
  }
  # create data frame with results
  result <- do.call(rbind, results)
  result <- result[order(result$Time_ms), ]
  rownames(result) <- NULL
  # return
  return(result)
}
