## What is this project about?
The R package *sorting* is the final project for the course **Automation For R** by Jakub Nowosad. The assignment was to create an R package 
based on what we learned in the course. The existence of unit tests was mentioned, but they were explicitly 
outside the scope of the course. Therefore, unit tests were not implemented in this R package.\
The package contains six well-known sorting algorithms that can be applied to R vectors via function calls. 
In addition, a function has been implemented to compare the execution time and memory consumption of the sorting algorithms.

## Installing *sorting*
To install the package, run 
```r
#install.packages("pak")
pak::pak("vincent-fl/sorting")
```

## Available sorting algorithms
- Bubble Sort: *bubble_sort(x)*
- Heap Sort: *heap_sort(x)*
- Insertion Sort: *insertion_sort(x)*
- Merge Sort: *merge_sort(x)*
- Quick Sort: *quick_sort(x)*
- Selection Sort: *selection_sort(x)*

To compare the performance of all implemented algorithms against each other and with that of the base R function *sort()*,
call *compare_sorts(x, iterations=5)*.

## Example usages
```r
library(sorting)
```

```r
bubble_sort(c(1.7, 2, -Inf, 0, -5, 10, NA, 2))
```

```r
merge_sort(c("Till", "Neuhaus", "Naturfotografie"))
```

```r
quick_sort(c(T, F, F, T, F, T, T, T, F, F))
```

```r
sorted <- c(1:1000)
random_pick <- sample(1:1000)

compare_sorts(sorted)
compare_sorts(random_pick)
```
