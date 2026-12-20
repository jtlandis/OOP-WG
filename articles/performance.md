# Performance

``` r

library(S7)
```

The dispatch performance should be roughly on par with S3 and S4, though
as this is implemented in a package there is some overhead due to
`.Call` vs `.Primitive`.

``` r

Text := new_class(parent = class_character)
Number := new_class(parent = class_double)

x <- Text("hi")
y <- Number(1)

foo_S7 := new_generic("x")
method(foo_S7, Text) <- function(x, ...) paste0(x, "-foo")

foo_S3 <- function(x, ...) {
  UseMethod("foo_S3")
}

foo_S3.Text <- function(x, ...) {
  paste0(x, "-foo")
}

library(methods)
setOldClass(c("Number", "numeric", "S7_object"))
setOldClass(c("Text", "character", "S7_object"))

setGeneric("foo_S4", function(x, ...) standardGeneric("foo_S4"))
#> [1] "foo_S4"
setMethod("foo_S4", c("Text"), function(x, ...) paste0(x, "-foo"))

# Measure performance of single dispatch
bench::mark(foo_S7(x), foo_S3(x), foo_S4(x))
#> # A tibble: 3 × 6
#>   expression      min   median `itr/sec` mem_alloc `gc/sec`
#>   <bch:expr> <bch:tm> <bch:tm>     <dbl> <bch:byt>    <dbl>
#> 1 foo_S7(x)    4.79µs   5.68µs   166362.    10.9KB     33.3
#> 2 foo_S3(x)    1.96µs   2.37µs   385594.        0B     38.6
#> 3 foo_S4(x)    2.07µs   2.59µs   370028.        0B     37.0

bar_S7 := new_generic(c("x", "y"))
method(bar_S7, list(Text, Number)) <- function(x, y, ...) paste0(x, "-", y, "-bar")

setGeneric("bar_S4", function(x, y, ...) standardGeneric("bar_S4"))
#> [1] "bar_S4"
setMethod("bar_S4", c("Text", "Number"), function(x, y, ...) paste0(x, "-", y, "-bar"))

# Measure performance of double dispatch
bench::mark(bar_S7(x, y), bar_S4(x, y))
#> # A tibble: 2 × 6
#>   expression        min   median `itr/sec` mem_alloc `gc/sec`
#>   <bch:expr>   <bch:tm> <bch:tm>     <dbl> <bch:byt>    <dbl>
#> 1 bar_S7(x, y)    9.9µs   11.6µs    83517.        0B     33.4
#> 2 bar_S4(x, y)    5.6µs   6.71µs   144155.        0B     28.8
```

A potential optimization is caching based on the class names, but lookup
should be fast without this.

The following benchmark generates a class hierarchy of different levels
and lengths of class names and compares the time to dispatch on the
first class in the hierarchy vs the time to dispatch on the last class.

We find that even in very extreme cases (e.g. 100 deep hierarchy 100 of
character class names) the overhead is reasonable, and for more
reasonable cases (e.g. 10 deep hierarchy of 15 character class names)
the overhead is basically negligible.

``` r

library(S7)

gen_character <- function (n, min = 5, max = 25, values = c(letters, LETTERS, 0:9)) {
  lengths <- sample(min:max, replace = TRUE, size = n)
  values <- sample(values, sum(lengths), replace = TRUE)
  starts <- c(1, cumsum(lengths)[-n] + 1)
  ends <- cumsum(lengths)
  mapply(function(start, end) paste0(values[start:end], collapse=""), starts, ends)
}

bench::press(
  num_classes = c(3, 5, 10, 50, 100),
  class_nchar = c(15, 100),
  {
    # Construct a class hierarchy with that number of classes
    Text := new_class(parent = class_character)
    parent <- Text
    classes <- gen_character(num_classes, min = class_nchar, max = class_nchar)
    env <- new.env()
    for (x in classes) {
      assign(x, new_class(x, parent = parent), env)
      parent <- get(x, env)
    }

    # Get the last defined class
    cls <- parent

    # Construct an object of that class
    x <- do.call(cls, list("hi"))

    # Define a generic and a method for the last class (best case scenario)
    foo_S7 := new_generic("x")
    method(foo_S7, cls) <- function(x, ...) paste0(x, "-foo")

    # Define a generic and a method for the first class (worst case scenario)
    foo2_S7 := new_generic("x")
    method(foo2_S7, S7_object) <- function(x, ...) paste0(x, "-foo")

    bench::mark(
      best = foo_S7(x),
      worst = foo2_S7(x)
    )
  }
)
#> # A tibble: 20 × 8
#>    expression num_classes class_nchar      min   median `itr/sec` mem_alloc `gc/sec`
#>    <bch:expr>       <dbl>       <dbl> <bch:tm> <bch:tm>     <dbl> <bch:byt>    <dbl>
#>  1 best                 3          15   4.73µs   5.79µs   161771.        0B     32.4
#>  2 worst                3          15   4.91µs   5.92µs   162736.        0B     32.6
#>  3 best                 5          15    4.8µs   5.82µs   165118.        0B     33.0
#>  4 worst                5          15   4.99µs   6.01µs   160417.        0B     32.1
#>  5 best                10          15   4.82µs   5.84µs   165168.        0B     33.0
#>  6 worst               10          15   5.13µs   6.15µs   156933.        0B     31.4
#>  7 best                50          15   5.05µs   6.17µs   115821.        0B     23.2
#>  8 worst               50          15   6.56µs   7.68µs   126176.        0B     25.2
#>  9 best               100          15   5.28µs   6.42µs   149933.        0B     30.0
#> 10 worst              100          15   8.24µs   9.32µs   103485.        0B     20.7
#> 11 best                 3         100   4.95µs   5.92µs   163200.        0B     32.6
#> 12 worst                3         100   5.29µs    6.2µs   155208.        0B     31.0
#> 13 best                 5         100   4.94µs   5.89µs   162681.        0B     32.5
#> 14 worst                5         100   5.27µs   6.23µs   153936.        0B     30.8
#> 15 best                10         100   4.94µs   5.82µs   164573.        0B     32.9
#> 16 worst               10         100    5.6µs   6.47µs   148874.        0B     29.8
#> 17 best                50         100   5.05µs   6.06µs   157330.        0B     31.5
#> 18 worst               50         100  10.04µs     11µs    88462.        0B     17.7
#> 19 best               100         100   5.33µs   6.41µs   148527.        0B     29.7
#> 20 worst              100         100  15.83µs  16.91µs    57546.        0B     11.5
```

And the same benchmark using double-dispatch

``` r

bench::press(
  num_classes = c(3, 5, 10, 50, 100),
  class_nchar = c(15, 100),
  {
    # Construct a class hierarchy with that number of classes
    Text := new_class(parent = class_character)
    parent <- Text
    classes <- gen_character(num_classes, min = class_nchar, max = class_nchar)
    env <- new.env()
    for (x in classes) {
      assign(x, new_class(x, parent = parent), env)
      parent <- get(x, env)
    }

    # Get the last defined class
    cls <- parent

    # Construct an object of that class
    x <- do.call(cls, list("hi"))
    y <- do.call(cls, list("ho"))

    # Define a generic and a method for the last class (best case scenario)
    foo_S7 := new_generic(c("x", "y"))
    method(foo_S7, list(cls, cls)) <- function(x, y, ...) paste0(x, y, "-foo")

    # Define a generic and a method for the first class (worst case scenario)
    foo2_S7 := new_generic(c("x", "y"))
    method(foo2_S7, list(S7_object, S7_object)) <- function(x, y, ...) paste0(x, y, "-foo")

    bench::mark(
      best = foo_S7(x, y),
      worst = foo2_S7(x, y)
    )
  }
)
#> # A tibble: 20 × 8
#>    expression num_classes class_nchar      min   median `itr/sec` mem_alloc `gc/sec`
#>    <bch:expr>       <dbl>       <dbl> <bch:tm> <bch:tm>     <dbl> <bch:byt>    <dbl>
#>  1 best                 3          15   6.84µs    8.2µs   114872.        0B    34.5 
#>  2 worst                3          15   7.15µs   8.52µs   111658.        0B    33.5 
#>  3 best                 5          15   6.85µs   8.27µs   114550.        0B    34.4 
#>  4 worst                5          15   7.28µs   8.66µs   108718.        0B    32.6 
#>  5 best                10          15   6.92µs   8.31µs   114540.        0B    34.4 
#>  6 worst               10          15   7.51µs   9.01µs   105526.        0B    21.1 
#>  7 best                50          15   7.24µs   8.72µs   106486.        0B    32.0 
#>  8 worst               50          15  10.22µs  11.73µs    81664.        0B    24.5 
#>  9 best               100          15    7.7µs    9.2µs   102950.        0B    30.9 
#> 10 worst              100          15  13.78µs  15.41µs    62257.        0B    18.7 
#> 11 best                 3         100   7.15µs   8.54µs   108351.        0B    32.5 
#> 12 worst                3         100   7.72µs   9.22µs   102884.        0B    30.9 
#> 13 best                 5         100   6.81µs   8.47µs    95318.        0B    28.6 
#> 14 worst                5         100    7.7µs   8.88µs    93493.        0B    28.1 
#> 15 best                10         100    6.8µs    7.6µs   127268.        0B    38.2 
#> 16 worst               10         100   8.94µs   9.73µs    99984.        0B    30.0 
#> 17 best                50         100   7.35µs   8.05µs   120997.        0B    36.3 
#> 18 worst               50         100  16.45µs  17.25µs    56474.        0B    16.9 
#> 19 best               100         100   7.72µs   8.42µs   115303.        0B    34.6 
#> 20 worst              100         100  26.53µs   27.4µs    33032.        0B     9.91
```
