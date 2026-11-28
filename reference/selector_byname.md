# Create selector matrix

Creates a selector matrix or vector from argument `a`. A selector matrix
has `1` where non-zero elements of `a` are found and `0` where zeros
(within `tol`) elements of `a` are found. If `margin = 1`, the result is
a column vector that tells which rows have non-zero elements in at least
1 column. If `margin = 2`, the result is a row vector that tells which
columns have non-zero elements in at least 1 row. If `margin = c(1, 2)`
(the default), the result is a matrix that tells where non-zero elements
exist.

## Usage

``` r
selector_byname(a, margin = c(1, 2), tol = 1e-10, sumname = "sums")
```

## Arguments

- a:

  The matrix template used to create a selector.

- margin:

  The margin (rows or columns) over which to create a selector.

- tol:

  The tolerance with which values are determined to be zero.

- sumname:

  The name of the row or column containing sums when `margin = 1` or
  `margin = 2`.

## Value

A selection matrix or vector containing `1`s or `0`s.

## Examples

``` r
m <- matrix(c(0, 1e-11, 10,
              -13, 0, 42), byrow = TRUE, 
            nrow = 2, ncol = 3, 
            dimnames = list(c("r1", "r2"), 
                            c("c1", "c2", "c3"))) |> 
  setrowtype("rows") |> setcoltype("cols")
selector_byname(m)
#>    c1 c2 c3
#> r1  0  0  1
#> r2  1  0  1
#> attr(,"rowtype")
#> [1] "rows"
#> attr(,"coltype")
#> [1] "cols"
selector_byname(m, margin = 1)
#>    sums
#> r1    1
#> r2    1
#> attr(,"rowtype")
#> [1] "rows"
#> attr(,"coltype")
#> [1] "cols"
selector_byname(m, margin = 2)
#>      c1 c2 c3
#> sums  1  0  1
#> attr(,"rowtype")
#> [1] "rows"
#> attr(,"coltype")
#> [1] "cols"
```
