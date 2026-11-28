# Name-wise outer product of two matrices

Calculates the outer product of two matrices. The outer product is the
product of all combinations of rows and columns. The result is a
four-dimensional array.

## Usage

``` r
outerproduct_byname(multiplicand, multiplier)
```

## Arguments

- multiplicand:

  The left side of the outer product.

- multiplier:

  The right side of the outer product.

## Value

The four-dimensional outer product of two matrices.

## Details

Row and column types are ignored for this calculation, and the result
does not contain row or column types.

Note that which order of multiplicand and multiplier does not affect the
result, except that the order of indices may be different.

Note, too, that no rows and no columns are not added to multiplicand or
multiplier to ensure conformity for the outer product operation. All
combinations of rows and columns are present in the result. There is no
need, and doing so would only increase memory usage.

## Examples

``` r
A <- matrix(c(2, 3), nrow = 2, ncol = 1, dimnames = list(c("Ar1", "Ar2"), "Ac1"))
A
#>     Ac1
#> Ar1   2
#> Ar2   3
B <- matrix(10, nrow = 1, ncol = 1, dimnames = list("Br1", "Bc1"))
B
#>     Bc1
#> Br1  10
outerproduct_byname(A, B)
#> , , Br1, Bc1
#> 
#>     Ac1
#> Ar1  20
#> Ar2  30
#> 
outerproduct_byname(B, A)
#> , , Ar1, Ac1
#> 
#>     Bc1
#> Br1  20
#> 
#> , , Ar2, Ac1
#> 
#>     Bc1
#> Br1  30
#> 
df <- tibble::tibble(Acol = list(A, A, A), 
                     Bcol = list(B, B, B)) |> 
  dplyr::mutate(
    AB = outerproduct_byname(Acol, Bcol)
  )
df
#> # A tibble: 3 × 3
#>   Acol          Bcol          AB                   
#>   <list>        <list>        <list>               
#> 1 <dbl [2 × 1]> <dbl [1 × 1]> <dbl [2 × 1 × 1 × 1]>
#> 2 <dbl [2 × 1]> <dbl [1 × 1]> <dbl [2 × 1 × 1 × 1]>
#> 3 <dbl [2 × 1]> <dbl [1 × 1]> <dbl [2 × 1 × 1 × 1]>
df$Acol
#> [[1]]
#>     Ac1
#> Ar1   2
#> Ar2   3
#> 
#> [[2]]
#>     Ac1
#> Ar1   2
#> Ar2   3
#> 
#> [[3]]
#>     Ac1
#> Ar1   2
#> Ar2   3
#> 
df$Bcol
#> [[1]]
#>     Bc1
#> Br1  10
#> 
#> [[2]]
#>     Bc1
#> Br1  10
#> 
#> [[3]]
#>     Bc1
#> Br1  10
#> 
df$AB
#> [[1]]
#> , , Br1, Bc1
#> 
#>     Ac1
#> Ar1  20
#> Ar2  30
#> 
#> 
#> [[2]]
#> , , Br1, Bc1
#> 
#>     Ac1
#> Ar1  20
#> Ar2  30
#> 
#> 
#> [[3]]
#> , , Br1, Bc1
#> 
#>     Ac1
#> Ar1  20
#> Ar2  30
#> 
#> 
```
