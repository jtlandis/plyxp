# PlySummarizedExperiment Methods

Methods from SummarizedExperiment package re-implemented for
PlySummarizedExperiment.

The following `SummarizedExperiment` accessors have methods for
`PlySummarizedExperiment` objects and behave the same as they do for a
`SummarizedExperiment`:
[`assays()`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html),
`assays<-`,
[`assay()`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html),
`assay<-`,
[`rowData()`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html),
`rowData<-`,
[`colData()`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html),
`colData<-`,
[`metadata()`](https://rdrr.io/pkg/S4Vectors/man/Annotated-class.html),
`metadata<-`,
[`rownames()`](https://rdrr.io/pkg/BiocGenerics/man/row_colnames.html),
[`colnames()`](https://rdrr.io/pkg/BiocGenerics/man/row_colnames.html),
[`nrow()`](https://rdrr.io/r/base/nrow.html),
[`ncol()`](https://rdrr.io/r/base/nrow.html),
[`dimnames()`](https://rdrr.io/r/base/dimnames.html), `dimnames<-` and
[`names()`](https://rdrr.io/r/base/names.html).

## Usage

``` r
se(x)

se(x) <- value

# S4 method for class 'PlySummarizedExperiment,numeric'
assay(x, i, withDimnames = TRUE, ...)

# S4 method for class 'PlySummarizedExperiment'
rowData(x, use.names = TRUE, ...)

# S4 method for class 'PlySummarizedExperiment'
colData(x, ...)
```

## Arguments

- x:

  PlySummarizedExperiment object

- value:

  replacement value

- withDimnames:

  logical, passed to the `SummarizedExperiment` method.

- ...:

  additional arguments, passed to the `SummarizedExperiment` method.

- i:

  character or numeric index of an assay.

- use.names:

  logical, passed to the `SummarizedExperiment` method

## Value

Replacement functions return a PlySummarizedExperiment object. Other
functions will return the same object as the method from
SummarizedExperiment.

## Functions

- `se(PlySummarizedExperiment)`: get the se slot of the
  PlySummarizedExperiment object

- `se(x) <- value`: set the se slot of the PlySummarizedExperiment
  object

- `se(PlySummarizedExperiment) <- value`: set the se slot of the
  PlySummarizedExperiment object

- `se(SummarizedExperiment)`: get the SummarizedExperiment object

- `se(SummarizedExperiment) <- value`: get the SummarizedExperiment
  object

- `assays(PlySummarizedExperiment)`: get the assays o the
  PlySummarizedExperiment object

- `assays(x = PlySummarizedExperiment) <- value`: set the assays of the
  PlySummarizedExperiment object

- `assays(x = PlySummarizedExperiment) <- value`: set the assays of the
  PlySummarizedExperiment object

- `assay(x = PlySummarizedExperiment, i = missing)`: get the first assay
  of the PlySummarizedExperiment object

- `assay(x = PlySummarizedExperiment, i = numeric)`: get assay from a
  PlySummarizedExperiment object

- `assay(x = PlySummarizedExperiment, i = character)`: get assay from a
  PlySummarizedExperiment object

- `assay(x = PlySummarizedExperiment, i = missing) <- value`: set assay
  in a PlySummarizedExperiment object

- `assay(x = PlySummarizedExperiment, i = numeric) <- value`: set assay
  in a PlySummarizedExperiment object

- `assay(x = PlySummarizedExperiment, i = character) <- value`: set
  assay in a PlySummarizedExperiment object

- `rowData(PlySummarizedExperiment)`: get rowData in a
  PlySummarizedExperiment object

- `rowData(PlySummarizedExperiment) <- value`: set rowData in a
  PlySummarizedExperiment object

- `colData(PlySummarizedExperiment)`: get colData in a
  PlySummarizedExperiment object

- `colData(x = PlySummarizedExperiment) <- value`: set colData in a
  PlySummarizedExperiment object

## Examples

``` r
assays(se_simple)
#> List of length 2
#> names(2): counts logcounts
rowData(se_simple)
#> DataFrame with 5 rows and 3 columns
#>              gene    length   direction
#>       <character> <integer> <character>
#> row_1          g1         1           -
#> row_2          g2        24           +
#> row_3          g3        60           +
#> row_4          g4        39           -
#> row_5          g5        37           +
colData(se_simple)
#> DataFrame with 4 rows and 2 columns
#>            sample   condition
#>       <character> <character>
#> col_1          s1       cntrl
#> col_2          s2       cntrl
#> col_3          s3        drug
#> col_4          s4        drug
```
