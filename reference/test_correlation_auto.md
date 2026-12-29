# test for correlation coefficients

test for correlation coefficients

## Usage

``` r
test_correlation_auto(x, by, method, conf_level = 0.95)
```

## Arguments

- x:

  vector

- by:

  another vector

- method:

  "pearson", "kendall", or "spearman"

- conf_level:

  confidence level for Pearson's correlation interval.

## Value

the correlation test with appropriate method

## Details

Method labels follow the selection logic in R's
[cor.test.R](https://github.com/wch/r-source/blob/trunk/src/library/stats/R/cor.test.R)
and
[prho.c](https://github.com/wch/r-source/blob/trunk/src/library/stats/src/prho.c).

## Author

Dan Chaltiel, David Hajage
