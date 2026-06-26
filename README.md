# rvalidator

`rvalidator` provides lightweight R helpers for the USDA Forest Service
FIADB API.

## Install

```r
devtools::install_github("brycefrank/rvalidator")
```

## Examples

```r
library(rvalidator)

# Retrieve parameter definitions
parameters("snum")

# Generate reports
report <- fullreport(
  list(
    snum = 2,
    wc = 102020,
    rselected = "County code and name",
    cselected = "Land Use - Major"
  )
)

report$estimates
report$metadata
```
