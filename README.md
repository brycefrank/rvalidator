rvalidator
================

`rvalidator` provides lightweight R helpers for the USDA Forest Service
FIADB API.

## Install

``` r
pak::pak("brycefrank/rvalidator")
```

## Examples

``` r
library(rvalidator)
```

### Built-in Parameter Dictionary Index

``` r
parameters()
#> # A tibble: 5 × 3
#>   parameter endpoint                         description                        
#>   <chr>     <chr>                            <chr>                              
#> 1 wc        /fullreport/parameters/wc        Evaluation group codes used to sel…
#> 2 snum      /fullreport/parameters/snum      Estimate attribute numbers and des…
#> 3 rselected /fullreport/parameters/rselected Valid row grouping definitions for…
#> 4 cselected /fullreport/parameters/cselected Valid column grouping definitions …
#> 5 pselected /fullreport/parameters/pselected Valid page grouping definitions fo…
```

### Documented Parameter Names

``` r
parameter_names()
#> [1] "wc"        "snum"      "rselected" "cselected" "pselected"
```

### Build A Fullreport URL

``` r
fullreport_url(
  list(
    snum = 2,
    wc = 102020,
    rselected = "County code and name",
    cselected = "Land Use - Major"
  )
)
#> [1] "https://apps.fs.usda.gov/fiadb-api/fullreport?snum=2&wc=102020&rselected=County%20code%20and%20name&cselected=Land%20Use%20-%20Major&outputFormat=NJSON"
```

### Request A Report (Live API)

``` r
report <- fullreport(
  list(
    snum = 2,
    wc = 102020,
    rselected = "County code and name",
    cselected = "Land Use - Major"
  )
)

head(report$totals)
#> # A tibble: 1 × 5
#>   ESTIMATE PLOT_COUNT     SE SE_PERCENT   VARIANCE
#>      <dbl>      <int>  <dbl>      <dbl>      <dbl>
#> 1  353435.        133 13680.       3.87 187131122.
names(report$subtotals)
#> [1] "GRP1" "GRP2"
if (length(report$subtotals) > 0) {
  head(report$subtotals[[1]])
}
#> # A tibble: 3 × 6
#>   ESTIMATE GRP1                       PLOT_COUNT     SE SE_PERCENT   VARIANCE
#>      <dbl> <chr>                           <int>  <dbl>      <dbl>      <dbl>
#> 1  105887. `10001 10001 DE Kent               43 15309.      14.5  234356145.
#> 2   60532. `10003 10003 DE New Castle         23 12542.      20.7  157304474.
#> 3  187016. `10005 10005 DE Sussex             67 18391.       9.83 338237093.
names(report$metadata)
#>  [1] "FIAorRPA"         "dataRetrieved"    "dbVersion"        "dbpath"          
#>  [5] "dbtype"           "endTime"          "estMeta"          "evalGrps"        
#>  [9] "grmRatioWarning"  "grpDesc"          "grpMeta"          "numEstDesc"      
#> [13] "numEvalPlotCount" "schema"           "spatialFilter"    "sql"             
#> [17] "sqlite"           "startTime"        "stateCd"          "strFilter"       
#> [21] "timer"            "warnings"
```
