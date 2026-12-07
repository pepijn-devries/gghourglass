# Test if 'datetime' Object Potentially Uses Daylight Saving Time

Function to check if a datetime object potentially uses daylight saving
time. It is not the same as
[`lubridate::dst()`](https://lubridate.tidyverse.org/reference/dst.html),
which will determine if daylight saving time is set for the requested
date.

## Usage

``` r
uses_dst(x)
```

## Arguments

- x:

  A datetime object.

## Value

Returns a `logical` value indicating of the time zone used by the
datetime object potentially uses daylight saving time.

## See also

Other datetime-helpers:
[`get_hour()`](https://pepijn-devries.github.io/gghourglass/reference/get_hour.md),
[`lunar_phase_polygon()`](https://pepijn-devries.github.io/gghourglass/reference/lunar_phase_polygon.md)

## Author

Pepijn de Vries

## Examples

``` r
uses_dst(as.POSIXct("2020-03-29 02:00:00 CET", tz = "CET"))
#> [1] FALSE
uses_dst(as.POSIXct("2020-03-29 02:00:00 UTC", tz = "UTC"))
#> [1] FALSE
```
