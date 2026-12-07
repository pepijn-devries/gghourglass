# Annotate ggplot With a Band Indicating Solar Events

Annotate a ggplot (currently only plots using
[`coord_hourglass()`](https://pepijn-devries.github.io/gghourglass/reference/coord_hourglass.md)
is supported) with a coloured band indicating solar events, such as
sunset and sunrise.

## Usage

``` r
AnnotateDaylight

annotate_daylight(
  longitude = 0,
  latitude = 60,
  sun_prop = c("sunrise", "sunset"),
  ...
)
```

## Arguments

- longitude, latitude:

  Geographical location that will be used to calculate sunlight times.

- sun_prop:

  A vector of two solar events that should be captured by the
  annotation. It will be shown as a coloured band between these two
  events. Default is `c("sunrise", "sunset")`, but could also be
  `c("dusk", "dawn")`. See
  [`suncalc::getSunlightTimes()`](https://rdrr.io/pkg/suncalc/man/getSunlightTimes.html)
  for all allowed solar events.

- ...:

  Passed to the list of layer parameters.

## Value

Returns a
[`ggplot2::layer()`](https://ggplot2.tidyverse.org/reference/layer.html)
which can be added to a
[`ggplot2::ggplot()`](https://ggplot2.tidyverse.org/reference/ggplot.html)

## See also

Other annotations:
[`AnnotateLunarphase`](https://pepijn-devries.github.io/gghourglass/reference/annotate_lunarphase.md),
[`annotate_periodstates()`](https://pepijn-devries.github.io/gghourglass/reference/annotate_periodstates.md)

## Author

Pepijn de Vries

## Examples

``` r
library(ggplot2)
data(bats)

monitoring <- attr(bats, "monitoring")

ggplot(subset(bats, format(RECDATETIME, "%Y") == "2018"),
       aes(x = RECDATETIME, col = SPECDESCSCI)) +
  annotate_daylight(monitoring$longitude[1], monitoring$latitude[1], c("sunset", "sunrise")) +
  annotate_daylight(monitoring$longitude[1], monitoring$latitude[1], c("dusk", "dawn")) +
  geom_hourglass()
```
