# Package index

## Core Hourglass Layers

Primary ggplot2 layers and coordinate systems for splitting continuous
datetimes into date and time-of-day axes.

- [`CoordHourglass`](https://pepijn-devries.github.io/gghourglass/reference/coord_hourglass.md)
  [`coord_hourglass()`](https://pepijn-devries.github.io/gghourglass/reference/coord_hourglass.md)
  : Hourglass Coordinates for a ggplot

- [`GeomHourglass`](https://pepijn-devries.github.io/gghourglass/reference/geom_hourglass.md)
  [`geom_hourglass()`](https://pepijn-devries.github.io/gghourglass/reference/geom_hourglass.md)
  : Add an 'hourglass' Layer to a ggplot

- [`StatHourglass`](https://pepijn-devries.github.io/gghourglass/reference/stat_hourglass.md)
  [`stat_hourglass()`](https://pepijn-devries.github.io/gghourglass/reference/stat_hourglass.md)
  :

  A 'ggplot2' `stat` Function to Wrangle Data for `geom_hourglass`.

## Plot Annotations

Add solar cycles, lunar phases, and active monitoring windows to your
hourglass plots.

- [`AnnotateDaylight`](https://pepijn-devries.github.io/gghourglass/reference/annotate_daylight.md)
  [`annotate_daylight()`](https://pepijn-devries.github.io/gghourglass/reference/annotate_daylight.md)
  : Annotate ggplot With a Band Indicating Solar Events
- [`AnnotateLunarphase`](https://pepijn-devries.github.io/gghourglass/reference/annotate_lunarphase.md)
  [`annotate_lunarphase()`](https://pepijn-devries.github.io/gghourglass/reference/annotate_lunarphase.md)
  : Annotate ggplot with lunar phases
- [`annotate_periodstates()`](https://pepijn-devries.github.io/gghourglass/reference/annotate_periodstates.md)
  : Annotate a Period in an 'hourglass' Plot

## Datetime & Geometry Helpers

Utility functions for extracting date/time components, checking daylight
saving time, and generating lunar polygons.

- [`get_hour()`](https://pepijn-devries.github.io/gghourglass/reference/get_hour.md)
  [`get_date()`](https://pepijn-devries.github.io/gghourglass/reference/get_hour.md)
  : Functions to Split 'datetime' into Date and Time of Day
- [`lunar_phase_polygon()`](https://pepijn-devries.github.io/gghourglass/reference/lunar_phase_polygon.md)
  : Get the Shape of the Illuminated Part of the Moon
- [`uses_dst()`](https://pepijn-devries.github.io/gghourglass/reference/uses_dst.md)
  : Test if 'datetime' Object Potentially Uses Daylight Saving Time

## Datasets & Package Info

- [`bats`](https://pepijn-devries.github.io/gghourglass/reference/bats.md)
  : Observations from a Bat Detector
- [`gghourglass`](https://pepijn-devries.github.io/gghourglass/reference/gghourglass-package.md)
  [`gghourglass-package`](https://pepijn-devries.github.io/gghourglass/reference/gghourglass-package.md)
  : gghourglass: Plot Records per Time of Day
