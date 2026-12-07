test_that("Lunar polygon looks OK", {
  vdiffr::expect_doppelganger("basic moon phase", {
    disc_illum <- lunar_phase_polygon(
      lubridate::as_datetime("2025-04-01 UTC"), 5, 50)
    plot(NA, NA, xlim = c(-1,1), ylim = c(-1, 1), asp = 1,
         xlab = "x coord", ylab = "y coord")
    polygon(disc_illum$x, disc_illum$y)
  })
})

test_that("Lunar annotation looks OK", {
  Sys.setlocale("LC_ALL", "English.utf8")
  
  vdiffr::expect_doppelganger("annotate moon phase", {
    ggplot2::ggplot(data.frame(stamp = seq(
      lubridate::as_datetime("2025-04-01 UTC"),
      lubridate::as_datetime("2025-04-30 UTC"),
      length.out = 20),
      y = 0), ggplot2::aes(x = stamp, y = y)) +
      ggplot2::geom_point(col = NA, na.rm = TRUE) +
      annotate_lunarphase()
  })
})
