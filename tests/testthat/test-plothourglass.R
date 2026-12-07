test_that("Hourglass plot looks OK", {
  vdiffr::expect_doppelganger("basic hourglass", {
    Sys.setlocale("LC_ALL", "English.utf8")
    
    data(bats)
    
    bats_sub <- subset(bats, format(RECDATETIME, "%Y") == "2018")
    
    lon <- attr(bats, "monitoring")$longitude[1]
    lat <- attr(bats, "monitoring")$latitude[1]
    
    ggplot2::ggplot(
      bats_sub, ggplot2::aes(x = RECDATETIME, col = SPECDESCSCI)) +
      annotate_daylight(lon, lat, c("sunset", "sunrise")) +
      annotate_daylight(lon, lat, c("dusk", "dawn")) +
      geom_hourglass() +
      ggplot2::labs(x = "Date", y = "Time of day", col = "Species")
  })
})

test_that("Period annotation looks OK", {
  
  skip_if(utils::packageVersion("ggplot2") <= "3.5.2",
          "Version of ggplot2 will affect this test")
  
  vdiffr::expect_doppelganger("monitoring periods", {
    Sys.setlocale("LC_ALL", "English.utf8")
    
    monitoring_periods <-
      attr(bats, "monitoring") |>
      dplyr::mutate(time_on  = lubridate::as_datetime(time_on),
                    time_off = lubridate::as_datetime(time_off))
    
    ggplot2::ggplot(bats, ggplot2::aes(x = RECDATETIME, col = SPECDESCSCI)) +
      
      ## Set background to transparent red to contrast with
      ## monitoring periods
      ggplot2::theme(panel.background =
                       ggplot2::element_rect(fill = "#FF000044")) +
      
      ## Annotate periods in which the detector was active with
      ## white rectangles
      annotate_periodstates(
        ggplot2::aes(
          x    = start,   xend = end,
          y    = time_on, yend = time_off),
        monitoring_periods,
        fill = "white") +
      
      ## plot observations
      geom_hourglass(hour_center = -6)
  })
})