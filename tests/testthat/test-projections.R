test_that("projectionXY round-trips coordinates with a shifted center", {
  pts = data.frame(lon = c(-20, 0, 25),
                   lat = c(-10, 5, 30))
  
  xy = projectionXY(pts$lon, pts$lat, lon0 = 10, lat0 = 15)
  inv = projectionXY(xy$x, xy$y, lon0 = 10, lat0 = 15, inv = TRUE)
  
  expect_equal(inv$longitude, pts$lon, tolerance = 1e-8)
  expect_equal(inv$latitude, pts$lat, tolerance = 1e-8)
})


test_that("orthographic and stereographic round-trip non-central points", {
  pts = data.frame(lon = c(-20, 20),
                   lat = c(-10, 10))
  
  ortho = projectionOrthographic(pts$lon, pts$lat, lon0 = 0, lat0 = 0)
  ortho.inv = projectionOrthographic(ortho$x, ortho$y, lon0 = 0, lat0 = 0, inv = TRUE)
  
  stereo = projectionStereographic(pts$lon, pts$lat, lon0 = 0, lat0 = 0)
  stereo.inv = projectionStereographic(stereo$x, stereo$y, lon0 = 0, lat0 = 0, inv = TRUE)
  
  expect_equal(ortho.inv$longitude, pts$lon, tolerance = 1e-6)
  expect_equal(ortho.inv$latitude, pts$lat, tolerance = 1e-6)
  expect_equal(stereo.inv$longitude, pts$lon, tolerance = 1e-6)
  expect_equal(stereo.inv$latitude, pts$lat, tolerance = 1e-6)
})


test_that("projectionXY uses kilometers scaled from centered degrees", {
  xy = projectionXY(lon = c(-10, 10),
                    lat = c(0, 20),
                    lon0 = 10,
                    lat0 = 10)
  
  scale = 6.371e3 * pi / 180
  
  expect_equal(xy$x, c(-20, 0) * scale, tolerance = 1e-8)
  expect_equal(xy$y, c(-10, 10) * scale, tolerance = 1e-8)
})
