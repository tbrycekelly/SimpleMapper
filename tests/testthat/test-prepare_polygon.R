test_that("prepare_polygon leaves equal area polygons unchanged", {
  basemap = list(lon = 0,
                 lat = 0,
                 projection = projectionEqualarea)
  
  poly = SimpleMapper:::prepare_polygon(lon = c(-10, 10, 10, -10),
                                        lat = c(-5, -5, 5, 5),
                                        basemap = basemap)
  
  expect_length(poly, 1)
  expect_equal(poly[[1]]$longitude, c(-10, 10, 10, -10, -10))
  expect_equal(poly[[1]]$latitude, c(-5, -5, 5, 5, -5))
})


test_that("prepare_polygon clips orthographic polygons to the front hemisphere", {
  basemap = list(lon = 0,
                 lat = 0,
                 projection = projectionOrthographic)
  
  poly = SimpleMapper:::prepare_polygon(lon = c(80, 100, 100, 80),
                                        lat = c(-10, -10, 10, 10),
                                        basemap = basemap,
                                        n.arc = 8)
  
  expect_length(poly, 1)
  expect_true(nrow(poly[[1]]) > 5)
  
  lon = poly[[1]]$longitude * pi / 180
  lat = poly[[1]]$latitude * pi / 180
  visible = cos(lat) * cos(lon)
  
  expect_true(all(visible >= -1e-6))
  expect_true(any(abs(visible) < 1e-4))
  expect_equal(unname(as.numeric(poly[[1]][1,])),
               unname(as.numeric(poly[[1]][nrow(poly[[1]]),])))
})


test_that("prepare_polygon drops polygons entirely on the far side of the globe", {
  basemap = list(lon = 0,
                 lat = 0,
                 projection = projectionStereographic)
  
  poly = SimpleMapper:::prepare_polygon(lon = c(140, 160, 160, 140),
                                        lat = c(-10, -10, 10, 10),
                                        basemap = basemap)
  
  expect_length(poly, 0)
})


test_that("prepare_polygon splits seam-crossing polygons for mercator views", {
  basemap = list(lon = -90,
                 lat = 0,
                 projection = projectionMercator)
  
  poly = SimpleMapper:::prepare_polygon(lon = c(80, 100, 100, 80),
                                        lat = c(-10, -10, 10, 10),
                                        basemap = basemap)
  
  expect_length(poly, 2)
  
  ranges = lapply(poly,
                  function(x) {
                    range(x$longitude)
                  })
  left = ranges[[which.min(sapply(ranges, max))]]
  right = ranges[[which.max(sapply(ranges, max))]]
  
  expect_equal(left[1], -270)
  expect_true(left[2] <= -260 + 1e-8)
  expect_true(right[1] >= 80 - 1e-8)
  expect_equal(right[2], 90)
  
  for (i in 1:length(poly)) {
    expect_equal(unname(as.numeric(poly[[i]][1,])),
                 unname(as.numeric(poly[[i]][nrow(poly[[i]]),])))
    expect_true(all(poly[[i]]$longitude >= -270 - 1e-8))
    expect_true(all(poly[[i]]$longitude <= 90 + 1e-8))
  }
})
