test_that("mapColor clamps or drops values outside xlim", {
  pal = c("low", "mid", "high")
  x = c(-1, 0, 0.5, 1, 2)
  
  expect_equal(mapColor(x, xlim = c(0, 1), pal = pal, clip = FALSE),
               c("low", "low", "mid", "high", "high"))
  
  expect_equal(mapColor(x, xlim = c(0, 1), pal = pal, clip = TRUE),
               c(NA, "low", "mid", "high", NA))
})


test_that("distanceKM matches basic great-circle cases", {
  quarter.circumference = pi * 6.371e3 / 2
  
  expect_equal(distanceKM(0, 0, 0, 0), 0)
  expect_equal(distanceKM(0, 0, 90, 0), quarter.circumference, tolerance = 1e-6)
  expect_equal(distanceKM(-10, 20, 30, -40),
               distanceKM(30, -40, -10, 20),
               tolerance = 1e-8)
})


test_that("standardize.longitude and primeFactors return expected values", {
  expect_equal(standardize.longitude(c(-190, -180, -170, 170, 180, 190, 540)),
               c(170, -180, -170, 170, 180, -170, 180))
  
  expect_equal(SimpleMapper:::primeFactors(84), c(2, 2, 3, 7))
  expect_equal(SimpleMapper:::primeFactors(13), 13)
})


test_that("gridRefinement doubles grid density by interpolation", {
  z = matrix(1:9, nrow = 3, byrow = TRUE)
  refined = SimpleMapper:::gridRefinement(z = z)
  
  expect_equal(dim(refined$x), c(5, 5))
  expect_equal(dim(refined$y), c(5, 5))
  expect_equal(dim(refined$z), c(5, 5))
  
  expect_equal(refined$z[1,], c(1, 1.5, 2, 2.5, 3))
  expect_equal(refined$z[,1], c(1, 2.5, 4, 5.5, 7))
  expect_equal(refined$z[3,3], 5)
})


test_that("gridSubsample averages 2x2 blocks", {
  z = matrix(1:16, nrow = 4, byrow = TRUE)
  subsampled = SimpleMapper:::gridSubsample(z = z)
  
  expect_equal(dim(subsampled$z), c(2, 2))
  expect_equal(subsampled$z,
               matrix(c(3.5, 11.5,
                        5.5, 13.5),
                      nrow = 2))
})


test_that("calc.vertex expands grid corners around cell centers", {
  x = matrix(c(0, 0, 1, 1), nrow = 2)
  y = matrix(c(0, 1, 0, 1), nrow = 2)
  vertex = SimpleMapper:::calc.vertex(x, y)
  
  expect_equal(dim(vertex$x), c(3, 3))
  expect_equal(dim(vertex$y), c(3, 3))
  expect_equal(vertex$x[1,], c(-0.5, 0.5, 1.5))
  expect_equal(vertex$y[,1], c(-0.5, 0.5, 1.5))
})
