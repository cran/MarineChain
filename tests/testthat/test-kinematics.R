test_that("Internal Haversine meter function calculates accurate metrics", {
  # Coordinates for London and Paris
  london <- c(51.5074, -0.1278)
  paris  <- c(48.8566, 2.3522)

  # Call the private function inside app_server.R using :::
  dist_meters <- MarineChain:::calculate_haversine_meters(london, paris)

  # Check if the result is roughly ~344,000 meters
  expect_true(dist_meters > 340000)
  expect_true(dist_meters < 350000)
})

test_that("Network engine distance function calculates accurate kilometer metrics", {
  # Coordinates for London and Paris
  lat1 <- 51.5074; lng1 <- -0.1278
  lat2 <- 48.8566; lng2 <- 2.3522

  # Call the private function inside engine_network.R using :::
  dist_km <- MarineChain:::calc_distance(lat1, lng1, lat2, lng2)

  # Check if the result is roughly ~344 kilometers
  expect_true(dist_km > 340)
  expect_true(dist_km < 350)
})
