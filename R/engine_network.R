#' Calculate Geodetic Distance (Haversine Formula)
#' @param lat1,lng1 Latitude and Longitude of Node 1
#' @param lat2,lng2 Latitude and Longitude of Node 2
#' @return Distance in kilometers
calc_distance <- function(lat1, lng1, lat2, lng2) {
  # Convert degrees to radians
  deg2rad <- function(deg) return(deg * pi / 180)

  R <- 6371 # Earth's radius in km

  dlat <- deg2rad(lat2 - lat1)
  dlng <- deg2rad(lng2 - lng1)

  a <- sin(dlat/2)^2 + cos(deg2rad(lat1)) * cos(deg2rad(lat2)) * sin(dlng/2)^2
  c <- 2 * atan2(sqrt(a), sqrt(1-a))

  return(R * c)
}

#' Simulate Multi-Hop Maritime Network Routing
#'
#' @param vessel_coord Vector of c(lat, lng) for the vessel
#' @param cs_coord Vector of c(lat, lng) for the Control Station
#' @param haps_coord Vector of c(lat, lng) for the nearest HAPS platform
#' @param payload_size_kb Numeric size of the telemetry packet
#' @return A list detailing routing path, hop count, and transmission latency
#' @export
simulate_network_routing <- function(vessel_coord, cs_coord, haps_coord, payload_size_kb) {
  # Define maximum direct communication range for shore-based networks (e.g., 300 km)
  MAX_SHORE_RANGE_KM <- 300

  # Speed of wireless signals in atmosphere (~ speed of light, km/ms)
  SIGNAL_SPEED_KM_MS <- 299.792

  # Base channel bandwidth (Mbps converted to KB/ms for calculation)
  BANDWIDTH_KB_MS <- 1250 # ~10 Gbps marine link backhaul

  # 1. Check distance to Control Station
  direct_distance <- calc_distance(vessel_coord[1], vessel_coord[2], cs_coord[1], cs_coord[2])

  if (direct_distance <= MAX_SHORE_RANGE_KM) {
    # Direct Route
    routing_path <- "Sensor -> Vessel -> Control Station"
    hops <- 2
    total_dist <- direct_distance
  } else {
    # Out of range -> Route via HAPS Relay
    routing_path <- "Sensor -> Vessel -> HAPS Relay -> Control Station"
    hops <- 3
    dist_to_haps <- calc_distance(vessel_coord[1], vessel_coord[2], haps_coord[1], haps_coord[2])
    dist_haps_to_cs <- calc_distance(haps_coord[1], haps_coord[2], cs_coord[1], cs_coord[2])
    total_dist <- dist_to_haps + dist_haps_to_cs
  }

  # Latency = Propagation Delay + Transmission Delay
  propagation_delay <- total_dist / SIGNAL_SPEED_KM_MS
  transmission_delay <- (payload_size_kb / BANDWIDTH_KB_MS) * hops

  network_latency_ms <- propagation_delay + transmission_delay

  return(list(
    path = routing_path,
    total_distance_km = round(total_dist, 2),
    hops = hops,
    network_latency_ms = round(network_latency_ms, 4)
  ))
}
