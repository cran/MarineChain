#' The Application Server Logic
#'
#' @param input The Shiny input binding element list array mapping object.
#' @param output The Shiny output rendering layout UI element structure list.
#' @param session The active user environment session context container runtime.
#' @return No return value, called for application runtime side effects.
#' @importFrom stats runif
#' @importFrom utils tail
#' @import shiny
#' @import leaflet
#' @import plotly
#' @export
app_server <- function(input, output, session) {

  # Heartbeat update rate trigger (1.5 seconds cycle frame refresh window)
  sim_heartbeat <- reactiveTimer(1500)

  # Global Dynamic Engine Memory State Broker
  sim_state <- reactiveValues(
    active = FALSE,
    control_station = c(40.7128, -74.0060),
    haps_center = c(35.0000, -72.0000),
    geofence_radius = 3200000,
    ports = list(),
    vessels = NULL,
    vessel_ids = character(0),
    blockchain_count = 0,
    metrics_log = data.frame(
      Timestamp = character(0), Vessel = character(0), Path = character(0),
      CryptoTime_ms = numeric(0), NetLatency_ms = numeric(0), PayloadSize_kb = numeric(0),
      stringsAsFactors = FALSE
    ),
    security_log = data.frame(
      Timestamp = character(0), Vessel = character(0), Attack_Type = character(0),
      Status = character(0), stringsAsFactors = FALSE
    )
  )

  # Render Frozen Target Selector Dropdown (Prevents resetting during movement ticks)
  output$vessel_target_selector <- renderUI({
    req(sim_state$active)
    vessel_choices <- c("All Vessels", sim_state$vessel_ids)
    selectInput("target_vessel", "Select Attack Target Unit:", choices = vessel_choices, selected = "All Vessels")
  })

  # --- SIMULATION INITIALIZATION ENGINE TRIGGER ---
  observeEvent(input$start_sim, {
    sim_state$blockchain_count <- 0
    sim_state$metrics_log <- sim_state$metrics_log[0, ]
    sim_state$security_log <- sim_state$security_log[0, ]

    # Extract structural UI parameters to reactive state values
    sim_state$control_station <- c(input$control_lat, input$control_lng)
    sim_state$haps_center     <- c(input$haps_lat, input$haps_lng)
    sim_state$geofence_radius <- input$geofence_radius_km * 1000

    # --- DECOUPLED MATRIX PARSER ROUTINE ---
    raw_lines <- unlist(strsplit(input$custom_ports, "\n"))
    parsed_ports <- list(sim_state$control_station) # Base hub is always terminal 1

    for (line in raw_lines) {
      clean_line <- trimws(line)
      if (clean_line == "") next

      coords <- as.numeric(unlist(strsplit(clean_line, ",")))
      if (length(coords) == 2 && !any(is.na(coords))) {
        parsed_ports[[length(parsed_ports) + 1]] <- coords
      }
    }

    sim_state$ports <- parsed_ports
    v_count <- isolate(input$vessel_count)

    # Generate scatter positions matching the custom boundaries of the enclave
    lats <- runif(v_count, min = sim_state$haps_center[1] - 4, max = sim_state$haps_center[1] + 4)
    lngs <- runif(v_count, min = sim_state$haps_center[2] - 7, max = sim_state$haps_center[2] + 7)

    dest_indices <- sample(1:length(sim_state$ports), v_count, replace = TRUE)
    dest_lats <- sapply(dest_indices, function(idx) sim_state$ports[[idx]][1])
    dest_lngs <- sapply(dest_indices, function(idx) sim_state$ports[[idx]][2])

    sim_state$vessel_ids <- paste0("Vessel_", 1:v_count)

    sim_state$vessels <- data.frame(
      id = sim_state$vessel_ids,
      lat = lats,
      lng = lngs,
      dest_lat = dest_lats,
      dest_lng = dest_lngs,
      status = "EnRoute",
      stringsAsFactors = FALSE
    )
    sim_state$active <- TRUE
  })

  # --- CORE PROCESSING PIPELINE LOOP HEARTBEAT ---
  observe({
    sim_heartbeat()
    if (!isolate(sim_state$active)) return()

    current_vessels <- isolate(sim_state$vessels)
    current_attack  <- input$active_attack
    target_unit     <- input$target_vessel

    if (is.null(target_unit)) target_unit <- "All Vessels"
    if (is.null(current_attack)) current_attack <- "None"

    SPEED_FACTOR <- 0.45
    temp_rows <- list()
    sec_rows <- list()

    tryCatch({
      for (i in 1:nrow(current_vessels)) {
        v_id <- current_vessels$id[i]
        v_coord <- c(current_vessels$lat[i], current_vessels$lng[i])

        # Geofence boundary proximity metrics evaluation
        meters_from_haps <- calculate_haversine_meters(v_coord, sim_state$haps_center)
        is_outside_geofence <- meters_from_haps > sim_state$geofence_radius

        is_all_targeted <- identical(target_unit, "All Vessels")
        is_this_vessel_targeted <- identical(target_unit, v_id)
        is_attack_active <- !identical(current_attack, "None")
        is_cyber_attacked <- is_attack_active && (is_all_targeted || is_this_vessel_targeted)

        # --- LOCKDOWN ENGINE (RULE 3): CRITICAL ISOLATION PROFILES ---
        if (is_outside_geofence || is_cyber_attacked) {
          current_vessels$status[i] <- "Locked"

          log_status <- if (is_outside_geofence) "Compromised (Geofence Breach)" else "Compromised (Cyber Threat)"
          log_threat <- if (is_outside_geofence) "Boundary Breach" else current_attack

          sec_rows[[length(sec_rows) + 1]] <- data.frame(
            Timestamp = format(Sys.time(), "%H:%M:%S"), Vessel = as.character(v_id),
            Attack_Type = as.character(log_threat), Status = as.character(log_status),
            stringsAsFactors = FALSE
          )
          next # Drop transmission packet loops and lock position kinematics
        }

        # Clean recovery if previous vulnerabilities clear
        if (identical(current_vessels$status[i], "Locked") && !is_cyber_attacked && !is_outside_geofence) {
          current_vessels$status[i] <- "EnRoute"
        }

        # --- KINEMATICS ENGINE BLOCK ---
        d_lat <- current_vessels$dest_lat[i] - current_vessels$lat[i]
        d_lng <- current_vessels$dest_lng[i] - current_vessels$lng[i]
        distance_to_target <- sqrt(d_lat^2 + d_lng^2)

        if (distance_to_target > SPEED_FACTOR) {
          if (!identical(current_vessels$status[i], "Arrived")) {
            current_vessels$lat[i] <- current_vessels$lat[i] + (d_lat / distance_to_target) * SPEED_FACTOR
            current_vessels$lng[i] <- current_vessels$lng[i] + (d_lng / distance_to_target) * SPEED_FACTOR
            current_vessels$status[i] <- "EnRoute" # Maintain initial Orange
          }
        } else {
          current_vessels$lat[i] <- current_vessels$dest_lat[i]
          current_vessels$lng[i] <- current_vessels$dest_lng[i]
          current_vessels$status[i] = "Arrived" # Update to Green upon arrival
        }

        # Generate processing and cryptographic transmission metadata logs
        enc_step  <- simulate_crypto_ops(data_size_kb = 2.0, operation = "encrypt")
        sign_step <- simulate_crypto_ops(data_size_kb = enc_step$size_kb, operation = "sign")
        route     <- simulate_network_routing(v_coord, sim_state$control_station, sim_state$haps_center, sign_step$size_kb)
        ver_step  <- simulate_crypto_ops(data_size_kb = sign_step$size_kb, operation = "verify")

        temp_rows[[i]] <- data.frame(
          Timestamp = format(Sys.time(), "%H:%M:%S"), Vessel = as.character(v_id), Path = as.character(route$path),
          CryptoTime_ms = as.numeric(enc_step$time_ms + sign_step$time_ms + ver_step$time_ms),
          NetLatency_ms = as.numeric(route$network_latency_ms), PayloadSize_kb = as.numeric(sign_step$size_kb),
          stringsAsFactors = FALSE
        )
      }

      # Process temporary list logs into structural frames
      if (length(temp_rows) > 0) {
        valid_rows <- temp_rows[!sapply(temp_rows, is.null)]
        new_data <- if (length(valid_rows) > 0) do.call(rbind, valid_rows) else NULL
      } else {
        new_data <- NULL
      }

      # --- SYNC CORE PROCESSING MEMORY ENGINES ---
      isolate({
        sim_state$vessels <- current_vessels
        if (!is.null(new_data)) sim_state$metrics_log <- rbind(sim_state$metrics_log, new_data)

        if (length(sec_rows) > 0) {
          sim_state$security_log <- do.call(rbind, sec_rows)
        } else {
          sim_state$security_log <- data.frame(
            Timestamp = character(0), Vessel = character(0), Attack_Type = character(0),
            Status = character(0), stringsAsFactors = FALSE
          )
        }
        if(nrow(sim_state$metrics_log) > 120) sim_state$metrics_log <- tail(sim_state$metrics_log, 60)
        sim_state$blockchain_count <- sim_state$blockchain_count + 1
      })
    }, error = function(e) { message("Loop Error Check Intercept: ", e$message) })
  })

  # --- UI MAP RENDERING PIPELINE CONTROLLERS ---
  output$maritime_map <- renderLeaflet({
    leaflet() %>%
      addProviderTiles(providers$CartoDB.DarkMatter) %>%
      setView(lng = -65, lat = 35, zoom = 4)
  })

  observe({
    req(sim_state$active)
    proxy <- leafletProxy("maritime_map") %>%
      clearMarkers() %>%
      clearShapes() %>%
      # Add dynamic primary Control Center station marker link
      addMarkers(lng = sim_state$control_station[2], lat = sim_state$control_station[1], label = "Control Station Base") %>%
      # Plot the customized coverage ring boundary layer profile shape
      addCircles(lng = sim_state$haps_center[2], lat = sim_state$haps_center[1], radius = sim_state$geofence_radius,
                 color = "#007bff", weight = 2, fillOpacity = 0.03, label = "Authorized Security Enclave")

    # Iteratively map custom port matrix coordinates elements dynamically
    if (length(sim_state$ports) > 1) {
      for (i in 2:length(sim_state$ports)) {
        proxy <- proxy %>% addMarkers(lng = sim_state$ports[[i]][2], lat = sim_state$ports[[i]][1],
                                      label = paste("Custom Cargo Destination Node", i-1))
      }
    }
  })

  # # Vessel Overlay Movement Redraw Handler
  # observe({
  #   req(sim_state$active, sim_state$vessels)
  #   leafletProxy("maritime_map") %>%
  #     clearGroup("vessel_layer") %>%
  #     addCircleMarkers(
  #       data = sim_state$vessels, lng = ~lng, lat = ~lat, radius = 7,
  #       # Dynamic State Hex Color Mapping Protocol
  #       color = ~ifelse(status == "EnRoute", "#ff9f43", ifelse(status == "Arrived", "#28a745", "#dc3545")),
  #       fillColor = ~ifelse(status == "EnRoute", "#ff9f43", ifelse(status == "Arrived", "#28a745", "#dc3545")),
  #       fillOpacity = 0.9, group = "vessel_layer",
  #       label = ~paste0(id, " (Status: ", status, ")")
  #     )
  # })

  # --- OFFLINE-READY VESSEL OVERLAY MOVEMENT & LOCK ICON ENGINE ---
  observe({
    req(sim_state$active, sim_state$vessels)
    locked_vessels <- subset(sim_state$vessels, status == "Locked")
    active_vessels <- subset(sim_state$vessels, status != "Locked")
    proxy <- leafletProxy("maritime_map") %>% clearGroup("vessel_layer")
    # 1. Plot running fleet units as circle markers (Completely Offline)
    if (nrow(active_vessels) > 0) {
      proxy <- proxy %>% addCircleMarkers(
        data = active_vessels, lng = ~lng, lat = ~lat, radius = 7,
        color = ~ifelse(status == "EnRoute", "#ff9f43", "#28a745"),
        fillColor = ~ifelse(status == "EnRoute", "#ff9f43", "#28a745"),
        fillOpacity = 0.9, group = "vessel_layer",
        label = ~paste0(id, " (Status: ", status, ")")
      )
    }
    # 2. Overlay a physical lock icon marker on quarantined units (100% Portable & Offline)
    if (nrow(locked_vessels) > 0) {
      for (i in 1:nrow(locked_vessels)) {
        proxy <- proxy %>% addMarkers(
          lng = locked_vessels$lng[i],
          lat = locked_vessels$lat[i],
          group = "vessel_layer",
          label = paste0(locked_vessels$id[i], " (ISOLATED - SECURITY LOCKOUT ACTIVE)"),
          # Standardized SVG layout string using color names and alphanumeric paths to prevent browser rejection
          icon = leaflet::icons(
            iconUrl = paste0("data:image/svg+xml;utf8,",
                             "<svg xmlns='http://www.w3.org/2000/svg' width='32' height='32' viewBox='0 0 32 32'>",
                             "<circle cx='16' cy='16' r='14' fill='red' stroke='white' stroke-width='2'/>",
                             "<path d='M12 14v-3c0-2.2 1.8-4 4-4s4 1.8 4 4v3h1v10H11V14h1zm2 0h4v-3c0-1.1-.9-2-2-2s-2 .9-2 2v3z' fill='white'/>",
                             "</svg>"),
            iconWidth = 32, iconHeight = 32,
            iconAnchorX = 16, iconAnchorY = 16
          )
        )
      }
    }
  })

  # --- METRIC LOG HOOKS OUTPUT CODES ---
  output$security_log_table <- renderTable({
    if(nrow(sim_state$security_log) == 0) return(data.frame(Audit = "No active threats identified within the geofence perimeter."))
    return(sim_state$security_log)
  })

  # output$avg_latency <- renderValueBox({
  #   df <- sim_state$metrics_log
  #   val <- if(nrow(df) == 0) 0 else mean(df$NetLatency_ms + df$CryptoTime_ms)
  #   valueBox(paste0(round(val, 2), " ms"), "Total System End-to-End Latency", icon = icon("clock"), color = "info")
  # })
  #
  # output$crypto_overhead <- renderValueBox({
  #   df <- sim_state$metrics_log
  #   val <- if(nrow(df) == 0) 0 else mean(df$PayloadSize_kb)
  #   valueBox(paste0(round(val, 2), " KB"), "Average Transmission Exchange Size", icon = icon("database"), color = "warning")
  # })
  #
  # output$blockchain_size <- renderValueBox({
  #   valueBox(paste0(sim_state$blockchain_count, " Blocks"), "PoAH Ledger Ledger Height", icon = icon("cubes"), color = "success")
  # })

  output$avg_latency <- renderValueBox({
    df <- sim_state$metrics_log
    val <- if(nrow(df) == 0) 0 else mean(df$NetLatency_ms + df$CryptoTime_ms)
    # Changed color from "info" to "light-blue"
    valueBox(paste0(round(val, 2), " ms"), "Total System End-to-End Latency", icon = icon("clock"), color = "light-blue")
  })

  output$crypto_overhead <- renderValueBox({
    df <- sim_state$metrics_log
    val <- if(nrow(df) == 0) 0 else mean(df$PayloadSize_kb)
    # Changed color from "warning" to "orange"
    valueBox(paste0(round(val, 2), " KB"), "Average Transmission Exchange Size", icon = icon("database"), color = "orange")
  })

  output$blockchain_size <- renderValueBox({
    # Changed color from "success" to "green"
    valueBox(paste0(sim_state$blockchain_count, " Blocks"), "PoAH Ledger Height", icon = icon("cubes"), color = "green")
  })

  output$comm_cost_plot <- renderPlotly({
    req(nrow(sim_state$metrics_log) > 0)
    plot_ly(sim_state$metrics_log, x = ~Timestamp, y = ~NetLatency_ms, color = ~Vessel,
            colors = grDevices::rainbow(length(unique(sim_state$metrics_log$Vessel))), type = 'scatter', mode = 'lines+markers')
  })

  output$comp_cost_plot <- renderPlotly({
    req(nrow(sim_state$metrics_log) > 0)
    plot_ly(sim_state$metrics_log, x = ~Timestamp, y = ~CryptoTime_ms, color = ~Vessel,
            colors = grDevices::rainbow(length(unique(sim_state$metrics_log$Vessel))), type = 'bar') %>% layout(barmode = 'stack')
  })
}

# Haversine Distance Calculation Helper Engine (Calculates true distance over a sphere)
calculate_haversine_meters <- function(coord1, coord2) {
  R <- 6371000 # Radius of Earth in meters
  phi1 <- coord1[1] * pi / 180
  phi2 <- coord2[1] * pi / 180
  delta_phi <- (coord2[1] - coord1[1]) * pi / 180
  delta_lambda <- (coord2[2] - coord1[2]) * pi / 180

  a <- sin(delta_phi/2)^2 + cos(phi1) * cos(phi2) * sin(delta_lambda/2)^2
  c <- 2 * atan2(sqrt(a), sqrt(1-a))
  return(R * c)
}
