#' The Application User Interface
#'
#' @param request The Shiny request object parameter environmental state.
#' @return A Shiny UI object representing the dashboard structural layout.
#' @import shiny
#' @import shinydashboard
#' @export
app_ui <- function(request) {
  dashboardPage(
    skin = "blue",
    dashboardHeader(title = "BMTS Simulation"),
    dashboardSidebar(
      sidebarMenu(
        menuItem("Simulation Control", tabName = "sim_dash", icon = icon("ship")),
        menuItem("Security Audit Ledger", tabName = "audit_dash", icon = icon("shield-alt"))
      )
    ),
    dashboardBody(
      # Global CSS modification to ensure proper grid alignment and visual tracking
      tags$head(tags$style(HTML("
        .content-wrapper, .right-side { background-color: #1e222b; }
        .box { background-color: #242936; color: #ffffff; border-top-color: #3b4252; }
        .box-title { color: #ffffff !important; }
        .control-label { color: #b0c4de; }
        .table { color: #ffffff; }
      "))),

      tabItems(
        # --- TAB 1: OPERATIONAL WORKSPACE ---
        tabItem(tabName = "sim_dash",
                fluidRow(
                  # Global Configuration Panel Panel
                  box(
                    title = "Global System Configuration", width = 4, status = "primary", solidHeader = TRUE,
                    sliderInput("vessel_count", "Number of Fleet Vessels:", min = 2, max = 200, value = 5, step = 1),

                    hr(),
                    h5(strong("Control Station Base Coordinate (Home)")),
                    fluidRow(
                      column(6, numericInput("control_lat", "Latitude:", value = 40.7128, min = -90, max = 90, step = 0.0001)),
                      column(6, numericInput("control_lng", "Longitude:", value = -74.0060, min = -180, max = 180, step = 0.0001))
                    ),

                    hr(),
                    h5(strong("HAPS Security Enclave Center")),
                    fluidRow(
                      column(6, numericInput("haps_lat", "Latitude:", value = 35.0000, min = -90, max = 90, step = 0.0001)),
                      column(6, numericInput("haps_lng", "Longitude:", value = -72.0000, min = -180, max = 180, step = 0.0001))
                    ),
                    sliderInput("geofence_radius_km", "Geofence Shield Radius (KM):", min = 500, max = 5000, value = 3200, step = 50),

                    hr(),
                    h5(strong("Fleet Port Destinations Network Matrix")),
                    helpText("Format: Latitude, Longitude (One destination per line configuration group)"),
                    textAreaInput("custom_ports", "Cargo Destinations:",
                                  value = "25.7617, -80.1918\n44.6488, -63.5752\n32.0809, -81.0912",
                                  rows = 4),

                    hr(),
                    actionButton("start_sim", "Start Simulation", icon = icon("play"), class = "btn-success", style="width: 100%; height: 45px; font-weight: bold;")
                  ),

                  # Map Rendering Canvas Workspace
                  box(
                    title = "Live Range Tracking Map Workspace", width = 8, status = "info", solidHeader = TRUE,
                    leaflet::leafletOutput("maritime_map", height = "560px")
                  )
                ),

                # Real-Time Diagnostic Performance Panels Layout
                fluidRow(
                  valueBoxOutput("avg_latency", width = 4),
                  valueBoxOutput("crypto_overhead", width = 4),
                  valueBoxOutput("blockchain_size", width = 4)
                ),

                fluidRow(
                  box(
                    title = "Real-Time Intercept Threat Injector Panel", width = 4, status = "danger", solidHeader = TRUE,
                    uiOutput("vessel_target_selector"),
                    selectInput("active_attack", "Select Attack Vector:",
                                choices = c("None", "Modification", "Impersonation"), selected = "None")
                  ),
                  box(
                    title = "Control Station Security Event Intrusion Log", width = 8, status = "warning", solidHeader = TRUE,
                    tableOutput("security_log_table")
                  )
                )
        ),

        # --- TAB 2: DETAILED ANALYTICS CHARTING ---
        tabItem(tabName = "audit_dash",
                fluidRow(
                  box(title = "Network Communication Cost (Latency Delay)", width = 6, status = "info", solidHeader = TRUE, plotly::plotlyOutput("comm_cost_plot")),
                  box(title = "Cryptographic Resource Overhead Cost (Computation Profile)", width = 6, status = "info", solidHeader = TRUE, plotly::plotlyOutput("comp_cost_plot"))
                )
        )
      )
    )
  )
}
