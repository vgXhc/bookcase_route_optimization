library(shiny)
library(bslib)
library(leaflet)
library(sf)
library(httr2)
library(jsonlite)

# Madison, WI
MADISON <- c(lng = -89.4012, lat = 43.0731)

GH_URL <- "https://graphhopper.com/api/1/vrp"
MAX_LOCATIONS <- 499  # start location + bookcases

# --- Step 1: build the JSON body ---------------------------------------------
build_body <- function(bookcases, start, mode, return_to_start) {
  coords <- st_coordinates(bookcases)
  
  services <- lapply(seq_len(nrow(coords)), function(i) {
    list(
      id = paste0("bc_", i),
      address = list(
        location_id = "test",
        lon = unname(coords[i, "X"]),
        lat = unname(coords[i, "Y"])
      )
    )
  })
  
  body <- list(
    vehicles = list(list(
      vehicle_id = "my_vehicle",
      type_id = "my_mode",
      shifts = list(list(
        shift_id = "shift_1",
        return_to_depot = isTRUE(return_to_start),
        start_address = list(
          location_id = "route_start",
          lon = unname(start[["lng"]]),
          lat = unname(start[["lat"]])
        )
      ))
    )),
    vehicle_types = list(list(
      type_id = "my_mode",
      profile = switch(mode, walk = "foot", bike = "bike")
    )),
    services = services,
    configuration = list(routing = list(calc_points = FALSE))
  )
  
  toJSON(body, auto_unbox = TRUE, digits = NA)
}

# --- Step 2: send to GraphHopper ---------------------------------------------
call_graphhopper <- function(json_body) {
  key <- Sys.getenv("GRAPHHOPPER_API")
  if (!nzchar(key)) stop("Environment variable GRAPHHOPPER_API is not set.")
  
  request(GH_URL) |>
    req_url_query(key = key) |>
    req_body_raw(json_body, type = "application/json") |>
    req_timeout(120) |>
    req_error(body = function(resp) {
      # surface GraphHopper's own error message when available
      b <- tryCatch(resp_body_json(resp), error = function(e) NULL)
      if (!is.null(b$message)) b$message else NULL
    }) |>
    req_perform() |>
    resp_body_json()
}

# --- Step 3: parse response -> ordered waypoints (sf) ------------------------
parse_response <- function(resp) {
  routes <- resp$solution$routes
  if (length(routes) == 0) stop("GraphHopper returned no routes.")
  
  all_acts <- routes[[1]]$activities
  
  # start, bookcases, and (when return_to_depot is true) the final "end" stop
  acts <- Filter(function(a) a$type %in% c("start", "service", "end"), all_acts)
  
  # the end stop is simply the start location again, as the final point
  acts <- lapply(acts, function(a) {
    if (a$type == "end") a$address <- all_acts[[1]]$address
    a
  })
  
  lon <- vapply(acts, function(a) a$address$lon, numeric(1))
  lat <- vapply(acts, function(a) a$address$lat, numeric(1))
  
  n_unassigned <- length(resp$solution$unassigned$services)
  if (n_unassigned > 0) {
    warning(sprintf("%d bookcase(s) could not be assigned to the route.", n_unassigned))
  }
  
  # names are sequential numbers reflecting visit order (1 = start;
  # with return_to_start, the last waypoint is the start again)
  st_as_sf(
    data.frame(name = as.character(seq_along(lon)), lon = lon, lat = lat),
    coords = c("lon", "lat"), crs = 4326
  )
}

ui <- page_sidebar(
  title = "Route Builder",
  sidebar = sidebar(
    width = 320,
    position = "left",
    helpText("1. Upload a GeoJSON of bookcase locations (e.g. exported from Overpass Turbo).",
             "2. Click the map to set the start location."),
    fileInput(
      "bookcase_file", "Bookcase locations (GeoJSON)",
      accept = c(".geojson", ".json"),
      placeholder = "No file selected"
    ),
    radioButtons(
      "mode", "Mode",
      choices = c("Bike" = "bike", "Walk" = "walk"),
      selected = "bike"
    ),
    input_switch("return_to_start", "Return to start", value = FALSE),
    hr(),
    verbatimTextOutput("status", placeholder = TRUE),
    strong("Request body to be sent to GraphHopper"),
    verbatimTextOutput("body_preview", placeholder = TRUE) |>
      tagAppendAttributes(style = "max-height: 250px; overflow: auto; font-size: 0.75em;"),
    actionButton("send_request", "Send request to GraphHopper", class = "btn-primary w-100"),
    uiOutput("download_ui")
  ),
  leafletOutput("map", height = "calc(100vh - 100px)")
)

server <- function(input, output, session) {
  
  output$map <- renderLeaflet({
    leaflet() |>
      addTiles() |>
      setView(lng = MADISON[["lng"]], lat = MADISON[["lat"]], zoom = 13)
  })
  
  # --- bookcases: from uploaded GeoJSON --------------------------------------
  bookcases <- reactive({
    req(input$bookcase_file)
    
    x <- tryCatch(
      st_read(input$bookcase_file$datapath, quiet = TRUE),
      error = function(e) {
        showNotification(paste("Could not read file:", conditionMessage(e)),
                         type = "error")
        NULL
      }
    )
    req(x)
    
    x <- st_make_valid(x)
    x <- st_transform(x, 4326)
    
    # Overpass Turbo exports can include ways/relations (lines, polygons);
    # reduce everything to a single point per feature.
    is_pt <- st_geometry_type(x) %in% c("POINT")
    if (!all(is_pt)) {
      suppressWarnings({
        st_geometry(x)[!is_pt] <- st_point_on_surface(st_geometry(x)[!is_pt])
      })
    }
    x <- x[!st_is_empty(x), ]
    
    shiny::validate(shiny::need(nrow(x) > 0, "The file contains no usable locations."))
    x
  })
  
  # Draw bookcases on the map whenever a new file is loaded
  observeEvent(bookcases(), {
    bc <- bookcases()
    coords <- st_coordinates(bc)
    nm <- if ("name" %in% names(bc)) bc$name else NA_character_
    label <- ifelse(is.na(nm), "Bookcase", nm)
    
    leafletProxy("map") |>
      clearGroup("bookcases") |>
      addCircleMarkers(
        lng = coords[, "X"], lat = coords[, "Y"],
        group = "bookcases", radius = 6,
        color = "darkgreen", fillOpacity = 0.7,
        label = label
      ) |>
      fitBounds(
        lng1 = min(coords[, "X"]), lat1 = min(coords[, "Y"]),
        lng2 = max(coords[, "X"]), lat2 = max(coords[, "Y"])
      )
    
    if (nrow(bc) + 1 > MAX_LOCATIONS) {
      showNotification(
        sprintf("%d bookcases loaded; the limit is %d locations including the start.",
                nrow(bc), MAX_LOCATIONS),
        type = "warning", duration = NULL
      )
    }
  })
  
  # --- start_location: from map click ---------------------------------------
  start_location <- reactiveVal(NULL)
  
  observeEvent(input$map_click, {
    click <- input$map_click
    start_location(c(lng = click$lng, lat = click$lat))
    leafletProxy("map") |>
      clearGroup("start") |>
      addMarkers(lng = click$lng, lat = click$lat, group = "start",
                 label = "Start location")
  })
  
  output$status <- renderText({
    sl <- start_location()
    n <- if (is.null(input$bookcase_file)) "none loaded" else nrow(bookcases())
    paste0(
      "bookcases: ", n,
      "\nstart_location: ",
      if (is.null(sl)) "not set" else paste(round(sl, 5), collapse = ", ")
    )
  })
  
  # --- query body: preview once bookcases + start location exist --------------
  body_json <- reactive({
    req(input$bookcase_file, start_location())
    build_body(bookcases(), start_location(), input$mode, input$return_to_start)
  })
  
  output$body_preview <- renderText({
    if (is.null(input$bookcase_file) || is.null(start_location())) {
      return("Upload a GeoJSON and set a start location to preview the request body.")
    }
    prettify(body_json())
  })
  
  # --- send request -> parse -> store ordered waypoints ------------------------
  route_points <- reactiveVal(NULL)
  
  # any change to the request invalidates a previous result
  observeEvent(body_json(), route_points(NULL), ignoreInit = TRUE)
  
  observeEvent(input$send_request, {
    if (is.null(input$bookcase_file) || is.null(start_location())) {
      showNotification("Upload a GeoJSON and set a start location first.", type = "error")
      return()
    }
    
    n_loc <- nrow(bookcases()) + 1
    if (n_loc > MAX_LOCATIONS) {
      showNotification(
        sprintf("Too many locations (%d). Limit is %d including the start.",
                n_loc, MAX_LOCATIONS),
        type = "error"
      )
      return()
    }
    
    pts <- withProgress(message = "Optimizing route...", value = 0.5, {
      tryCatch({
        resp <- call_graphhopper(body_json())
        withCallingHandlers(
          parse_response(resp),
          warning = function(w) {
            showNotification(conditionMessage(w), type = "warning")
            invokeRestart("muffleWarning")
          }
        )
      }, error = function(e) {
        showNotification(paste("Route failed:", conditionMessage(e)), type = "error")
        NULL
      })
    })
    
    route_points(pts)
    if (!is.null(pts)) {
      showNotification(sprintf("Route received with %d waypoints.", nrow(pts)),
                       type = "message")
    }
  })
  
  # --- download: appears once a route has been received ------------------------
  output$download_ui <- renderUI({
    req(route_points())
    downloadButton("download", "Download result (GPX)", class = "btn-success w-100")
  })
  
  output$download <- downloadHandler(
    filename = function() {
      sprintf("%s_route_%s.gpx", input$mode, format(Sys.time(), "%Y%m%d_%H%M%S"))
    },
    content = function(file) {
      # one GPX route (<rte>) whose <rtept>s are the ordered stops
      pts <- route_points()
      route <- st_sf(
        geometry = st_sfc(st_linestring(st_coordinates(pts)[, c("X", "Y")]), crs = 4326)
      )
      st_write(route, file, driver = "GPX", layer = "routes",
               delete_dsn = TRUE, quiet = TRUE)
    }
  )
}

shinyApp(ui, server)