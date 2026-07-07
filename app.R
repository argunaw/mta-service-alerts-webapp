###############################################################################
# NYC MTA SERVICE ALERTS SHINY APP
###############################################################################

library(shiny)
library(dplyr)
library(data.table)
library(sf)
library(leaflet)
library(DT)
library(qs2)
library(htmltools)
library(lwgeom)
library(leaflet.extras)
library(ggplot2)
library(scales)
library(plotly)
library(jsonlite)
library(stringr)
library(tidygeocoder)

# =========================
# 1. LOAD DATA
# =========================

# setwd("set_filepath_here")  # local only

# load flat data.tables directly — avoids sf geometry overhead at startup
# these are pre-computed during preprocessing with st_drop_geometry()
if (file.exists("data/alerts_lines_flat.qs2")) {
  alerts_lines_dt    <- qs2::qs_read("data/alerts_lines_flat.qs2",    nthreads = 1)
  alerts_stations_dt <- qs2::qs_read("data/alerts_stations_flat.qs2", nthreads = 1)
} else {
  # fallback: load sf versions and convert
  alerts_lines_dt    <- as.data.table(qs2::qs_read("data/alerts_lines.qs2",    nthreads = 1))
  alerts_stations_dt <- as.data.table(st_drop_geometry(
    qs2::qs_read("data/alerts_stations.qs2", nthreads = 1)))
}
route_geom      <- qs2::qs_read("data/routes.qs2",          nthreads = 1)
trip_counts     <- qs2::qs_read("data/trip_counts.qs2",     nthreads = 1)
anim_stop_times <- qs2::qs_read("data/anim_stop_times.qs2", nthreads = 1)
service_cal     <- qs2::qs_read("data/service_cal.qs2",     nthreads = 1)
gc()

# =========================
# 2. DATA PREP
# =========================
# all normalisation, dedup, column drops, key-setting and
# status_group join are now done in preprocessing — flat files
# are ready to use as-is

# always set keys — qs2 may not preserve data.table keys across save/load
setkey(alerts_lines_dt,    alert_date, route, severity)
setkey(alerts_stations_dt, alert_date, route)

trip_counts[, route_short_name := toupper(trimws(route_short_name))]

# route_geom: handle sfc or sf
if (inherits(route_geom, "sfc")) {
  route_geom <- st_sf(
    route_short_name = toupper(trimws(names(route_geom))),
    geometry = unname(route_geom)
  )
} else {
  route_geom$route_short_name <- toupper(trimws(as.character(route_geom$route_short_name)))
}
route_geom <- st_transform(route_geom, 4326)

# =========================
# 3. GEOMETRY LOOKUPS
# — built once at startup, never filtered as sf objects
# =========================

# named sfc vector: route -> geometry (for instant lookup by route name)
# st_geometry() returns an sfc; setNames gives each element a route name
# subsetting a named sfc with [names] returns a matching sfc — no list needed
route_geom_lookup <- st_geometry(route_geom)
names(route_geom_lookup) <- route_geom$route_short_name

# pre-compute offset geometries for all routes at all common offset values
# offset_line is expensive (2x st_transform per call) — cache results at startup
OFFSET_VALUES <- seq(-45, 45, by = 15)  # covers all possible offsets
# offset geometry cache — populated lazily on first use
# avoids startup memory spike from pre-computing all 175 geometries
offset_geom_cache <- list()
get_offset_geom <- function(r, off) {
  key <- paste0(r, "_", off)
  if (is.null(offset_geom_cache[[key]])) {
    geom <- route_geom_lookup[[r]]
    offset_geom_cache[[key]] <<- tryCatch(
      offset_line(geom, off, route = r),
      error = function(e) geom
    )
  }
  offset_geom_cache[[key]]
}

# free the full sf object
rm(route_geom)

# =========================
# 4. COLORS
# =========================

line_colors <- c(
  "1"="#EE352E","2"="#EE352E","3"="#EE352E",
  "4"="#00933C","5"="#00933C","6"="#00933C",
  "7"="#B933AD",
  "A"="#0039A6","C"="#0039A6","E"="#0039A6",
  "B"="#FF6319","D"="#FF6319","F"="#FF6319","M"="#FF6319",
  "G"="#6CBE45",
  "J"="#996633","Z"="#996633",
  "L"="#A7A9AC",
  "N"="#FCCC0A","Q"="#FCCC0A","R"="#FCCC0A","W"="#FCCC0A",
  "S"="#808183",
  "SIR"="#08179C"
)

severity_colors <- c(
  "1" = "#FFD166",
  "2" = "#F8961E",
  "3" = "#EF476F"
)

# route offset groups — routes that share significant track
# order within each group determines offset direction/rank
# offset applied dynamically only when multiple routes in the
# same group are active simultaneously in route_layer()
route_offset_groups <- list(
  
  # ── IRT 7th Ave / Broadway ──────────────────────────────────────────────────
  c("1", "2", "3"),          # 96 St to 72 St (Broadway)
  c("2", "3"),               # 72 St to 135 St (7th Ave trunk)
  # 2 and 3 split at 135 St: 3 continues to 148 St, 2 joins 5 at 149 St Bronx
  
  # ── IRT Lexington Ave ───────────────────────────────────────────────────────
  c("4", "5", "6"),          # 59 St to 125 St (Lexington Ave)
  c("4", "5"),               # 125 St to 138 St Grand Concourse
  c("4", "6"),               # Lexington local/express (various segments)
  c("5", "6"),               # Lexington (various segments)
  
  # ── IRT Eastern Pkwy / Lexington convergence ────────────────────────────────
  c("2", "4", "5"),          # 149 St Grand Concourse to Fulton St Manhattan
  # (2 and 5 join 4 at 149 St after coming from the Bronx)
  
  # ── IRT Eastern Pkwy trunk Brooklyn ────────────────────────────────────────
  c("2", "3", "4", "5"),     # Fulton St → Atlantic Av → Nevins St → Franklin Av
  c("2", "5"),               # Franklin Av south → Eastern Pkwy → Flatbush Av
  c("3", "4"),               # Franklin Av south → Crown Hts/Utica Av → New Lots
  
  # ── IRT Bronx (2 and 5 share track north of 149 St) ────────────────────────
  c("2", "5"),               # 149 St–Grand Concourse through Bronx to terminals
  
  # ── IND 8th Ave ─────────────────────────────────────────────────────────────
  c("A", "C", "E"),          # 42 St to W 4 St (8th Ave / Queens Blvd)
  c("A", "C"),               # W 4 St to Fulton St and uptown to 168 St
  c("C", "E"),               # 50 St to Queens (local)
  
  # ── IND 8th Ave / 6th Ave convergence ───────────────────────────────────────
  # South of 14 St the 8th Ave trunk turns southeast under Greenwich Ave and
  # runs directly above the 6th Ave Line's four tracks until they split again
  # at W 4 St (6th Ave continues to Houston St; 8th Ave continues on Church
  # St). All seven routes below are stacked here, not just adjacent pairs.
  c("A", "C", "E", "B", "D", "F", "M"),  # Sixth Ave (14 St to W 4 St)
  
  # ── IND Central Park West ───────────────────────────────────────────────────
  c("B", "C"),               # 59 St to 135 St (CPW)
  
  # ── IND 6th Ave ─────────────────────────────────────────────────────────────
  c("B", "D", "F", "M"),     # 47 St–Rockefeller Ctr to W 4 St (6th Ave)
  c("B", "D"),               # 6th Ave north of 47 St / CPW
  c("D", "F", "M"),          # 6th Ave south of W 4 St to DeKalb
  c("F", "M"),               # Queens Blvd / 6th Ave (various)
  c("E", "F", "M"),          # Queens Blvd (Forest Hills to Roosevelt Av)
  c("E", "M"),               # Queens Blvd local (Roosevelt Av to Jamaica)
  c("A", "D"),               # Central Park West (59 St-Columbus Circle to 145 St, express)
  
  # ── IND Culver / Brighton ───────────────────────────────────────────────────
  c("F", "G"),               # Smith-9 Sts to Church Av (Culver Line)
  c("B", "Q"),               # Brighton Line (Prospect Park to Brighton Beach)
  # removed: c("Q","R") "4th Ave / Brighton (DeKalb to 36 St)" — Q never runs on
  # 4th Ave; it continues onto the Brighton Line at Atlantic Av-Barclays Ctr,
  # a physically separate corridor (via Prospect Park) from R's 4th Ave route.
  # They meet only at the DeKalb Av/Atlantic Av interchange, not shared track.
  
  # ── BMT Jamaica / Myrtle ────────────────────────────────────────────────────
  c("J", "M"),               # Jamaica Ave / Myrtle Ave (shared trunk)
  c("J", "Z"),               # Jamaica (rush hour express)
  
  # ── BMT Broadway / 4th Ave ──────────────────────────────────────────────────
  # NOTE: W terminates at Whitehall St-South Ferry and never crosses into
  # Brooklyn under current service, so it's excluded from every Brooklyn-side
  # pairing below (it was previously and incorrectly included in several).
  c("N", "Q", "R", "W"),     # Broadway Manhattan (57 St to Canal St, express+local)
  c("N", "Q"),               # Broadway express + Manhattan Bridge (Canal St to DeKalb Av)
  c("R", "W"),               # Broadway local (Canal St to Whitehall St)
  c("D", "N", "R"),          # 4th Ave Brooklyn (Atlantic Av/DeKalb Av to 36 St, express+local)
  c("N", "R"),               # 4th Ave (36 St to 59 St, before N splits to Sea Beach)
  c("N", "W"),               # Astoria Line
  c("M", "R")                # Queens Blvd local (Queens Plaza to Forest Hills-71 Av)
  # removed: standalone c("D","N") and c("D","R") pairs — D splits off the
  # line south of 36 St onto the West End Line and never reaches Bay Ridge or
  # runs on the Sea Beach Line; its only real overlap with N and R is the
  # Atlantic Av/DeKalb Av-to-36 St segment, already covered by c("D","N","R")
  # above. R continues alone from 59 St to Bay Ridge-95 St with no other
  # route present, so no group entry is needed for that stretch.
)

# offset distance in metres — tune this to adjust visual separation
OFFSET_M <- 15

# manual axis overrides — a route's overall bounding box can disagree with
# its LOCAL orientation at the specific segment where it's grouped with
# other routes. E and F both stretch far out into Queens (Jamaica Center /
# Jamaica-179 St), which makes their full-route bounding box wider than it
# is tall — so the bbox heuristic in offset_line() picks north-south
# shifting for them, even at segments (8th/6th Ave in Manhattan, Queens
# Blvd local) that clearly run north-south and need an east-west shift to
# separate from the other routes there. Checked here before falling back
# to the per-route bounding-box guess.
# "x" = shift east-west, "y" = shift north-south
offset_axis_override <- c("E" = "x", "F" = "x")

# given a set of active routes, assign each route an offset rank.
# Uses union-find to merge active routes into connected components:
# any two active routes that co-occur in the same route_offset_groups
# entry are merged, transitively, so a route that bridges two otherwise
# separate groups (e.g. D, which appears in both the 7-way 8th/6th Ave
# convergence group and the D,N,R 4th Ave group) pulls both sides into
# one component instead of being re-centered independently by each.
# Every route within a resulting component gets one consistent,
# collision-free spread — this replaces an earlier "process groups
# largest-first, skip subsets already covered" approach, which handled
# a smaller group being fully swallowed by a bigger one but could not
# handle a bridging group that partially overlaps two different
# clusters without being a subset of either.
get_route_offsets <- function(active_routes) {
  offsets <- setNames(rep(0L, length(active_routes)), active_routes)
  if (length(active_routes) < 2) return(offsets)
  
  parent <- setNames(active_routes, active_routes)
  find <- function(x) {
    while (parent[[x]] != x) x <- parent[[x]]
    x
  }
  union <- function(a, b) {
    ra <- find(a); rb <- find(b)
    if (ra != rb) parent[[ra]] <<- rb
  }
  
  for (grp in route_offset_groups) {
    shared <- intersect(active_routes, grp)
    if (length(shared) < 2) next
    for (k in 2:length(shared)) union(shared[1], shared[k])
  }
  
  components <- split(active_routes, sapply(active_routes, find))
  
  for (comp in components) {
    if (length(comp) < 2) next
    n     <- length(comp)
    ranks <- seq(-(n-1)/2, (n-1)/2, length.out = n)
    # stable left-to-right order: by each route's first appearance
    # anywhere in route_offset_groups, so the arrangement doesn't
    # depend on whatever order active_routes happened to come in
    ordered <- comp[order(match(comp, unlist(route_offset_groups)))]
    for (k in seq_along(ordered)) {
      offsets[ordered[k]] <- ranks[k] * OFFSET_M
    }
  }
  
  offsets
}

# apply perpendicular offset by shifting all coordinates
# by offset_m metres in the east-west direction (perpendicular to
# NYC subway routes which run predominantly N-S or NE-SW).
# This is simpler and more robust than st_offset_curve on complex geometries.
# For routes running E-W (L, S, G crosstown), we shift N-S instead.
#
# route (optional) — checked against offset_axis_override first; only
# falls back to the bounding-box heuristic below if the route isn't
# listed there. Needed because a route's aggregate bbox shape can differ
# from its local orientation at the segment actually being offset.
#
# offset_m > 0 shifts east/north, < 0 shifts west/south
offset_line <- function(geom, offset_m, route = NULL) {
  if (offset_m == 0) return(geom)
  tryCatch({
    sfc_in   <- st_sfc(geom, crs = 4326)
    sfc_proj <- st_transform(sfc_in, 32618)  # to metres
    
    if (!is.null(route) && route %in% names(offset_axis_override)) {
      # manual override — skip the bounding-box guess entirely
      axis <- offset_axis_override[[route]]
      if (axis == "x") {
        shift_x <- offset_m
        shift_y <- 0
      } else {
        shift_x <- 0
        shift_y <- offset_m
      }
    } else {
      # get bounding box to determine dominant direction
      bb     <- st_bbox(sfc_proj)
      width  <- as.numeric(bb["xmax"] - bb["xmin"])   # E-W extent
      height <- as.numeric(bb["ymax"] - bb["ymin"])   # N-S extent
      
      # if route runs predominantly N-S (height > width), shift E-W
      # if route runs predominantly E-W (width > height), shift N-S
      if (height >= width) {
        # N-S route: offset east-west
        shift_x <- offset_m
        shift_y <- 0
      } else {
        # E-W route: offset north-south
        shift_x <- 0
        shift_y <- offset_m
      }
    }
    
    # apply translation to all coordinates
    coords_shifted <- sfc_proj + c(shift_x, shift_y)
    st_crs(coords_shifted) <- 32618
    
    # reproject back to WGS84
    st_geometry(st_transform(st_sf(geometry = coords_shifted), 4326))[[1]]
  }, error = function(e) geom)
}

year_palette <- c(
  "2020" = "#8ecae6",
  "2021" = "#219ebc",
  "2022" = "#023047",
  "2023" = "#ffb703",
  "2024" = "#fb8500",
  "2025" = "#d62828",
  "2026" = "#6a4c93"
)

# =========================
# 5. APP METADATA
# =========================

start_dte  <- format(min(alerts_lines_dt$alert_date, na.rm = TRUE), "%m/%d/%Y")
end_dte    <- format(max(alerts_lines_dt$alert_date, na.rm = TRUE), "%m/%d/%Y")
map_dtes   <- paste(start_dte, "-", end_dte)
all_routes <- sort(unique(alerts_lines_dt$route))
all_years  <- as.character(sort(unique(alerts_lines_dt$alert_year)))

# incident types — sourced from preprocessing taxonomy
# split pipe-separated values and get unique set across all events
all_incident_types <- if ("incident_type" %in% names(alerts_lines_dt)) {
  sort(unique(unlist(strsplit(
    alerts_lines_dt[incident_type != "unclassified", incident_type],
    " | ", fixed = TRUE
  ))))
} else character(0)

# Option A status groups — order matters for display
status_groups <- c(
  "Suspended",
  "Severe Delays",
  "Delays",
  "Reroute",
  "Service Change",
  "Notice"
)

# mapping from preprocessing status_group values to display labels
# (1:1 now that emojis are removed — kept for fallback safety)
status_group_map <- c(
  "Suspended"      = "Suspended",
  "Severe Delays"  = "Severe Delays",
  "Delays"         = "Delays",
  "Reroute"        = "Reroute",
  "Service Change" = "Service Change",
  "Notice"         = "Notice"
)

# =========================
# UI
# =========================

ui <- fluidPage(
  
  tags$head(
    tags$meta(name="viewport", content="width=device-width, initial-scale=1"),
    tags$script(HTML('
      $(document).on("keypress", "#map_search", function(e) {
        if (e.which == 13) { $("#map_search_go").click(); }
      });
    ')),
    tags$style(HTML("
    .dt-wrap { white-space: normal !important; word-wrap: break-word; }
    .stat-card {
      background: #f8f9fa;
      border-left: 4px solid #0039A6;
      border-radius: 4px;
      padding: 14px 16px;
      margin-bottom: 12px;
    }
    .stat-card.highlight { border-left-color: #EF476F; }
    .stat-card .stat-label {
      font-size: 11px;
      text-transform: uppercase;
      color: #888;
      letter-spacing: 0.05em;
      margin-bottom: 4px;
    }
    .stat-card .stat-value {
      font-size: 22px;
      font-weight: bold;
      color: #222;
      line-height: 1.2;
    }
    .stat-card .stat-sub {
      font-size: 12px;
      color: #555;
      margin-top: 4px;
    }
    /* year and trend line checkboxes: compact inline grid */
    #yoy_years .checkbox-inline,
    #trend_lines .checkbox-inline {
      margin-left: 0 !important;
      margin-right: 10px;
      min-width: 52px;
    }

/* ── MOBILE RESPONSIVE ─────────────────────────────────── */
    @media (max-width: 767px) {
      .col-sm-4, .col-sm-8 { width: 100% !important; float: none !important; }
      h1 { font-size: 22px !important; }
      h4 { font-size: 14px !important; }
      .stat-card { padding: 10px 12px; margin-bottom: 8px; }
      .stat-card .stat-value { font-size: 18px; }
      .well { padding: 10px; }
      #map      { height: 400px !important; }
      #anim_map { height: 350px !important; }
      .plotly   { width: 100% !important; }
      table.dataTable { font-size: 12px; }
      .nav-tabs > li > a { padding: 6px 8px; font-size: 12px; }
      #yoy_years .checkbox-inline,
      #trend_lines .checkbox-inline { min-width: 44px; margin-right: 6px; }
      #anim_play, #anim_pause, #anim_reset { margin-bottom: 4px; }
      .anim-clock { font-size: 22px; }
    }
    @media (max-width: 480px) {
      h1 { font-size: 18px !important; }
      .nav-tabs > li > a { font-size: 11px; padding: 5px 6px; }
      #map      { height: 320px !important; }
      #anim_map { height: 280px !important; }
    }
  "))),
  
  
  titlePanel(
    windowTitle = "NYC Subway Service Alerts Visualized",
    title = div(h1("NYC Subway Service Alerts"), h4(map_dtes))
  ),
  
  tabsetPanel(
    
    # ---- MAP TAB ----
    tabPanel(
      "Map",
      sidebarLayout(
        sidebarPanel(
          
          tags$div(
            style = "display:flex; gap:6px; margin-bottom:10px;",
            tags$div(
              style = "flex:1;",
              textInput("map_search", NULL,
                        placeholder = "Search address or place...",
                        width = "100%"
              )
            ),
            actionButton("map_search_go", "Go",
                         class = "btn-default btn-sm",
                         style = "margin-top:0; height:34px;"
            ),
            actionButton("map_search_clear", "✕",
                         class = "btn-default btn-sm",
                         style = "margin-top:0; height:34px; margin-left:4px;",
                         title = "Clear search marker"
            )
          ),
          
          dateRangeInput(
            "dates", "Date Range",
            start = max(alerts_lines_dt$alert_date, na.rm = TRUE) - 6L,
            end   = max(alerts_lines_dt$alert_date, na.rm = TRUE),
            min   = min(alerts_lines_dt$alert_date, na.rm = TRUE),
            max   = max(alerts_lines_dt$alert_date, na.rm = TRUE)
          ),
          
          actionButton("dates_go", "Apply Date Range",
                       class = "btn-primary btn-sm",
                       style = "width:100%; margin-bottom:4px;"
          ),
          
          checkboxInput("all_hours", "All hours", value = TRUE),
          
          conditionalPanel(
            condition = "!input.all_hours",
            sliderInput("hour_range", "Hour of day",
                        min = 0, max = 23, value = c(7, 19), step = 1)
          ),
          
          uiOutput("line_filter_ui"),
          
          conditionalPanel(
            condition = "typeof Shiny !== 'undefined'",
            uiOutput("incident_type_filter")
          ),
          
          # checkboxes with inline SVG line swatches — matches Leaflet stroke exactly
          tags$b("Event Type"),
          checkboxGroupInput(
            "map_status_groups", NULL,
            choiceNames = list(
              HTML("<span style='display:inline-flex;align-items:center;font-size:13px;'><svg width='44' height='14' style='vertical-align:middle;margin-right:6px;'><line x1='2' y1='7' x2='42' y2='7' stroke='#444' stroke-width='7'/></svg>Suspended</span>"),
              HTML("<span style='display:inline-flex;align-items:center;font-size:13px;'><svg width='44' height='14' style='vertical-align:middle;margin-right:6px;'><line x1='2' y1='7' x2='42' y2='7' stroke='#444' stroke-width='5'/></svg>Severe Delays</span>"),
              HTML("<span style='display:inline-flex;align-items:center;font-size:13px;'><svg width='44' height='14' style='vertical-align:middle;margin-right:6px;'><line x1='2' y1='7' x2='42' y2='7' stroke='#444' stroke-width='3'/></svg>Delays</span>"),
              HTML("<span style='display:inline-flex;align-items:center;font-size:13px;'><svg width='44' height='14' style='vertical-align:middle;margin-right:6px;'><line x1='2' y1='7' x2='42' y2='7' stroke='#444' stroke-width='4' stroke-dasharray='8,5'/></svg>Reroute</span>"),
              HTML("<span style='display:inline-flex;align-items:center;font-size:13px;'><svg width='44' height='14' style='vertical-align:middle;margin-right:6px;'><line x1='2' y1='7' x2='42' y2='7' stroke='#444' stroke-width='2' stroke-dasharray='4,4'/></svg>Service Change</span>"),
              HTML("<span style='display:inline-flex;align-items:center;font-size:13px;'><svg width='44' height='14' style='vertical-align:middle;margin-right:6px;'><line x1='2' y1='7' x2='42' y2='7' stroke='#444' stroke-width='1' stroke-dasharray='3,4'/></svg>Notice</span>")
            ),
            choiceValues = status_groups,
            selected     = status_groups,
            inline       = FALSE
          ),
          
          tags$hr(),
          uiOutput("filter_summary"),
          tags$hr(),
          
          tags$div(
            tags$b("Station markers:"),
            tags$br(),
            tags$span(style = "color:#CC0000; font-size:18px;", "●"),
            " / ",
            tags$span(style = "color:#FF6600; font-size:18px;", "●"),
            " Causal — origin of delay (red = severe/suspended, orange = delays)",
            tags$br(),
            tags$span(HTML('<svg width="13" height="13" viewBox="0 0 13 13" style="vertical-align:middle; margin-right:2px;"><circle cx="6.5" cy="6.5" r="5" fill="white" stroke="black" stroke-width="1.5"/></svg>')),
            " Affected segment station",
            tags$br(), tags$br(),
            tags$span(style = "color:#888; font-size:11px;",
                      "🔁 = ongoing event that started earlier.")
          ),
          
          helpText("Click subway lines and station markers for alert details."),
          
          
          tags$hr(),
          tags$hr(),
        ),
        mainPanel(
          leafletOutput("map", height = 750)
        )
      )
    ),
    
    # ---- TABLE TAB ----
    tabPanel(
      "Table",
      DTOutput("table")
    ),
    
    # ---- SUMMARY TAB ----
    tabPanel(
      "Summary",
      sidebarLayout(
        sidebarPanel(
          
          selectInput(
            "sum_line", "Subway Line",
            choices  = c("All Lines" = "ALL", all_routes),
            selected = "2",
            multiple = FALSE
          ),
          
          dateRangeInput(
            "sum_dates", "Date Range",
            start = min(alerts_lines_dt$alert_date, na.rm = TRUE),
            end   = max(alerts_lines_dt$alert_date, na.rm = TRUE),
            min   = min(alerts_lines_dt$alert_date, na.rm = TRUE),
            max   = max(alerts_lines_dt$alert_date, na.rm = TRUE)
          ),
          
          tags$hr(),
          tags$b("Problem Stations"),
          conditionalPanel(
            condition = "input.sum_line !== 'ALL'",
            radioButtons(
              "station_rank_line", NULL,
              choices  = c("Selected line only" = "line", "All lines" = "all"),
              selected = "line",
              inline   = TRUE
            )
          ),
          sliderInput(
            "station_top_n", "Top N stations",
            min = 5, max = 30, value = 10, step = 5
          ),
          radioButtons(
            "station_rank_metric", "Rank by",
            choices  = c("Delay count" = "count", "Weighted score" = "score"),
            selected = "count",
            inline   = TRUE
          ),
          
          tags$hr(),
          tags$hr(),
          radioButtons(
            "track_work_view", "Track Work View",
            choices  = c("Summary (3 groups)" = "summary",
                         "Detailed" = "detailed"),
            selected = "summary",
            inline   = TRUE
          ),
          radioButtons(
            "track_work_metric", "Track Work Measure",
            choices  = c("Unique events" = "events",
                         "Hours of disruption" = "hours"),
            selected = "events",
            inline   = TRUE
          ),
          tags$hr(),
          tags$p(
            style = "color:#888; font-size:11px;",
            tags$b("Weighted score:"), " each alert contributes 1 (Minor),
            2 (Moderate), or 3 (Severe) to the daily score. A score of 6
            could mean 6 minor alerts, 3 moderate, 2 severe, or any
            combination. There is no ceiling — higher is always worse.",
            tags$br(), tags$br(),
            tags$b("Trend:"), " compares the selected date range to an
            equally-sized window immediately before it.",
            tags$br(), tags$br(),
            tags$b("Percentile:"), " ranks this line against all other lines
            over the same period by total weighted score. 90th percentile
            means this line performed worse than 90% of lines.",
            tags$br(), tags$br(),
            tags$b("Note:"), " 7X, FX, and 6X alerts are combined with
            their base lines (7, F, 6)."
          )
        ),
        
        mainPanel(
          uiOutput("sum_headline"),
          tags$br(),
          fluidRow(
            column(4, uiOutput("sum_card_worst")),
            column(4, uiOutput("sum_card_avg")),
            column(4, uiOutput("sum_card_pct_clean"))
          ),
          tags$br(),
          fluidRow(
            column(4, uiOutput("sum_card_trend")),
            column(4, uiOutput("sum_card_percentile")),
            column(4)
          ),
          tags$br(),
          h4("All Lines — Ranked by Weighted Score"),
          tags$p(
            style = "color:#888; font-size:12px;",
            "Selected line highlighted. Same date range as above."
          ),
          plotlyOutput("sum_ranking_chart", height = "420px"),
          
          tags$hr(),
          uiOutput("station_rank_headline"),
          tags$br(),
          plotlyOutput("station_rank_chart", height = "350px"),
          tags$br(),
          DTOutput("station_rank_table"),
          
          tags$hr(),
          uiOutput("track_work_headline"),
          tags$br(),
          plotlyOutput("track_work_chart", height = "300px"),
          tags$br(),
          DTOutput("track_work_table")
        )
      )
    ),
    
    # ---- TRENDS TAB ----
    tabPanel(
      "Trends",
      sidebarLayout(
        sidebarPanel(
          
          tags$b("Subway Lines"),
          tags$div(
            style = "max-width: 280px;",
            checkboxGroupInput(
              "trend_lines", NULL,
              choices  = c("All Lines" = "ALL_LINES", all_routes),
              selected = "2",
              inline   = TRUE
            )
          ),
          
          dateRangeInput(
            "trend_dates", "Date Range (Over-Time Chart)",
            start = min(alerts_lines_dt$alert_date, na.rm = TRUE),
            end   = max(alerts_lines_dt$alert_date, na.rm = TRUE),
            min   = min(alerts_lines_dt$alert_date, na.rm = TRUE),
            max   = max(alerts_lines_dt$alert_date, na.rm = TRUE)
          ),
          
          radioButtons(
            "trend_agg", "Aggregation",
            choices  = c("Weekly" = "week", "Monthly" = "month"),
            selected = "week",
            inline   = TRUE
          ),
          
          tags$hr(),
          tags$b("Event Type"),
          checkboxGroupInput(
            "trend_status_groups", NULL,
            choices  = status_groups,
            selected = status_groups,
            inline   = FALSE
          ),
          
          tags$hr(),
          checkboxInput("show_rate",
                        "Show raw count (instead of rate per 100 trips)",
                        value = FALSE),
          tags$p(
            style = "color:#888; font-size:11px;",
            "Rate = delays per 100 scheduled trips (GTFS static snapshot).",
            tags$br(),
            "Pre-2022 rates are inflated due to COVID-era service reductions."
          ),
          
          tags$hr(),
          tags$b("Year-over-Year Route"),
          selectInput("yoy_line", NULL, choices = all_routes, selected = "2"),
          tags$br(),
          tags$b("Years to Show"),
          uiOutput("yoy_year_checkboxes"),
          tags$p(
            style = "color:#888; font-size:11px;",
            "Severity and rate toggles above apply here too."
          )
        ),
        
        mainPanel(
          h4("Delay Trend Over Time"),
          plotlyOutput("trend_plot", height = "350px"),
          tags$br(),
          h4("Year-over-Year (by Week)"),
          tags$p(
            style = "color:#888; font-size:12px;",
            "\u26a0\ufe0f 2020-2021 counts reflect COVID-era service disruptions and
             reduced ridership, not necessarily worse operations."
          ),
          plotlyOutput("yoy_plot", height = "350px")
        )
      )
    ),
    # ---- ANIMATE TAB ----
    tabPanel(
      "Animate",
      tags$head(
        tags$script(HTML('
(function() {
var animState = {
  trips:[], tStart:0, tEnd:0, tAlert:0, tCurrent:0,
  playing:false, timer:null, status:"normal",
  lineColors:{}, alertRoutes:[], markers:{}
};

function lerp(a,b,t){ return a+(b-a)*t; }

function interpPos(wpts, t) {
  if (!wpts || !wpts.length) return null;
  if (t <= wpts[0].t) return {lat:wpts[0].lat, lng:wpts[0].lng};
  var last = wpts[wpts.length-1];
  if (t >= last.t) return {lat:last.lat, lng:last.lng};
  for (var i=0; i<wpts.length-1; i++) {
    var a=wpts[i], b=wpts[i+1];
    if (t>=a.t && t<=b.t) {
      var f=(t-a.t)/(b.t-a.t);
      return {lat:lerp(a.lat,b.lat,f), lng:lerp(a.lng,b.lng,f)};
    }
  }
  return null;
}

function getMap() {
  // try every possible way htmlwidgets/leaflet stores the map instance
  var el = document.getElementById("anim_map");
  if (!el) return null;

  // method 1: direct property on output div
  if (el._leaflet_map) return el._leaflet_map;

  // method 2: on the inner leaflet-container div
  var containers = el.getElementsByClassName("leaflet-container");
  for (var i = 0; i < containers.length; i++) {
    if (containers[i]._leaflet_map) return containers[i]._leaflet_map;
  }

  // method 3: HTMLwidgets data store
  if (window.HTMLWidgets) {
    var widgets = window.HTMLWidgets.find("#anim_map");
    if (widgets && widgets.getMap) return widgets.getMap();
  }

  // method 4: scan all divs under anim_map for _leaflet_map
  var all = el.getElementsByTagName("div");
  for (var j = 0; j < all.length; j++) {
    if (all[j]._leaflet_map) return all[j]._leaflet_map;
  }

  return null;
}

function bulletIcon(label, color, ghost) {
  var bg=ghost?"#AAAAAA":color, op=ghost?"0.35":"1";
  return L.divIcon({
    className:"",
    html:"<div style=\'width:22px;height:22px;border-radius:50%;background:"+bg+
         ";color:white;display:flex;align-items:center;justify-content:center;"+
         "font-weight:500;font-size:11px;opacity:"+op+
         ";border:2px solid rgba(0,0,0,0.25);box-sizing:border-box;\'>"+label+"</div>",
    iconSize:[22,22], iconAnchor:[11,11]
  });
}

Shiny.addCustomMessageHandler("anim_init", function(p) {
  console.log("[ANIM] received", p.trips.length, "trips | line_colors:", p.line_colors, "routes:", p.alert_routes);
  // store payload — marker creation happens in initMarkers() once map is ready
  animState.pendingPayload = p;
  animState.trips=p.trips; animState.tStart=p.t_start;
  animState.tEnd=p.t_end; animState.tAlert=p.t_alert;
  animState.tCurrent=p.t_start; animState.status=p.alert_status;
  animState.lineColors=p.line_colors; animState.alertRoutes=p.alert_routes;
  animState.playing=false;
  if (animState.timer) { clearInterval(animState.timer); animState.timer=null; }
  Shiny.setInputValue("anim_time_secs", p.t_start, {priority:"event"});
  initMarkers();
});

function initMarkers() {
  var map = getMap();
  console.log("[ANIM] initMarkers — map:", map ? "FOUND" : "NULL");
  if (!map) {
    // map not ready yet — retry after 200ms
    setTimeout(initMarkers, 200);
    return;
  }
  var p = animState.pendingPayload;
  if (!p) return;
  // remove old markers
  Object.values(animState.markers).forEach(function(m){ map.removeLayer(m); });
  animState.markers = {};
  p.trips.forEach(function(trip) {
    var col = animState.lineColors[trip.route] || "#666";
    var pos = interpPos(trip.waypoints, p.t_start);
    if (!pos) return;
    var mk = L.marker([pos.lat, pos.lng], {
      icon: bulletIcon(trip.route, col, false),
      zIndexOffset: 1000
    }).addTo(map);
    // apply CSS transition to the marker element for smooth movement
    var el = mk.getElement();
    if (el) el.style.transition = "transform 90ms linear";
    animState.markers[trip.trip_id] = mk;
  });
  console.log("[ANIM]", Object.keys(animState.markers).length, "markers added to map");
}

Shiny.addCustomMessageHandler("anim_ctrl", function(msg) {
  if (msg.cmd==="play" && !animState.playing) {
    animState.playing=true;
    animState.timer=setInterval(function() {
      if (!animState.playing) return;
      // 60x speed: 50ms real = 3s simulated → smooth at 20fps
      animState.tCurrent+=3;
      if (animState.tCurrent>animState.tEnd) {
        animState.tCurrent=animState.tEnd;
        animState.playing=false;
        clearInterval(animState.timer);
      }
      var t=animState.tCurrent, past=t>=animState.tAlert, map=getMap();
      animState.trips.forEach(function(trip) {
        var mk=animState.markers[trip.trip_id];
        if (!mk||!map) return;
        var col=animState.lineColors[trip.route]||"#666";
        var tEff=t, ghost=false;
        if (past) {
          if (animState.status==="suspended"||animState.status==="suspended") {
            ghost=true; tEff=animState.tAlert;
          } else {
            // delayed trains move at 25% speed — clearly visible difference
            tEff=animState.tAlert+(t-animState.tAlert)*0.25;
          }
        }
        var pos=interpPos(trip.waypoints, tEff);
        if (pos) { mk.setLatLng([pos.lat,pos.lng]); mk.setIcon(bulletIcon(trip.route,col,ghost)); }
      });
      Shiny.setInputValue("anim_time_secs", animState.tCurrent, {priority:"event"});
    }, 50); // 50ms real = 3s simulated at 60x
  } else if (msg.cmd==="pause") {
    animState.playing=false;
    if (animState.timer){clearInterval(animState.timer);animState.timer=null;}
  } else if (msg.cmd==="reset") {
    animState.playing=false;
    if (animState.timer){clearInterval(animState.timer);animState.timer=null;}
    animState.tCurrent=animState.tStart;
    var map=getMap();
    animState.trips.forEach(function(trip) {
      var mk=animState.markers[trip.trip_id];
      if (!mk) return;
      var col=animState.lineColors[trip.route]||"#666";
      var pos=interpPos(trip.waypoints, animState.tStart);
      if (pos) {
        mk.setLatLng([pos.lat, pos.lng]);
        mk.setIcon(bulletIcon(trip.route, col, false));
        var el = mk.getElement();
        if (el) el.style.transition = "transform 45ms linear";
      }
    });
    Shiny.setInputValue("anim_time_secs", animState.tStart, {priority:"event"});
  }
});
})();
')),
        tags$style(HTML("
          .anim-clock {
            font-size: 28px; font-weight: 500;
            color: var(--color-text-primary);
            font-family: var(--font-mono);
            margin: 8px 0;
          }
          .anim-status {
            font-size: 13px; padding: 6px 10px;
            border-radius: 4px; display: inline-block;
            margin-bottom: 8px;
          }
          .anim-status.normal   { background:#e8f5e9; color:#2e7d32; }
          .anim-status.delayed  { background:#fff3e0; color:#e65100; }
          .anim-status.suspended{ background:#fce4ec; color:#c62828; }
          .bullet {
            display:inline-flex; align-items:center; justify-content:center;
            width:22px; height:22px; border-radius:50%;
            color:white; font-weight:500; font-size:12px;
            margin-right:4px;
          }
        "))
      ),
      sidebarLayout(
        sidebarPanel(
          tags$p(
            style = "font-size:14px; color:var(--color-text-secondary);",
            "I want to animate service on the"
          ),
          selectInput("anim_line", NULL,
                      choices  = all_routes,
                      selected = "2",
                      multiple = FALSE
          ),
          tags$p(
            style = "font-size:14px; color:var(--color-text-secondary);",
            "on"
          ),
          dateInput("anim_date", NULL,
                    value = max(alerts_lines_dt$alert_date, na.rm = TRUE),
                    min   = as.Date("2020-04-28"),
                    max   = max(alerts_lines_dt$alert_date, na.rm = TRUE)
          ),
          tags$p(
            style = "font-size:14px; color:var(--color-text-secondary);",
            "around"
          ),
          selectInput("anim_hour", NULL,
                      choices  = c("All Hours" = "ALL", setNames(0:23, sprintf("%02d:00", 0:23))),
                      selected = 10
          ),
          tags$hr(),
          uiOutput("anim_alert_picker"),
          tags$hr(),
          actionButton("anim_load",  "Load Animation",
                       class = "btn-primary", width = "100%"),
          tags$br(), tags$br(),
          tags$div(
            style = "display:flex; gap:8px;",
            actionButton("anim_play",  "▶ Play",  class = "btn-success"),
            actionButton("anim_pause", "⏸ Pause", class = "btn-warning"),
            actionButton("anim_reset", "↺ Reset",  class = "btn-default")
          ),
          tags$br(),
          uiOutput("anim_status_ui"),
          tags$div(class = "anim-clock", textOutput("anim_clock", inline = TRUE)),
          tags$hr(),
          tags$p(
            style = "color:#888; font-size:11px;",
            "Positions are based on scheduled timetables (GTFS static), ",
            "not actual real-time GPS. Ghost dots (grey) show where ",
            "suspended trains would have been."
          )
        ),
        mainPanel(
          leafletOutput("anim_map", height = 700),
          tags$div(
            id = "anim_legend",
            style = "margin-top:8px; font-size:12px; color:var(--color-text-secondary);",
            uiOutput("anim_legend_ui")
          ),
          uiOutput("anim_alert_text_full")
        )
      )
    ),
    # ---- ABOUT TAB ----
    tabPanel(
      "About",
      fluidRow(
        column(8, offset = 2,
               tags$div(
                 style = "padding: 30px 0; font-size: 15px; line-height: 1.7; color: #333;",
                 
                 tags$h2("MTA Service Alerts Web App: Methodology",
                         style = "font-size: 22px; font-weight: 600; margin-bottom: 20px; color: #111;"),
                 
                 tags$p("The MTA defines \"On Time Performance\" as \"the percentage of scheduled train trips
              arriving at the terminal locations within five minutes of their scheduled arrival time
              during a 24-hour period.\" Trips that are cancelled or skip a stop en-route are
              considered not on-time. (", tags$a("metrics.mta.info", href="https://metrics.mta.info/?home/",
                                                 target="_blank"), ")"),
                 
                 tags$p("One thing the very impressive MTA metrics website does not cover is service alerts.
              Average times across lines and end-to-end performance can smooth out the impacts of
              service issues, segments of the line that have these issues, and the stations most
              affected by service incidents. 90% on-time performance on a line, even at peak time,
              might look great on paper, but if thousands of people are impacted by a series of delays
              on a given day, it doesn't matter if most trains were on time. Customer perception and
              satisfaction is shaped by the frequency and severity of incidents."),
                 
                 tags$p("This led me to explore the service alerts dataset. This dataset presented several
              challenges:"),
                 
                 tags$ul(
                   tags$li(tags$b("Header and description columns:"),
                           " the header column contains the service alert text that makes up the bulk of
                the analysis. The description column contains additional information but is
                not always populated."),
                   tags$li(tags$b("Affected routes:"),
                           " the Affected column contains routes with a pipe delimiter that must be split to
                get to the line level. There is no column indicating which portions of the route
                are affected, and the field occasionally contains bus routes or invalid values
                that need to be cleaned."),
                   tags$li(tags$b("Status label inconsistency:"),
                           " as of June 2026, there are 289 distinct values for the status label column.
                Some contain pipe-delimited values and many appear to no longer be in use."),
                   tags$li(tags$b("2012-2020 historical data:"),
                           " this static dataset uses an older format with a distinct status_id. Updates
                (e.g. a train goes from stalled to resumed) have two rows with no timestamp or
                sequence number — sequence must be inferred from the alert text, and there is
                no way to determine how long an alert lasted. The Status Label field contains
                only 23 values that are neither pipe-delimited nor hyphenated and do not match
                the newer data well.")
                 ),
                 
                 tags$p("Because of the inconsistency in the status column, I included all service alerts
              in the NYC Subway System. Including only alerts marked \"delay\" ignores older
              terminology and alerts that would still indicate a train is delayed."),
                 
                 tags$h3("Station Extraction", style = "font-size: 17px; font-weight: 600;
              margin-top: 28px; margin-bottom: 10px;"),
                 
                 tags$p("I also wanted to identify which stations and route segments were affected by each
              alert. This proved to be the most challenging part of the project. I did text analysis
              based on the incident description, using text parsing to find station names around
              prepositions, but had to quickly expand into transit-specific language including:
              skipping stops, rerouting, bypassing, and directional terms like \"bound\"."),
                 
                 tags$p("Since the text is unstructured, a simple join on station names fails. To properly
              extract station names from alert text, I created a token-based approach to fuzzy match
              a list of words associated with station names (street, parkway, etc.) and check for
              overlap with the GTFS stop file. This allows for a true station match."),
                 
                 tags$h3("Severity", style = "font-size: 17px; font-weight: 600;
              margin-top: 28px; margin-bottom: 10px;"),
                 
                 tags$p("I created a severity weight (1-3) based on the intensity of the disruption:"),
                 tags$ul(
                   tags$li(tags$b("Severe (3):"), " suspended, part-suspended, severe delays"),
                   tags$li(tags$b("Moderate (2):"), " reroute, delays, stops-skipped, express-to-local"),
                   tags$li(tags$b("Mild (1):"), " all other values")
                 ),
                 
                 tags$p("Service alert duration is based on whether subsequent updates show the conclusion
              of the problem. This is only available for data from 2020 onwards, as the older dataset
              does not include timestamps for updates."),
                 
                 tags$h3("Summary & Trends", style = "font-size: 17px; font-weight: 600;
              margin-top: 28px; margin-bottom: 10px;"),
                 
                 tags$p("The Summary tab aggregates delays, weighted severity, and ranks stations by the
              number of times they appear in alerts. It allows comparison with prior time periods and
              drill-down into the nature of disruptions, grouped based on the most common words in
              the description and header columns."),
                 
                 tags$p("The Trends tab shows delays over time by line with a year-over-year view,
              including broader alert groupings based on alert text and severity."),
                 
                 tags$h3("Animation", style = "font-size: 17px; font-weight: 600;
              margin-top: 28px; margin-bottom: 10px;"),
                 
                 tags$p("The Animate tab allows users to see service alert slowdowns and cancellations
              overlaid on live train movements. Train positions are interpolated from GTFS trip
              waypoints based on the 2022 schedule, route, and stop data. Given the service
              reductions during COVID and the complexity of accounting for them, earlier GTFS
              snapshots were not incorporated."),
                 
                 tags$hr(style = "margin-top: 32px;"),
                 tags$p(style = "color: #888; font-size: 13px; margin-bottom: 4px;",
                        tags$b("Data Sources:")
                 ),
                 tags$ul(style = "color: #888; font-size: 13px;",
                         tags$li(
                           "April 2020 - Present: ",
                           tags$a("MTA Service Alerts Beginning April 2020",
                                  href = "https://data.ny.gov/Transportation/MTA-Service-Alerts-Beginning-April-2020/7kct-peq7/data_preview",
                                  target = "_blank")
                         ),
                         tags$li(
                           "October 2012 - March 2020: ",
                           tags$a("MTA Service Alerts 2012-2020",
                                  href = "https://data.ny.gov/Transportation/MTA-Service-Alerts-2012-2020/3h5b-5ktz/data_preview",
                                  target = "_blank")
                         ),
                         tags$li(
                           "GTFS: ",
                           tags$a("MTA Developer Resources",
                                  href = "https://www.mta.info/developers",
                                  target = "_blank")
                         )
                 )
               )
        )
      )
    ),
    
    
    
  )
)

# =========================
# SERVER
# =========================

# null-coalescing operator — returns rhs if lhs is NULL
`%||%` <- function(a, b) if (!is.null(a)) a else b

# generate distinguishable shades for routes sharing the same base color
# returns a named vector of colors, one per route
assign_route_shades <- function(routes, line_colors) {
  colors <- line_colors[routes]
  colors[is.na(colors)] <- "#546E7A"
  names(colors) <- routes
  
  # find groups of routes sharing the same color
  color_groups <- split(routes, colors)
  
  result <- colors
  for (grp_routes in color_groups) {
    if (length(grp_routes) < 2) next
    base_hex <- colors[grp_routes[1]]
    
    # parse base color
    r <- strtoi(substr(base_hex, 2, 3), 16L)
    g <- strtoi(substr(base_hex, 4, 5), 16L)
    b <- strtoi(substr(base_hex, 6, 7), 16L)
    
    n <- length(grp_routes)
    for (k in seq_len(n)) {
      # spread: darken first half, lighten second half
      # so 2 routes: one darker, one lighter
      # 3 routes: darker, original, lighter
      frac <- (k - 1) / max(n - 1, 1)  # 0 to 1
      shift <- (frac - 0.5) * 160       # -80 to +80 lightness shift
      
      r2 <- max(0L, min(255L, as.integer(r + shift)))
      g2 <- max(0L, min(255L, as.integer(g + shift)))
      b2 <- max(0L, min(255L, as.integer(b + shift)))
      
      result[grp_routes[k]] <- sprintf("#%02X%02X%02X", r2, g2, b2)
    }
  }
  result
}

# lighten a hex color by mixing with white at a given ratio
# ratio=0 = original color, ratio=1 = pure white
lighten_color <- function(hex, ratio = 0.6) {
  hex <- gsub("#", "", hex)
  r   <- strtoi(substr(hex, 1, 2), 16L)
  g   <- strtoi(substr(hex, 3, 4), 16L)
  b   <- strtoi(substr(hex, 5, 6), 16L)
  r2  <- as.integer(r + (255 - r) * ratio)
  g2  <- as.integer(g + (255 - g) * ratio)
  b2  <- as.integer(b + (255 - b) * ratio)
  sprintf("#%02X%02X%02X", r2, g2, b2)
}

# format numbers with comma thousands separator
fmt_n <- function(x) formatC(as.numeric(x), format = "f", digits = 0, big.mark = ",")
fmt_1 <- function(x) formatC(as.numeric(x), format = "f", digits = 1, big.mark = ",")

server <- function(input, output, session) {
  # shared reactive value for map-to-summary navigation
  selected_map_line <- reactiveVal(NULL)
  
  
  # -------------------------------------------------
  # DEBOUNCED DATE INPUTS
  # fires 400ms after user stops clicking, prevents
  # thrashing on every calendar interaction
  # -------------------------------------------------
  
  # dates_d fires only when Go button is clicked — no debounce needed
  dates_d <- eventReactive(input$dates_go, {
    input$dates
  }, ignoreNULL = FALSE)
  trend_dates_d <- debounce(reactive(input$trend_dates), 800)
  
  # -------------------------------------------------
  # SHARED: severity levels from trend checkboxes
  # -------------------------------------------------
  
  # selected raw group names for trend filtering
  selected_trend_groups <- reactive({
    grps <- input$trend_status_groups
    if (is.null(grps) || length(grps) == 0) return(character(0))
    names(status_group_map)[status_group_map %in% grps]
  })
  
  # render year checkboxes dynamically so they reflect the actual data
  output$yoy_year_checkboxes <- renderUI({
    # inline = TRUE renders years horizontally — wrap naturally into a grid
    # add CSS to constrain width so they wrap into ~3 columns
    tags$div(
      style = "max-width: 280px;",
      checkboxGroupInput(
        "yoy_years", NULL,
        choices  = all_years,
        selected = intersect(all_years, c("2024", "2025", "2026")),
        inline   = TRUE
      )
    )
  })
  
  # =========================
  # WARMUP
  # =========================
  # pre-trigger heavy reactives on session start so first filter change is fast
  session$onFlushed(function() {
    isolate({
      tryCatch(route_layer(),          error = function(e) NULL)
      tryCatch(filtered_stations(),    error = function(e) NULL)
      tryCatch(map_date_counts(),      error = function(e) NULL)
    })
  }, once = TRUE)
  
  # =========================
  # MAP TAB
  # =========================
  
  # counts for filter labels — date range always applied
  # line filter applied to incident type counts (but not to line counts)
  map_date_counts <- reactive({
    req(dates_d())
    alerts_lines_dt[
      alert_date >= dates_d()[1] &
        alert_date <= dates_d()[2]
    ]
  })
  
  map_date_counts_filtered <- reactive({
    df <- map_date_counts()
    if (!is.null(input$line) && length(input$line) > 0) {
      df <- df[route %in% input$line]
    }
    df
  })
  
  # line filter with counts
  output$line_filter_ui <- renderUI({
    df      <- map_date_counts()
    id_col  <- if ("event_id" %in% names(df)) "event_id" else "alert_id"
    counts  <- df[, .(n = uniqueN(get(id_col))), by = route][order(route)]
    choices <- setNames(
      counts$route,
      paste0(counts$route, " — ",
             formatC(counts$n, format="f", digits=0, big.mark=","), " alerts")
    )
    selectInput("line", "Subway Line",
                choices  = choices,
                selected = NULL,
                multiple = TRUE
    )
  })
  
  # incident type filter with counts
  output$incident_type_filter <- renderUI({
    if (length(all_incident_types) == 0) return(NULL)
    df     <- map_date_counts_filtered()
    id_col <- if ("event_id" %in% names(df)) "event_id" else "alert_id"
    if (!"incident_type" %in% names(df)) {
      return(selectInput("incident_type", "Incident Type",
                         choices = c("All", all_incident_types), selected = "All", multiple = TRUE))
    }
    # expand pipe-separated incident types — use lapply to avoid length mismatch
    df_sub <- df[incident_type != "unclassified" & !is.na(incident_type)]
    if (nrow(df_sub) == 0) {
      return(selectInput("incident_type", "Incident Type",
                         choices = c("All", all_incident_types), selected = "All", multiple = TRUE))
    }
    id_vec  <- df_sub[[id_col]]
    inc_vec <- df_sub$incident_type
    df_exp  <- rbindlist(lapply(seq_along(inc_vec), function(i) {
      types <- trimws(strsplit(inc_vec[i], " | ", fixed = TRUE)[[1]])
      data.table(incident = types, id = id_vec[i])
    }))
    counts <- df_exp[, .(n = uniqueN(id)), by = incident][order(incident)]
    choices_named <- setNames(
      counts$incident,
      paste0(counts$incident, " — ",
             formatC(counts$n, format="f", digits=0, big.mark=","), " alerts")
    )
    selectInput("incident_type", "Incident Type",
                choices  = c("All" = "All", choices_named),
                selected = "All",
                multiple = TRUE
    )
  })
  
  # fast data.table filter — no geometry involved
  filtered_alerts <- reactive({
    df <- alerts_lines_dt[
      alert_date >= dates_d()[1] &
        alert_date <= dates_d()[2]
    ]
    if (!isTRUE(input$all_hours)) {
      df <- df[alert_hour >= input$hour_range[1] & alert_hour <= input$hour_range[2]]
    }
    if (!is.null(input$line) && length(input$line) > 0) {
      df <- df[route %in% input$line]
    }
    # filter by status_group if column exists (new data model)
    if (!is.null(input$map_status_groups) && length(input$map_status_groups) > 0) {
      if ("status_group" %in% names(df)) {
        raw_groups <- names(status_group_map)[status_group_map %in% input$map_status_groups]
        df <- df[status_group %in% raw_groups]
      }
    }
    # filter by incident_type — pipe-separated field, use grepl for partial match
    if ("incident_type" %in% names(df) &&
        !is.null(input$incident_type) &&
        length(input$incident_type) > 0 &&
        !("All" %in% input$incident_type)) {
      pattern <- paste(input$incident_type, collapse = "|")
      df <- df[grepl(pattern, incident_type, fixed = FALSE)]
    }
    df
  })
  
  output$filter_summary <- renderUI({
    df <- filtered_alerts()
    # use event_id if available (new data model), else alert_id
    id_col  <- if ("event_id" %in% names(df)) "event_id" else "alert_id"
    n_events <- uniqueN(df[[id_col]])
    n_routes <- uniqueN(df$route)
    tags$p(
      style = "color:#555; font-size:13px;",
      sprintf("Showing %s event%s across %s route%s",
              fmt_n(n_events), if (n_events == 1) "" else "s",
              fmt_n(n_routes), if (n_routes == 1) "" else "s")
    )
  })
  
  # ---- route layer ----
  # geometry attached here using named-list lookup —
  # only the matched routes (~25 max) ever become sf
  
  make_route_bullet <- function(route) {
    color <- line_colors[route]
    color[is.na(color)] <- "#666666"
    paste0(
      "<span style='display:inline-block;width:22px;height:22px;",
      "border-radius:50%;background:", color, ";color:white;",
      "text-align:center;line-height:22px;font-weight:bold;",
      "font-size:12px;margin-right:4px;'>", route, "</span>"
    )
  }
  
  route_layer <- reactive({
    df <- filtered_alerts()
    if (nrow(df) == 0) return(NULL)
    
    id_col_l <- if ("event_id" %in% names(df)) "event_id" else "alert_id"
    df <- unique(df, by = c(id_col_l, "route", "text"))
    
    # include status_label and duration if available
    has_status   <- "status_label"   %in% names(df)
    has_duration <- "duration_mins"  %in% names(df)
    has_group    <- "status_group"   %in% names(df)
    
    # priority order for worst status_group — used to pick one group per route
    sg_priority <- c(
      "Suspended"      = 6L,
      "Severe Delays"  = 5L,
      "Reroute"        = 4L,
      "Delays"         = 3L,
      "Service Change" = 2L,
      "Notice"         = 1L
    )
    
    route_summary <- df[
      , .(
        severity     = max(severity),
        # worst status_group wins — prevents "Delays, Severe Delays" string
        # that breaks case_when matching in line weight logic
        status_group = if (has_group) {
          grps  <- na.omit(unique(status_group))
          prios <- sg_priority[grps]
          prios <- prios[!is.na(prios)]
          if (length(prios) == 0) NA_character_
          else names(prios)[which.max(prios)]
        } else NA_character_,
        # status_label: all unique labels for popup display
        status_label = if (has_status) clean_status_label(
          paste(na.omit(status_label), collapse = "|")
        ) else NA_character_,
        duration_mins = if (has_duration) round(mean(duration_mins, na.rm = TRUE), 0) else NA_real_,
        incident_type = if ("incident_type" %in% names(df))
          paste(unique(na.omit(incident_type[incident_type != "unclassified"])), collapse = " | ")
        else NA_character_,
        text = ""  # populated on-demand when route is clicked
      ),
      by = route
    ]
    
    # add date range shown in popup header
    date_range_str <- paste0(
      format(min(df$alert_date), "%b %d"), " – ",
      format(max(df$alert_date), "%b %d, %Y")
    )
    
    
    # --- geometry lookup: named list, no sf filtering ---
    # filter summary to routes that exist in the geometry lookup
    valid_routes <- intersect(route_summary$route, names(route_geom_lookup))
    if (length(valid_routes) == 0) return(NULL)
    
    summary_sub <- route_summary[route %in% valid_routes]
    
    # subset sfc by route name — returns a matching sfc in the same order
    geom_sfc <- route_geom_lookup[summary_sub$route]
    geom_df  <- st_sf(summary_sub, geometry = geom_sfc, crs = 4326)
    
    # line_color is always the route color — never overridden by severity
    geom_df$line_color  <- unname(line_colors[geom_df$route])
    geom_df$line_color[is.na(geom_df$line_color)] <- "#666666"
    
    # apply perpendicular offsets for co-running routes
    active_routes   <- geom_df$route
    route_offsets   <- get_route_offsets(active_routes)
    geom_df$geometry <- st_sfc(lapply(seq_len(nrow(geom_df)), function(i) {
      r   <- geom_df$route[i]
      off <- route_offsets[r]
      key <- paste0(r, "_", off)
      get_offset_geom(r, off)
    }), crs = 4326)
    # falling back to severity-only for old data model
    has_sg <- "status_group" %in% names(geom_df)
    
    if (has_sg) {
      geom_df$line_weight <- dplyr::case_when(
        geom_df$status_group == "Suspended"     ~ 7,
        geom_df$status_group == "Severe Delays" ~ 6,
        geom_df$status_group == "Reroute"       ~ 5,
        geom_df$status_group == "Delays"        ~ 4,
        geom_df$status_group == "Service Change"~ 3,
        TRUE                                     ~ 2   # Notice
      )
      geom_df$line_dash <- dplyr::case_when(
        geom_df$status_group == "Reroute"                          ~ "8, 6",
        geom_df$status_group %in% c("Service Change", "Notice")    ~ "3, 5",
        TRUE                                                        ~ "none"
      )
    } else {
      # old data model: severity only
      geom_df$line_weight <- dplyr::case_when(
        geom_df$severity == 3 ~ 7,
        geom_df$severity == 2 ~ 5,
        TRUE                  ~ 3
      )
      geom_df$line_dash <- rep("none", nrow(geom_df))
    }
    
    geom_df
  })
  
  # ---- station layer ----
  # pure data.table filtering; coordinates passed directly to Leaflet
  # st_as_sf is never called inside a reactive
  
  filtered_stations <- reactive({
    pts <- alerts_stations_dt[
      alert_date >= dates_d()[1] &
        alert_date <= dates_d()[2]
    ]
    if (!isTRUE(input$all_hours)) {
      pts <- pts[alert_hour >= input$hour_range[1] & alert_hour <= input$hour_range[2]]
    }
    if (!is.null(input$line) && length(input$line) > 0) {
      pts <- pts[route %in% input$line]
    }
    # mirror status_group filter from map sidebar
    if (!is.null(input$map_status_groups) && length(input$map_status_groups) > 0) {
      if ("status_group" %in% names(pts)) {
        raw_groups <- names(status_group_map)[status_group_map %in% input$map_status_groups]
        pts <- pts[status_group %in% raw_groups]
      }
    }
    if (nrow(pts) == 0) return(NULL)
    
    # causal wins over non-causal; higher severity wins otherwise
    pts <- pts[order(-is_causal, -severity)]
    pts <- pts[!duplicated(paste(stop_id, route))]
    
    # causal dots: colored by severity, larger
    # affected segment dots: always gray, smaller
    pts[, sev_color      := ifelse(is_causal,
                                   severity_colors[as.character(severity)],
                                   "#FFFFFF")]
    pts[, marker_color   := ifelse(is_causal, "#CC0000", "#000000")]
    pts[, marker_radius  := ifelse(is_causal, 7L, 4L)]
    pts[, marker_weight  := ifelse(is_causal, 2L, 2L)]
    pts[, marker_opacity := ifelse(is_causal, 0.95, 0.9)]
    pts[, popup_type     := ifelse(is_causal,
                                   "<br><b>Type:</b> \u26a0\ufe0f Delay origin",
                                   "<br><b>Type:</b> Affected segment")]
    
    pts[!is.na(stop_lon) & !is.na(stop_lat)]
    # returns plain data.table — coordinates used directly by Leaflet
  })
  
  # =========================
  # BASE MAP
  # =========================
  
  output$map <- renderLeaflet({
    # draw all route base geometries once — never redrawn on filter change
    # simplify geometries for faster initial render
    all_routes_sf <- st_sf(
      route    = names(route_geom_lookup),
      geometry = st_sfc(lapply(names(route_geom_lookup), function(r) route_geom_lookup[[r]]),
                        crs = 4326)
    )
    # simplify for browser rendering performance
    all_routes_sf <- st_simplify(all_routes_sf, dTolerance = 0.0002, preserveTopology = TRUE)
    all_routes_sf$color <- unname(line_colors[all_routes_sf$route])
    all_routes_sf$color[is.na(all_routes_sf$color)] <- "#666666"
    
    leaflet() %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      setView(lng = -73.94, lat = 40.73, zoom = 11) %>%
      addPolylines(
        data      = all_routes_sf,
        color     = ~color,
        weight    = 1.5,
        opacity   = 0.3,
        group     = "BaseRoutes",
        layerId   = ~paste0("base_", route),
        options   = pathOptions(interactive = FALSE)
      ) %>%
      addLayersControl(overlayGroups = c("BaseRoutes", "Routes", "Stations"))
  })
  
  # =========================
  # MAP OBSERVERS
  # separate observers + clearGroup means changing severity only
  # redraws markers, not route lines (and vice versa)
  # =========================
  
  # collapse pipe/comma-separated status labels into clean deduplicated string
  clean_status_label <- function(labels) {
    # split on both | and , then deduplicate and rejoin with ", "
    parts <- unlist(str_split(labels, "[|,]"))
    parts <- str_squish(parts)
    parts <- parts[nzchar(parts)]
    parts <- unique(parts)
    paste(parts, collapse = ", ")
  }
  
  make_popup <- function(d) {
    has_status   <- "status_label"  %in% names(d)
    has_duration <- "duration_mins" %in% names(d)
    paste0(
      "<div style='max-height:250px;overflow-y:auto;width:280px;font-size:13px;'>",
      "<b>Station:</b> ", d$stop_name,
      "<br><b>Route:</b> ", d$route,
      "<br><span style='color:#888;font-size:11px;'>",
      format(d$alert_date, "%b %d, %Y"), " · ",
      sprintf("%02d:00", d$alert_hour), "</span>",
      d$popup_type,
      if (has_status)   paste0("<br><b>Event type:</b> ", clean_status_label(d$status_label)) else "",
      if (has_duration) paste0("<br><b>Duration:</b> ",   round(d$duration_mins, 0), " min") else "",
      ifelse("incident_type" %in% names(d),
             ifelse(!is.na(d$incident_type) & d$incident_type != "unclassified",
                    paste0("<br><b>Incident:</b> ", d$incident_type), ""), ""),
      "<br><br><b>Alert:</b><br>", d$text, "</div>"
    )
  }
  
  # explicit trigger reactive — only the inputs that should cause a map redraw
  # using observeEvent prevents the blink caused by plain observe() re-running
  # on unrelated session state changes
  map_trigger_raw <- reactive({
    list(
      dates_d(),
      input$all_hours,
      input$hour_range,
      input$line,
      input$map_status_groups
    )
  })
  map_trigger <- debounce(map_trigger_raw, 300)
  
  
  # address search — geocode and pan map
  observeEvent(input$map_search_go, {
    query <- trimws(input$map_search %||% "")
    if (nchar(query) == 0) return()
    # append NYC context if not already present — improves Nominatim accuracy
    query_full <- if (!grepl("new york|nyc|brooklyn|manhattan|queens|bronx|staten island",
                             tolower(query))) {
      paste0(query, ", New York City")
    } else query
    result <- tryCatch({
      tidygeocoder::geo(query_full, method = "osm", quiet = TRUE)
    }, error = function(e) NULL)
    if (is.null(result) || nrow(result) == 0 || is.na(result$lat[1])) {
      showNotification("Address not found. Try a more specific search.", type = "warning")
      return()
    }
    leafletProxy("map") %>%
      setView(lng = result$long[1], lat = result$lat[1], zoom = 15) %>%
      addMarkers(lng = result$long[1], lat = result$lat[1],
                 popup = query, layerId = "search_marker")
  })
  
  # also trigger on Enter key in search box
  observeEvent(input$map_search_clear, {
    leafletProxy("map") %>% removeMarker("search_marker")
    updateTextInput(session, "map_search", value = "")
  })
  
  observeEvent(input$map_search, {
    # Shiny fires this on every keystroke — only act on Enter
    # handled via JS below; this is a fallback
  }, ignoreInit = TRUE)
  
  # build route popup on demand when a route line is clicked
  observeEvent(input$map_shape_click, {
    click <- input$map_shape_click
    if (is.null(click) || is.null(click$id)) return()
    if (!startsWith(click$id, "route_")) return()
    
    r  <- sub("^route_", "", click$id)
    df <- filtered_alerts()
    if (is.null(df) || nrow(df) == 0) return()
    
    route_df <- df[route == r]
    if (nrow(route_df) == 0) return()
    
    has_status   <- "status_label"  %in% names(route_df)
    has_duration <- "duration_mins" %in% names(route_df)
    has_group    <- "status_group"  %in% names(route_df)
    
    sg_priority <- c(Suspended=6L,"Severe Delays"=5L,Reroute=4L,
                     Delays=3L,"Service Change"=2L,Notice=1L)
    
    # build popup text on demand
    idx <- which(nzchar(route_df$text) & !is.na(route_df$text))
    alert_text <- if (length(idx) == 0) "" else {
      entries <- unique(paste0(
        "<span style='color:#888;font-size:11px;'>",
        format(route_df$alert_date[idx], "%b %d, %Y"), " · ",
        sprintf("%02d:00", route_df$alert_hour[idx]),
        "</span><br>", route_df$text[idx]
      ))
      paste(entries, collapse = "<hr>")
    }
    
    worst_group <- if (has_group) {
      grps  <- na.omit(unique(route_df$status_group))
      prios <- sg_priority[grps]; prios <- prios[!is.na(prios)]
      if (length(prios) == 0) NA_character_ else names(prios)[which.max(prios)]
    } else NA_character_
    
    status_lbl <- if (has_status) clean_status_label(
      paste(na.omit(route_df$status_label), collapse="|")) else NA_character_
    avg_dur <- if (has_duration) round(mean(route_df$duration_mins, na.rm=TRUE), 0) else NA_real_
    inc_type <- if ("incident_type" %in% names(route_df))
      paste(unique(na.omit(route_df$incident_type[route_df$incident_type != "unclassified"])), collapse=" | ")
    else NA_character_
    
    date_range_str <- paste0(
      format(min(route_df$alert_date), "%b %d"), " – ",
      format(max(route_df$alert_date), "%b %d, %Y")
    )
    
    popup_html <- paste0(
      "<div style='max-height:350px;overflow-y:auto;width:280px;font-size:13px;'>",
      "<b>Route:</b> ", make_route_bullet(r),
      "<br><span style='color:#888;font-size:11px;'>", date_range_str, "</span>",
      if (!is.na(worst_group)) paste0("<br><b>Type:</b> ", worst_group) else "",
      if (!is.na(avg_dur))     paste0("<br><b>Avg duration:</b> ", avg_dur, " min") else "",
      if (!is.na(inc_type))    paste0("<br><b>Incident:</b> ", inc_type) else "",
      if (nzchar(alert_text))  paste0("<br><br>", alert_text) else "",
      "</div>"
    )
    
    leafletProxy("map") %>%
      addPopups(
        lng     = click$lng,
        lat     = click$lat,
        popup   = popup_html,
        layerId = "route_popup"
      )
  }, ignoreNULL = TRUE)
  
  # when user clicks "View Summary" in a route popup
  observeEvent(input$map_line_click, {
    line <- input$map_line_click
    if (is.null(line) || !line %in% all_routes) return()
    # update the Summary tab line selector
    updateSelectInput(session, "sum_line", selected = line)
    # switch to Summary tab (tab index 3, 0-based)
    updateTabsetPanel(session, inputId = "main_tabs",
                      selected = "Summary"
    )
  })
  
  observeEvent(map_trigger(), {
    routes <- isolate(route_layer())
    pts    <- isolate(filtered_stations())
    proxy <- leafletProxy("map") %>%
      clearGroup("Routes") %>%
      clearGroup("Stations")
    # ---- affected route lines only — base routes already drawn ----
    # only send the subset of routes with alerts (typically 5-15 of 25)
    if (!is.null(routes) && nrow(routes) > 0) {
      proxy <- proxy %>% addPolylines(
        data      = routes,
        color     = ~line_color,
        weight    = ~line_weight,
        opacity   = 0.9,
        dashArray = ~line_dash,
        layerId   = ~paste0("route_", route),
        group     = "Routes"
      )
    }
    
    # ---- station markers ----
    if (!is.null(pts) && nrow(pts) > 0) {
      affected <- pts[!pts$is_causal]
      causal   <- pts[pts$is_causal]
      
      if (nrow(affected) > 0) {
        proxy <- proxy %>% addCircleMarkers(
          lng         = affected$stop_lon,
          lat         = affected$stop_lat,
          radius      = affected$marker_radius,
          color       = affected$marker_color,
          weight      = affected$marker_weight,
          fillColor   = affected$sev_color,
          fillOpacity = affected$marker_opacity,
          popup       = make_popup(affected),
          group       = "Stations"
        )
      }
      
      if (nrow(causal) > 0) {
        proxy %>% addCircleMarkers(
          lng         = causal$stop_lon,
          lat         = causal$stop_lat,
          radius      = causal$marker_radius,
          color       = causal$marker_color,
          weight      = causal$marker_weight,
          fillColor   = causal$sev_color,
          fillOpacity = causal$marker_opacity,
          popup       = make_popup(causal),
          group       = "Stations"
        )
      }
    }  # end if (!is.null(pts))
  })  # end observe
  
  # =========================
  # TABLE
  # =========================
  
  output$table <- renderDT({
    df <- filtered_alerts()
    id_col_t <- if ("event_id" %in% names(df)) "event_id" else "alert_id"
    df <- unique(df, by = c(id_col_t, "route"))
    
    # select available columns
    cols <- c("alert_date", "alert_hour", "route", "status_group",
              "incident_type", "duration_mins", "text")
    cols <- cols[cols %in% names(df)]
    dt   <- df[, ..cols]
    
    name_map <- c(
      alert_date    = "Date",
      alert_hour    = "Hour",
      route         = "Line",
      status_group  = "Type",
      incident_type = "Incident",
      duration_mins = "Duration (min)",
      text          = "Description"
    )
    setnames(dt,
             old = names(name_map)[names(name_map) %in% names(dt)],
             new = name_map[names(name_map) %in% names(dt)]
    )
    
    # truncate incident_type for display
    if ("Incident" %in% names(dt)) {
      dt[, Incident := fifelse(
        nchar(Incident) > 40,
        paste0(substr(Incident, 1, 40), "…"),
        Incident
      )]
    }
    
    datatable(
      dt,
      rownames = FALSE,
      filter   = "top",
      options  = list(
        pageLength = 15,
        scrollX    = TRUE,
        dom        = "lftip",
        columnDefs = list(
          list(width = "9%",  targets = 0),
          list(width = "4%",  targets = 1),
          list(width = "4%",  targets = 2),
          list(className = "dt-wrap", targets = which(names(dt) == "Description") - 1L)
        )
      )
    )
  })
  
  # =========================
  # TRENDS TAB
  # =========================
  
  trend_base <- reactive({
    grps <- selected_trend_groups()
    if (length(grps) == 0) return(NULL)
    if ("status_group" %in% names(alerts_lines_dt)) {
      alerts_lines_dt[status_group %in% grps]
    } else {
      alerts_lines_dt  # fallback: old data model without status_group
    }
  })
  
  trend_data <- reactive({
    base <- trend_base()
    if (is.null(base)) return(NULL)
    
    sel_routes <- input$trend_lines
    use_all    <- !is.null(sel_routes) && "ALL_LINES" %in% sel_routes
    routes     <- if (use_all) all_routes else sel_routes
    if (is.null(routes) || length(routes) == 0) return(NULL)
    
    df <- base[
      route %in% routes &
        alert_date >= trend_dates_d()[1] &
        alert_date <= trend_dates_d()[2]
    ]
    if (nrow(df) == 0) return(NULL)
    
    if (input$trend_agg == "week") {
      # floor_date handles ISO week boundaries correctly (avoids yday 367 warning)
      df[, period := as.Date(lubridate::floor_date(alert_date, unit = "week", week_start = 1))]
    } else {
      df[, period := as.Date(paste(year(alert_date),
                                   month(alert_date), "01", sep = "-"))]
    }
    
    id_col_td <- if ("event_id" %in% names(df)) "event_id" else "alert_id"
    
    if (use_all) {
      # aggregate across all routes — dedup by event_id so multi-route
      # events count once, then assign a single "All Lines" trace
      agg <- df[, .(count = uniqueN(get(id_col_td)), route = "All Lines"), by = period]
    } else {
      agg <- df[, .(count = uniqueN(get(id_col_td))), by = .(route, period)]
    }
    
    # sort by period ascending — critical for correct Plotly line rendering
    setorder(agg, route, period)
    
    if (!isTRUE(input$show_rate) && !use_all) {
      agg <- merge(agg, trip_counts,
                   by.x = "route", by.y = "route_short_name", all.x = TRUE)
      agg[, value := (count / daily_trips) * 100]
    } else {
      agg[, value := count]
    }
    agg
  })
  
  yoy_data <- reactive({
    base <- trend_base()
    if (is.null(base)) return(NULL)
    
    sel_route <- input$yoy_line
    if (is.null(sel_route) || sel_route == "") return(NULL)
    
    # use a local variable name to avoid scoping collision with column name
    df <- base[route == sel_route]
    if (nrow(df) == 0) return(NULL)
    
    id_col_yoy <- if ("event_id" %in% names(df)) "event_id" else "alert_id"
    agg <- df[, .(count = uniqueN(get(id_col_yoy))), by = .(alert_year, alert_week)]
    
    if (!isTRUE(input$show_rate)) {
      trips <- trip_counts[route_short_name == sel_route, daily_trips]
      trips <- if (length(trips) == 0) NA_real_ else trips[1]
      agg[, value := (count / trips) * 100]
    } else {
      agg[, value := count]
    }
    
    agg[, year_label := as.character(alert_year)]
    setorder(agg, alert_year, alert_week)
    
    # filter to selected years
    selected_yrs <- input$yoy_years
    if (!is.null(selected_yrs) && length(selected_yrs) > 0) {
      agg <- agg[year_label %in% selected_yrs]
    }
    
    if (nrow(agg) == 0) return(NULL)
    agg
  })
  
  output$trend_plot <- renderPlotly({
    df <- trend_data()
    
    y_label <- if (!isTRUE(input$show_rate)) "Delays per 100 scheduled trips" else "Delay count"
    
    if (is.null(df) || nrow(df) == 0) {
      return(plot_ly() %>%
               layout(
                 xaxis = list(visible = FALSE),
                 yaxis = list(visible = FALSE),
                 annotations = list(list(
                   text = "No data for selected filters",
                   showarrow = FALSE, xref = "paper", yref = "paper",
                   x = 0.5, y = 0.5, font = list(size = 16, color = "gray")
                 ))
               ))
    }
    
    routes <- unique(df$route)
    colors <- assign_route_shades(routes, line_colors)
    
    # build one trace per route
    p <- plot_ly()
    for (r in routes) {
      d <- df[df$route == r, ]
      d <- d[order(d$period), ]  # ensure chronological order per trace
      p <- p %>% add_trace(
        data       = d,
        x          = ~period,
        y          = ~value,
        type       = "scatter",
        mode       = "lines+markers",
        name       = r,
        line       = list(color = colors[r], width = 2),
        marker     = list(color = colors[r], size = 5),
        hovertemplate = paste0(
          "<b>Route ", r, "</b><br>",
          "%{x|%b %d, %Y}<br>",
          y_label, ": %{y:.1f}<extra></extra>"
        )
      )
    }
    
    p %>% layout(
      xaxis   = list(title = ""),
      yaxis   = list(title = y_label, tickformat = ","),
      legend  = list(orientation = "h", y = 1.1),
      hovermode = "closest"
    ) %>% plotly::config(responsive = TRUE)
  })
  
  output$yoy_plot <- renderPlotly({
    df <- yoy_data()
    
    y_label <- if (!isTRUE(input$show_rate)) "Delays per 100 scheduled trips" else "Delay count"
    
    if (is.null(df) || nrow(df) == 0) {
      return(plot_ly() %>%
               layout(
                 xaxis = list(visible = FALSE),
                 yaxis = list(visible = FALSE),
                 annotations = list(list(
                   text = "No data for selected filters",
                   showarrow = FALSE, xref = "paper", yref = "paper",
                   x = 0.5, y = 0.5, font = list(size = 16, color = "gray")
                 ))
               ))
    }
    
    years  <- sort(unique(df$year_label))
    colors <- year_palette[years]
    colors[is.na(colors)] <- "#999999"
    names(colors) <- years
    
    # month label positions on week-of-year axis
    month_breaks <- c(1, 5, 9, 13, 18, 22, 26, 31, 35, 40, 44, 48)
    month_labels <- c("Jan","Feb","Mar","Apr","May","Jun",
                      "Jul","Aug","Sep","Oct","Nov","Dec")
    
    p <- plot_ly()
    for (yr in years) {
      d <- df[df$year_label == yr, ]
      d <- d[order(d$alert_week), ]  # ensure chronological order per trace
      p <- p %>% add_trace(
        data       = d,
        x          = ~alert_week,
        y          = ~value,
        type       = "scatter",
        mode       = "lines+markers",
        name       = yr,
        line       = list(color = colors[yr], width = 2),
        marker     = list(color = colors[yr], size = 5),
        hovertemplate = paste0(
          "<b>", yr, "</b><br>",
          "Week %{x}<br>",
          y_label, ": %{y:.1f}<extra></extra>"
        )
      )
    }
    
    p %>% layout(
      xaxis = list(
        title      = "",
        tickvals   = month_breaks,
        ticktext   = month_labels
      ),
      yaxis     = list(title = y_label, tickformat = ","),
      legend    = list(orientation = "h", y = 1.1),
      hovermode = "closest",
      annotations = list(list(
        text      = paste("Route", input$yoy_line),
        showarrow = FALSE, xref = "paper", yref = "paper",
        x = 1, y = -0.12, xanchor = "right",
        font = list(size = 11, color = "gray")
      ))
    ) %>% plotly::config(responsive = TRUE)
  })
  
  # =========================
  # SUMMARY TAB
  # =========================
  
  sum_dates_d <- debounce(reactive(input$sum_dates), 400)
  
  # severity weights: Minor=1, Moderate=2, Severe=3
  sev_weights <- c("1" = 1L, "2" = 2L, "3" = 3L)
  
  # helper: build stat card HTML
  stat_card <- function(label, value, sub = NULL, highlight = FALSE) {
    cls <- if (highlight) "stat-card highlight" else "stat-card"
    tags$div(class = cls,
             tags$div(class = "stat-label", label),
             tags$div(class = "stat-value", value),
             if (!is.null(sub)) tags$div(class = "stat-sub", sub)
    )
  }
  
  # base filtered data for selected line + date range
  sum_data <- reactive({
    req(input$sum_line, sum_dates_d())
    if (input$sum_line == "ALL") {
      alerts_lines_dt[
        alert_date >= sum_dates_d()[1] &
          alert_date <= sum_dates_d()[2]
      ]
    } else {
      alerts_lines_dt[
        route      == input$sum_line &
          alert_date >= sum_dates_d()[1] &
          alert_date <= sum_dates_d()[2]
      ]
    }
  })
  
  # prior period: same length window immediately before selected range
  sum_data_prior <- reactive({
    req(input$sum_line, sum_dates_d())
    n_days      <- as.integer(sum_dates_d()[2] - sum_dates_d()[1]) + 1L
    prior_end   <- sum_dates_d()[1] - 1L
    prior_start <- prior_end - n_days + 1L
    if (input$sum_line == "ALL") {
      alerts_lines_dt[
        alert_date >= prior_start &
          alert_date <= prior_end
      ]
    } else {
      alerts_lines_dt[
        route      == input$sum_line &
          alert_date >= prior_start &
          alert_date <= prior_end
      ]
    }
  })
  
  # all-lines data for ranking
  sum_all_lines <- reactive({
    req(sum_dates_d())
    alerts_lines_dt[
      alert_date >= sum_dates_d()[1] &
        alert_date <= sum_dates_d()[2]
    ]
  })
  
  # core stats for the selected line
  sum_stats <- reactive({
    df    <- sum_data()
    prior <- sum_data_prior()
    sel   <- input$sum_line
    dates <- sum_dates_d()
    
    n_days     <- as.integer(dates[2] - dates[1]) + 1L
    n_weeks    <- max(n_days / 7, 1)
    
    if (nrow(df) == 0) {
      return(list(
        has_data      = FALSE,
        line          = sel,
        n_days        = n_days
      ))
    }
    
    # weighted score per event-hour slice
    df[, w_score := sev_weights[as.character(severity)]]
    
    # id column: event_id if available, else alert_id
    id_col <- if ("event_id" %in% names(df)) "event_id" else "alert_id"
    
    # daily weighted scores
    daily <- df[, .(
      n_alerts  = uniqueN(get(id_col)),
      w_score   = sum(w_score, na.rm = TRUE)
    ), by = alert_date]
    
    # fill in zero days
    all_dates  <- data.table(
      alert_date = seq(dates[1], dates[2], by = "day")
    )
    daily_full <- merge(all_dates, daily, by = "alert_date", all.x = TRUE)
    daily_full[is.na(n_alerts), `:=`(n_alerts = 0L, w_score = 0L)]
    
    # worst day
    worst_row  <- daily_full[which.max(w_score)]
    worst_date <- format(worst_row$alert_date, "%B %d, %Y")
    worst_score <- worst_row$w_score
    worst_alerts <- worst_row$n_alerts
    
    # avg weighted score per week
    avg_per_week <- round(sum(daily_full$w_score) / n_weeks, 1)
    
    # % clean days
    n_clean    <- sum(daily_full$n_alerts == 0)
    pct_clean  <- round(100 * n_clean / n_days, 1)
    
    # trend vs prior period
    cur_score   <- sum(daily_full$w_score)
    if (nrow(prior) > 0) {
      prior[, w_score := sev_weights[as.character(severity)]]
      prior_score <- sum(prior$w_score, na.rm = TRUE)
      if (prior_score == 0) {
        trend_pct  <- NA_real_
        trend_text <- "No delays in prior period"
      } else {
        trend_pct  <- round(100 * (cur_score - prior_score) / prior_score, 1)
        trend_text <- if (trend_pct > 0) {
          paste0("↑ ", abs(trend_pct), "% worse than prior period")
        } else if (trend_pct < 0) {
          paste0("↓ ", abs(trend_pct), "% better than prior period")
        } else {
          "No change vs prior period"
        }
      }
    } else {
      trend_pct  <- NA_real_
      trend_text <- "No data for prior period"
    }
    
    list(
      has_data     = TRUE,
      line         = sel,
      n_days       = n_days,
      worst_date   = worst_date,
      worst_score  = worst_score,
      worst_alerts = worst_alerts,
      avg_per_week = avg_per_week,
      pct_clean    = pct_clean,
      n_clean      = n_clean,
      trend_pct    = trend_pct,
      trend_text   = trend_text,
      cur_score    = cur_score
    )
  })
  
  # percentile rank vs all lines
  sum_ranking <- reactive({
    all_df <- sum_all_lines()
    if (nrow(all_df) == 0) return(NULL)
    
    all_df[, w_score := sev_weights[as.character(severity)]]
    
    ranked <- all_df[, .(
      total_score  = sum(w_score,       na.rm = TRUE),
      total_delays = uniqueN(if ("event_id" %in% names(.SD)) event_id else alert_id)
    ), by = route]
    
    ranked[, percentile := round(100 * rank(total_score) / .N, 1)]
    ranked[order(-total_score)]
  })
  
  # ---- headline ----
  output$sum_headline <- renderUI({
    s <- sum_stats()
    if (!s$has_data) {
      return(tags$p(
        style = "font-size:16px; color:#888;",
        paste0("No delays recorded",
               if (s$line != "ALL") paste0(" for the ", s$line, " Line") else "",
               " in this date range.")
      ))
    }
    tags$div(
      tags$h3(
        style = "margin-bottom:4px;",
        if (s$line == "ALL") "All Lines — Summary" else paste0(s$line, " Line — Summary")
      ),
      tags$p(
        style = "color:#555; font-size:14px; margin-top:0;",
        paste0(
          s$worst_date, " was the worst day",
          if (s$line != "ALL") paste0(" for the ", s$line, " Line") else "",
          " in this period, with a weighted severity score of ",
          fmt_n(s$worst_score), " (", fmt_n(s$worst_alerts),
          ifelse(s$worst_alerts == 1, " delay", " delays"), "). ",
          s$trend_text, "."
        )
      )
    )
  })
  
  # ---- stat cards ----
  output$sum_card_worst <- renderUI({
    s <- sum_stats()
    if (!s$has_data) return(stat_card("Worst Day", "—"))
    stat_card(
      "Worst Day (weighted score)",
      fmt_n(s$worst_score),
      paste0(
        s$worst_date, " • ", fmt_n(s$worst_alerts),
        ifelse(s$worst_alerts == 1, " alert", " alerts"),
        " • score = sum of severity weights that day"
      ),
      highlight = TRUE
    )
  })
  
  output$sum_card_avg <- renderUI({
    s <- sum_stats()
    if (!s$has_data) return(stat_card("Avg Weighted Score / Week", "—"))
    stat_card(
      "Avg Weighted Score / Week",
      fmt_1(s$avg_per_week),
      paste0(
        "Over ", round(s$n_days / 7, 1), " weeks • ",
        "score = sum of Minor×1 + Moderate×2 + Severe×3"
      )
    )
  })
  
  output$sum_card_pct_clean <- renderUI({
    s <- sum_stats()
    if (!s$has_data) return(stat_card("Clean Days", "—"))
    stat_card(
      "Clean Days (no delays)",
      paste0(s$pct_clean, "%"),
      paste0(fmt_n(s$n_clean), " of ", fmt_n(s$n_days), " days")
    )
  })
  
  output$sum_card_trend <- renderUI({
    s <- sum_stats()
    if (!s$has_data) return(stat_card("Trend vs Prior Period", "—"))
    is_worse <- !is.na(s$trend_pct) && s$trend_pct > 0
    stat_card(
      "Trend vs Prior Period",
      s$trend_text,
      paste0("Prior period: same length window before selected range"),
      highlight = is_worse
    )
  })
  
  output$sum_card_percentile <- renderUI({
    s    <- sum_stats()
    rank <- sum_ranking()
    if (!s$has_data || is.null(rank)) return(stat_card("Percentile vs All Lines", "—"))
    
    pct_row <- rank[route == s$line]
    if (nrow(pct_row) == 0) return(stat_card("Percentile vs All Lines", "—"))
    
    pct <- pct_row$percentile[1]
    stat_card(
      "Percentile vs All Lines",
      paste0(pct, "%"),
      paste0(
        ifelse(pct >= 75,
               paste0("Performing worse than ", pct, "% of lines"),
               paste0("Performing better than ", round(100 - pct, 1), "% of lines")),
        " in this period"
      ),
      highlight = pct >= 75
    )
  })
  
  # ---- ranking table ----
  # =========================
  # TRACK WORK SECTION
  # =========================
  
  # incident types that represent planned/scheduled work
  work_incident_types <- c("maintenance")
  work_status_groups  <- c("Service Change", "Reroute")
  
  # filter alerts_lines_dt to track work events for selected line + date range
  track_work_data <- reactive({
    req(input$sum_line, sum_dates_d())
    
    df <- if (input$sum_line == "ALL") {
      alerts_lines_dt[
        alert_date >= sum_dates_d()[1] &
          alert_date <= sum_dates_d()[2]
      ]
    } else {
      alerts_lines_dt[
        route      == input$sum_line &
          alert_date >= sum_dates_d()[1] &
          alert_date <= sum_dates_d()[2]
      ]
    }
    
    if (nrow(df) == 0) return(NULL)
    
    # include all classified events — chart groups them into 3 categories
    # removing the maintenance-only filter so unplanned disruptions appear
    has_incident <- "incident_type" %in% names(df)
    if (has_incident) {
      df <- df[!is.na(incident_type) & incident_type != "unclassified"]
    }
    
    if (nrow(df) == 0) return(NULL)
    
    # deduplicate to one row per event
    id_col <- if ("event_id" %in% names(df)) "event_id" else "alert_id"
    df     <- unique(df, by = id_col)
    
    # add month-year period for chart
    df[, work_period := format(alert_date, "%b %Y")]
    df[, work_month  := as.Date(paste0(format(alert_date, "%Y-%m"), "-01"))]
    df
  })
  
  output$track_work_headline <- renderUI({
    df  <- track_work_data()
    sel <- input$sum_line
    if (is.null(df) || nrow(df) == 0) {
      return(tags$div(
        tags$h4(paste0(if (sel == "ALL") "All Lines" else paste0(sel, " Line"), " — Track Work & Service Changes")),
        tags$p(style = "color:#888; font-size:13px;",
               paste0("No maintenance or service change events",
                      if (sel != "ALL") paste0(" for the ", sel, " Line") else "",
                      " in this date range."))
      ))
    }
    id_col   <- if ("event_id" %in% names(df)) "event_id" else "alert_id"
    n_events <- uniqueN(df[[id_col]])
    tags$div(
      tags$h4(paste0(sel, " Line — Track Work & Service Changes")),
      tags$p(style = "color:#888; font-size:13px;",
             sprintf("%s maintenance or service change event%s in this period.",
                     fmt_n(n_events), if (n_events == 1) "" else "s"))
    )
  })
  
  # category mapping for track work drill-down
  track_work_categories <- list(
    "Planned Work"         = c("maintenance"),
    "Service Change"       = c("service change", "reroute"),
    "Unplanned Disruption" = c("mechanical", "signal/switch", "power issue",
                               "weather", "debris/obstruction", "track fire/smoke",
                               "medical", "police/security", "trespasser",
                               "cleaning", "vandalism", "drawbridge",
                               "train incident (investigation)", "special event")
  )
  summary_colors <- c(
    "Planned Work"         = "#2196F3",
    "Service Change"       = "#FF9800",
    "Unplanned Disruption" = "#EF476F"
  )
  detail_colors <- c(
    "maintenance"                    = "#1565C0",
    "service change"                 = "#E65100",
    "reroute"                        = "#FF9800",
    "mechanical"                     = "#C62828",
    "signal/switch"                  = "#EF476F",
    "power issue"                    = "#F06292",
    "weather"                        = "#26C6DA",
    "debris/obstruction"             = "#795548",
    "track fire/smoke"               = "#FF7043",
    "medical"                        = "#66BB6A",
    "police/security"                = "#7E57C2",
    "trespasser"                     = "#AB47BC",
    "cleaning"                       = "#26A69A",
    "vandalism"                      = "#8D6E63",
    "drawbridge"                     = "#29B6F6",
    "train incident (investigation)" = "#FFA726",
    "special event"                  = "#9CCC65"
  )
  
  output$track_work_chart <- renderPlotly({
    df <- track_work_data()
    if (is.null(df) || nrow(df) == 0) {
      return(plot_ly() %>% layout(
        annotations = list(list(
          text = "No track work data for this period",
          showarrow = FALSE, xref = "paper", yref = "paper",
          x = 0.5, y = 0.5, font = list(size = 14, color = "gray")
        )),
        xaxis = list(visible = FALSE),
        yaxis = list(visible = FALSE)
      ))
    }
    
    view   <- input$track_work_view   %||% "summary"
    metric <- input$track_work_metric %||% "events"
    id_col <- if ("event_id" %in% names(df)) "event_id" else "alert_id"
    
    # expand pipe-separated incident types
    has_incident <- "incident_type" %in% names(df)
    if (has_incident) {
      df_exp <- df[, .(
        work_month   = work_month,
        event_id_col = get(id_col),
        duration_hrs = pmax(duration_mins / 60, 1, na.rm = TRUE),
        incident_raw = unlist(str_split(incident_type, " \\| "))
      ), by = seq_len(nrow(df))]
      df_exp[, incident_raw := str_squish(tolower(incident_raw))]
      df_exp <- df_exp[nzchar(incident_raw) & incident_raw != "unclassified"]
    } else {
      df_exp <- df[, .(
        work_month   = work_month,
        event_id_col = get(id_col),
        duration_hrs = 1,
        incident_raw = "work"
      )]
    }
    
    df_exp[, summary_grp := fcase(
      incident_raw %in% track_work_categories[["Planned Work"]],   "Planned Work",
      incident_raw %in% track_work_categories[["Service Change"]], "Service Change",
      default = "Unplanned Disruption"
    )]
    
    df_exp[, grp := if (view == "summary") summary_grp else incident_raw]
    
    if (metric == "events") {
      agg <- df_exp[, .(value = uniqueN(event_id_col)), by = .(work_month, grp)]
      y_label <- "Unique Events"
    } else {
      agg <- df_exp[, .(value = sum(duration_hrs, na.rm = TRUE)), by = .(work_month, grp)]
      y_label <- "Hours of Disruption"
    }
    agg <- agg[order(work_month)]
    
    col_map <- if (view == "summary") summary_colors else detail_colors
    grp_levels <- if (view == "summary") {
      intersect(c("Planned Work","Service Change","Unplanned Disruption"), unique(agg$grp))
    } else {
      sort(unique(agg$grp))
    }
    
    p <- plot_ly()
    for (g in grp_levels) {
      d   <- agg[grp == g][order(work_month)]
      col <- col_map[g]
      if (is.na(col)) col <- "#90A4AE"
      p <- p %>% add_bars(
        data = d, x = ~work_month, y = ~value, name = g,
        marker = list(color = col),
        hovertemplate = paste0(
          "<b>", g, "</b><br>%{x|%b %Y}<br>",
          y_label, ": %{y:.0f}<extra></extra>"
        )
      )
    }
    
    p %>% layout(
      barmode = "stack",
      xaxis   = list(title = "", tickformat = "%b %Y", tickangle = -45),
      yaxis   = list(title = y_label, tickformat = ","),
      legend  = list(orientation = "h", y = 1.1),
      hovermode = "closest"
    ) %>% plotly::config(responsive = TRUE)
  })
  
  
  output$track_work_table <- renderDT({
    df <- track_work_data()
    if (is.null(df) || nrow(df) == 0) return(NULL)
    
    # select display columns
    cols <- c("alert_date", "alert_hour", "status_group", "incident_type", "text")
    cols <- cols[cols %in% names(df)]
    dt   <- df[, ..cols]
    
    # rename for display
    name_map <- c(
      alert_date    = "Date",
      alert_hour    = "Hour",
      status_group  = "Type",
      incident_type = "Incident",
      text          = "Description"
    )
    setnames(dt, old = names(name_map)[names(name_map) %in% names(dt)],
             new = name_map[names(name_map) %in% names(dt)])
    
    # description shown in full with word wrap
    
    datatable(
      dt,
      rownames = FALSE,
      options  = list(
        pageLength = 10,
        scrollX    = TRUE,
        dom        = "tip",
        columnDefs = list(
          list(width = "10%", targets = 0),
          list(width = "5%",  targets = 1),
          list(className = "dt-wrap", targets = which(names(dt) == "Description") - 1)
        )
      )
    )
  })
  
  # =========================
  # PROBLEM STATIONS
  # =========================
  
  sev_weights_st <- c("1" = 1L, "2" = 2L, "3" = 3L)
  
  station_rank_data <- reactive({
    req(sum_dates_d(), input$sum_line, input$station_top_n)
    
    # alerts_stations_dt filtered by date range
    if (!"alert_date" %in% names(alerts_stations_dt)) return(NULL)
    
    pts <- alerts_stations_dt[
      alert_date >= sum_dates_d()[1] &
        alert_date <= sum_dates_d()[2]
    ]
    
    rank_line <- input$station_rank_line %||% "line"
    sum_line  <- input$sum_line %||% "2"
    if (sum_line != "ALL" && rank_line == "line") {
      pts <- pts[route == sum_line]
    }
    
    if (nrow(pts) == 0) return(NULL)
    
    # prefer causal stations; fall back to all if none exist for this line/period
    if ("is_causal" %in% names(pts)) {
      pts_causal <- pts[is_causal == TRUE]
      pts <- if (nrow(pts_causal) > 0) pts_causal else pts
    }
    if (nrow(pts) == 0) return(NULL)
    
    # deduplicate: one row per stop_id x event_id
    id_col <- if ("event_id" %in% names(pts)) "event_id" else "alert_id"
    pts    <- unique(pts, by = c(id_col, "stop_id"))
    
    # compute weighted score per station
    pts[, w_score := sev_weights_st[as.character(severity)]]
    
    agg <- pts[, .(
      delay_count   = .N,
      weighted_score = sum(w_score, na.rm = TRUE),
      lines         = paste(sort(unique(route)), collapse = ", ")
    ), by = .(stop_id, stop_name)]
    
    # always sort by weighted score
    agg <- agg[order(-weighted_score)]
    
    # keep highest-scoring entry per station name
    agg <- agg[!duplicated(stop_name)]
    
    
    head(agg, input$station_top_n)
  })
  
  # all-lines station ranking — shown below per-line chart when ALL selected
  station_alllines_data <- reactive({
    req(sum_dates_d())
    if (!"alert_date" %in% names(alerts_stations_dt)) return(NULL)
    
    pts <- alerts_stations_dt[
      alert_date >= sum_dates_d()[1] &
        alert_date <= sum_dates_d()[2]
    ]
    if (nrow(pts) == 0) return(NULL)
    
    # keep only causal stations
    if ("is_causal" %in% names(pts)) {
      pts <- pts[is_causal == TRUE]
    }
    if (nrow(pts) == 0) return(NULL)
    
    # dedup per event x stop
    id_col <- if ("event_id" %in% names(pts)) "event_id" else "alert_id"
    pts    <- unique(pts, by = c(id_col, "stop_id"))
    pts[, w_score := sev_weights_st[as.character(severity)]]
    
    agg <- pts[, .(
      delay_count    = .N,
      weighted_score = sum(w_score, na.rm = TRUE),
      lines          = paste(sort(unique(route)), collapse = ", ")
    ), by = .(stop_id, stop_name)]
    
    agg <- agg[order(-weighted_score)]
    agg <- agg[!duplicated(stop_name)]
    head(agg, 20L)
  })
  
  output$station_alllines_section <- renderUI({
    if (is.null(input$sum_line) || input$sum_line != "ALL") return(NULL)
    df <- station_alllines_data()
    if (is.null(df) || nrow(df) == 0) {
      return(tags$p("No station data available."))
    }
    
    df <- df[order(-weighted_score)]
    df_plot <- df[order(weighted_score)]
    df_plot[, stop_name_f := factor(stop_name, levels = stop_name)]
    
    fig <- plot_ly(
      data         = df_plot,
      x            = ~weighted_score,
      y            = ~stop_name_f,
      type         = "bar",
      orientation  = "h",
      marker       = list(color = "#546E7A"),
      hovertemplate = paste0(
        "<b>%{y}</b><br>",
        "Weighted Score: %{x:,}<br>",
        "Delay Count: ", formatC(df_plot$delay_count, format="f", digits=0, big.mark=","), "<br>",
        "Lines: ", df_plot$lines,
        "<extra></extra>"
      )
    ) %>% layout(
      xaxis  = list(title = "Weighted Score", tickformat = ","),
      yaxis  = list(title = "", automargin = TRUE),
      margin = list(l = 10)
    )
    
    tagList(
      tags$hr(),
      tags$h4("Problem Stations — All Lines (Weighted Score)"),
      tags$div(style = "width:100%; height:350px;",
               plotly::as_widget(fig)
      ),
      tags$br()
    )
  })
  
  output$station_alllines_chart <- renderPlotly({
    df <- station_alllines_data()
    if (is.null(df) || nrow(df) == 0) {
      return(plot_ly() %>% layout(
        annotations = list(list(
          text = "No station data for this period",
          showarrow = FALSE, xref = "paper", yref = "paper",
          x = 0.5, y = 0.5, font = list(size = 14, color = "gray")
        )),
        xaxis = list(visible = FALSE),
        yaxis = list(visible = FALSE)
      ))
    }
    
    df <- df[order(weighted_score)]
    df[, stop_name := factor(stop_name, levels = unique(stop_name))]
    
    plot_ly(df,
            x            = ~weighted_score,
            y            = ~stop_name,
            type         = "bar",
            orientation  = "h",
            marker       = list(color = "#546E7A"),
            hovertemplate = paste0(
              "<b>%{y}</b><br>",
              "Weighted Score: %{x:,}<br>",
              "Delay Count: ", formatC(df$delay_count, format="f", digits=0, big.mark=","), "<br>",
              "Lines: ", df$lines,
              "<extra></extra>"
            )
    ) %>% layout(
      xaxis  = list(title = "Weighted Score", tickformat = ","),
      yaxis  = list(title = "", automargin = TRUE),
      margin = list(l = 10)
    )
  })
  
  output$station_rank_headline <- renderUI({
    sel        <- input$sum_line %||% "2"
    rank_line  <- input$station_rank_line %||% "line"
    scope <- if (sel == "ALL" || rank_line == "all") "All Lines"
    else paste0(sel, " Line")
    tags$h4(paste0("Problem Stations — ", scope))
  })
  
  output$station_rank_chart <- renderPlotly({
    # use alllines data when ALL selected, per-line data otherwise
    sum_line <- input$sum_line %||% "2"
    df <- if (sum_line == "ALL") station_alllines_data() else station_rank_data()
    
    if (is.null(df) || nrow(df) == 0) {
      return(plot_ly() %>% layout(
        annotations = list(list(
          text = "No station data for this period",
          showarrow = FALSE, xref = "paper", yref = "paper",
          x = 0.5, y = 0.5, font = list(size = 14, color = "gray")
        )),
        xaxis = list(visible = FALSE),
        yaxis = list(visible = FALSE)
      ))
    }
    
    df <- df[order(weighted_score)]
    df <- df[!duplicated(stop_name)]
    df[, stop_name := factor(stop_name, levels = unique(stop_name))]
    
    rank_line <- input$station_rank_line %||% "line"
    bar_color <- if (sum_line != "ALL" && rank_line == "line") {
      col <- line_colors[sum_line]
      if (is.na(col)) "#0039A6" else unname(col)
    } else { "#546E7A" }
    
    plot_ly(df,
            x            = ~weighted_score,
            y            = ~stop_name,
            type         = "bar",
            orientation  = "h",
            marker       = list(color = bar_color),
            hovertemplate = paste0(
              "<b>%{y}</b><br>",
              "Weighted Score: %{x:,}<br>",
              "Delay Count: ", formatC(df$delay_count, format="f", digits=0, big.mark=","), "<br>",
              "Lines: ", df$lines,
              "<extra></extra>"
            )
    ) %>% layout(
      xaxis  = list(title = "Weighted Score", tickformat = ","),
      yaxis  = list(title = "", automargin = TRUE),
      margin = list(l = 10)
    )
  })
  
  output$station_rank_table <- renderDT({
    df <- station_rank_data()
    if (is.null(df) || nrow(df) == 0) return(NULL)
    
    metric  <- input$station_rank_metric
    x_label <- if (metric == "score") "Weighted Score" else "Delay Count"
    
    dt <- df[, .(
      Rank    = seq_len(.N),
      Station = stop_name,
      Lines   = lines,
      Count   = formatC(delay_count,    format="f", digits=0, big.mark=","),
      Score   = formatC(weighted_score, format="f", digits=0, big.mark=",")
    )]
    
    # highlight the metric column being sorted
    sort_col <- if (metric == "score") which(names(dt) == "Score") - 1L
    else                   which(names(dt) == "Count") - 1L
    
    datatable(
      dt,
      rownames = FALSE,
      options  = list(
        pageLength = input$station_top_n,
        dom        = "t",          # table only, no search/pagination chrome
        scrollX    = TRUE,
        columnDefs = list(
          list(className = "dt-center", targets = c(0, 3, 4)),
          list(className = "dt-bold",   targets = sort_col)
        )
      )
    )
  })
  
  # =========================
  # ANIMATE TAB
  # =========================
  
  # helper: convert "HH:MM:SS" to seconds since midnight
  gtfs_time_to_secs <- function(t) {
    p <- as.integer(strsplit(as.character(t), ":")[[1]])
    p[1]*3600L + p[2]*60L + p[3]
  }
  
  # helper: determine service day type from a date
  date_to_day_type <- function(d) {
    wd <- weekdays(as.Date(d))
    if (wd == "Saturday") "saturday"
    else if (wd == "Sunday") "sunday"
    else "weekday"
  }
  
  # ---- alert picker ----
  anim_alerts <- reactive({
    req(input$anim_line, input$anim_date, input$anim_hour)
    base <- alerts_lines_dt[
      route      == input$anim_line &
        alert_date == input$anim_date
    ]
    if (input$anim_hour == "ALL") {
      base[order(alert_hour)]
    } else {
      h <- as.integer(input$anim_hour)
      base[
        alert_hour >= max(0L, h - 1L) &
          alert_hour <= min(23L, h + 1L)
      ][order(alert_hour)]
    }
  })
  output$anim_alert_picker <- renderUI({
    df  <- anim_alerts()
    sel <- input$anim_line
    
    if (is.null(df) || nrow(df) == 0) {
      return(tags$div(
        tags$p(style="color:#888;font-size:13px;",
               "No alerts found for this line/date/time. Try adjusting the hour.")
      ))
    }
    
    id_col  <- if ("event_id" %in% names(df)) "event_id" else "alert_id"
    choices <- setNames(
      df[[id_col]],
      paste0(
        sprintf("%02d:00", df$alert_hour), " — ",
        substr(df$text, 1, 60),
        ifelse(nchar(df$text) > 60, "…", "")
      )
    )
    
    tagList(
      tags$b("Select an alert to animate:"),
      selectInput("anim_event_id", NULL,
                  choices  = c("🎲 Random" = "RANDOM", choices),
                  selected = "RANDOM",
                  multiple = FALSE
      )
    )
  })
  
  # ---- compute animation payload ----
  anim_data <- reactiveVal(NULL)
  
  observeEvent(input$anim_load, {
    req(input$anim_line, input$anim_date, input$anim_hour)
    
    # stop any running animation before loading new one
    session$sendCustomMessage("anim_ctrl", list(cmd = "reset"))
    anim_data(NULL)
    Sys.sleep(0.1)  # brief pause to let JS reset complete
    
    # resolve event
    df     <- anim_alerts()
    if (is.null(df) || nrow(df) == 0) return()
    
    id_col <- if ("event_id" %in% names(df)) "event_id" else "alert_id"
    sel_id <- input$anim_event_id %||% "RANDOM"
    
    if (sel_id == "RANDOM") {
      event_row <- df[sample(.N, 1)]
    } else {
      event_row <- df[get(id_col) == sel_id][1]
    }
    if (is.null(event_row) || nrow(event_row) == 0) return()
    
    alert_hour   <- event_row$alert_hour
    alert_status <- event_row$status_group %||% "Delays"
    alert_routes <- unique(alerts_lines_dt[
      get(id_col) == event_row[[id_col]][1], route
    ])
    
    # time window: T-5 to T+5 minutes in seconds since midnight
    # use alert_hour from the matched event row for accurate timing
    t_center <- as.integer(alert_hour) * 3600L
    t_start  <- t_center - 300L    # -5 min before alert
    t_end    <- t_center + 1800L   # +30 min after alert
    message(sprintf("[ANIM] alert_hour=%d, t_center=%d (%02d:%02d)",
                    alert_hour, t_center, t_center%/%3600L, (t_center%%3600L)%/%60L))
    
    # NYC subway GTFS uses service_id = "Weekday"/"Saturday"/"Sunday" directly
    # map alert date to the correct service_id
    day_type   <- date_to_day_type(input$anim_date)
    valid_svcs <- switch(day_type,
                         "weekday"  = c("Weekday",  service_cal[service_cal$day_type == "weekday",  service_id]),
                         "saturday" = c("Saturday", service_cal[service_cal$day_type == "saturday", service_id]),
                         "sunday"   = c("Sunday",   service_cal[service_cal$day_type == "sunday",   service_id])
    )
    valid_svcs <- unique(valid_svcs[nzchar(valid_svcs)])
    
    # get trips active in this window for affected routes
    trips_in_window <- anim_stop_times[
      route_short_name %in% alert_routes &
        service_id       %in% valid_svcs
    ]
    
    if (nrow(trips_in_window) == 0) {
      showNotification("No scheduled trips found for this service day.", type = "warning")
      return()
    }
    
    # for each trip, check if it passes through the window
    # a trip is active if its first stop <= t_end and last stop >= t_start
    trip_bounds <- trips_in_window[, .(
      first_arr = min(arr_secs),
      last_arr  = max(arr_secs),
      route     = route_short_name[1],
      direction = direction_id[1]
    ), by = trip_id]
    
    active_trips <- trip_bounds[first_arr <= t_end & last_arr >= t_start, trip_id]
    
    message(sprintf("[ANIM] day_type=%s, valid_svcs=%s",
                    day_type, paste(valid_svcs, collapse=",")))
    message(sprintf("[ANIM] trips_in_window rows=%d, unique trips=%d",
                    nrow(trips_in_window), uniqueN(trips_in_window$trip_id)))
    message(sprintf("[ANIM] t_start=%d t_alert=%d t_end=%d",
                    t_start, t_center, t_end))
    
    if (length(active_trips) == 0) {
      message("[ANIM] No active trips found after window filter")
      message(sprintf("[ANIM] trip_bounds first_arr range: %d - %d",
                      min(trip_bounds$first_arr), max(trip_bounds$last_arr)))
      showNotification(
        paste0("No scheduled trips found for this time window. ",
               "Check R console for diagnostics."),
        type = "warning", duration = 8)
      return()
    }
    
    waypoints_dt <- trips_in_window[trip_id %in% active_trips]
    message(sprintf("[ANIM] active_trips=%d, waypoints=%d rows",
                    length(active_trips), nrow(waypoints_dt)))
    
    # build per-trip waypoint arrays for JSON
    trip_list <- lapply(unique(waypoints_dt$trip_id), function(tid) {
      tw <- waypoints_dt[trip_id == tid][order(stop_sequence)]
      list(
        trip_id   = tid,
        route     = tw$route_short_name[1],
        direction = tw$direction_id[1],
        waypoints = lapply(seq_len(nrow(tw)), function(i) {
          list(t = tw$arr_secs[i], lat = tw$stop_lat[i], lng = tw$stop_lon[i])
        })
      )
    })
    
    # send to JS — build clean unboxed payload to avoid jsonlite warnings
    trips_json <- lapply(trip_list, function(tr) {
      list(
        trip_id   = jsonlite::unbox(as.character(tr$trip_id[[1]])),
        route     = jsonlite::unbox(as.character(tr$route[[1]])),
        direction = jsonlite::unbox(as.integer(tr$direction[[1]])),
        waypoints = lapply(tr$waypoints, function(w) {
          list(
            t   = jsonlite::unbox(as.double(w[["t"]][[1]])),
            lat = jsonlite::unbox(as.double(w[["lat"]][[1]])),
            lng = jsonlite::unbox(as.double(w[["lng"]][[1]]))
          )
        })
      )
    })
    
    # build route->color map — each value must be an unboxed scalar string
    color_map <- vector("list", length(alert_routes))
    names(color_map) <- as.character(alert_routes)
    for (r in alert_routes) {
      col <- line_colors[[r]]
      color_map[[r]] <- jsonlite::unbox(
        if (length(col) == 0 || is.na(col[1])) "#666666" else as.character(col[1])
      )
    }
    
    payload_clean <- list(
      t_start      = jsonlite::unbox(as.integer(t_start)),
      t_end        = jsonlite::unbox(as.integer(t_end)),
      t_alert      = jsonlite::unbox(as.integer(t_center)),
      alert_status = jsonlite::unbox(tolower(gsub(" ", "_", alert_status))),
      alert_routes = I(as.character(alert_routes)),
      trips        = trips_json,
      line_colors  = color_map,
      alert_text      = jsonlite::unbox(as.character(event_row$text[1])),
      alert_text_full = jsonlite::unbox(as.character(event_row$text[1]))
    )
    
    anim_data(payload_clean)
    session$sendCustomMessage("anim_init",
                              toJSON(payload_clean, auto_unbox = FALSE, null = "null"))
    showNotification("Animation loaded. Press Play to start.", type = "message")
  })
  
  # ---- play / pause / reset ----
  observeEvent(input$anim_play,  session$sendCustomMessage("anim_ctrl", list(cmd = "play")))
  observeEvent(input$anim_pause, session$sendCustomMessage("anim_ctrl", list(cmd = "pause")))
  observeEvent(input$anim_reset, session$sendCustomMessage("anim_ctrl", list(cmd = "reset")))
  
  # auto-stop when user selects a different alert or changes parameters
  observeEvent(list(input$anim_event_id, input$anim_line, input$anim_date, input$anim_hour), {
    session$sendCustomMessage("anim_ctrl", list(cmd = "reset"))
    anim_data(NULL)
  }, ignoreInit = TRUE)
  
  # ---- clock and status from JS ----
  output$anim_clock <- renderText({
    t <- input$anim_time_secs %||% 0L
    sprintf("%02d:%02d:%02d", t %/% 3600L, (t %% 3600L) %/% 60L, t %% 60L)
  })
  
  output$anim_status_ui <- renderUI({
    d  <- anim_data()
    ts <- input$anim_time_secs %||% 0L
    if (is.null(d) || is.null(d$t_alert)) return(NULL)
    
    status <- if (ts >= d$t_alert) {
      switch(d$alert_status,
             "suspended" = tags$span(class="anim-status suspended", "🔴 Suspended"),
             "delays"    = tags$span(class="anim-status delayed",   "🟠 Delays"),
             tags$span(class="anim-status delayed", "🟡 Service Change")
      )
    } else {
      tags$span(class="anim-status normal", "🟢 Normal service")
    }
    status
  })
  
  output$anim_legend_ui <- renderUI({
    d <- anim_data()
    if (is.null(d) || is.null(d$alert_routes)) return(tags$p(
      style="color:#888;",
      "Load an animation to begin."
    ))
    bullets <- lapply(d$alert_routes, function(r) {
      col <- line_colors[r] %||% "#666"
      tags$span(
        class = "bullet",
        style = paste0("background:", col, ";"),
        r
      )
    })
    tagList(
      tags$span("Animating: "), bullets,
      tags$span(style="margin-left:12px;color:#888;",
                " | Ghost dots = where suspended trains would have been"),
      tags$br(),
      tags$span(style="color:#888; font-size:11px;", d$alert_text)
    )
  })
  
  # ---- full alert text below map — updates as animation plays ----
  output$anim_alert_text_full <- renderUI({
    d  <- anim_data()
    ts <- input$anim_time_secs %||% 0L
    if (is.null(d) || is.null(d$alert_text_full) || d$alert_text_full == "") return(NULL)
    
    # before alert time: show placeholder
    if (ts < d$t_alert) {
      return(tags$div(
        style = paste0(
          "margin-top:12px; padding:12px 16px; border-radius:4px;",
          "background:#f8f9fa; border-left:4px solid #ccc;",
          "font-size:13px; color:#888; line-height:1.5;"
        ),
        "Alert text will appear when the incident begins."
      ))
    }
    
    # after alert time: show full text with timestamp
    alert_time_str <- sprintf("%02d:%02d:%02d",
                              d$t_alert %/% 3600L,
                              (d$t_alert %% 3600L) %/% 60L,
                              d$t_alert %% 60L
    )
    border_col <- switch(d$alert_status,
                         "suspended" = "#CC0000",
                         "delays"    = "#FF6600",
                         "#0039A6"
    )
    tags$div(
      style = paste0(
        "margin-top:12px; padding:12px 16px; border-radius:4px;",
        "background:#f8f9fa; border-left:4px solid ", border_col, ";",
        "font-size:13px; color:#333; line-height:1.5;"
      ),
      tags$span(
        style = "font-weight:500; display:block; margin-bottom:4px; color:#888; font-size:11px;",
        paste0("Alert at ", alert_time_str)
      ),
      d$alert_text_full
    )
  })
  
  # ---- animation base map ----
  output$anim_map <- renderLeaflet({
    leaflet() %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      setView(lng = -73.94, lat = 40.73, zoom = 12)
  })
  
  # draw route lines when animation loads
  # affected routes: full color, weight 4
  # unaffected routes: light gray, weight 1.5, low opacity (ghost lines)
  observeEvent(anim_data(), {
    d <- anim_data()
    if (is.null(d)) return()
    proxy <- leafletProxy("anim_map") %>% clearShapes()
    
    # ghost lines for all unaffected routes first (drawn underneath)
    # use a lightened version of each route color for context without clutter
    unaffected <- setdiff(names(route_geom_lookup), d$alert_routes)
    for (r in unaffected) {
      geom <- route_geom_lookup[r]
      if (length(geom) > 0 && !is.null(geom[[1]])) {
        base_col  <- line_colors[r] %||% "#888888"
        light_col <- lighten_color(base_col, ratio = 0.65)
        proxy <- proxy %>% addPolylines(
          data    = st_sf(geometry = st_sfc(geom[[1]], crs = 4326)),
          color   = light_col,
          weight  = 1.5,
          opacity = 0.5
        )
      }
    }
    
    # affected routes on top: draw all same-color-group routes so dots
    # always have a line beneath them (e.g. B/D/F/M all share orange)
    affected_routes_chr <- as.character(unlist(d$alert_routes))
    affected_colors     <- unname(line_colors[affected_routes_chr])
    affected_colors     <- affected_colors[!is.na(affected_colors)]
    
    # find all routes sharing the same color as any affected route
    same_color_routes <- names(line_colors)[line_colors %in% affected_colors]
    
    # compute offsets for all routes being drawn (same logic as map tab)
    all_drawn_routes <- union(affected_routes_chr, same_color_routes)
    all_drawn_routes <- all_drawn_routes[all_drawn_routes %in% names(route_geom_lookup)]
    anim_offsets     <- get_route_offsets(all_drawn_routes)
    
    drawn <- character(0)
    for (r in all_drawn_routes) {
      if (r %in% drawn) next
      geom_sfc <- route_geom_lookup[[r]]
      if (is.null(geom_sfc)) next
      col     <- line_colors[r]
      if (is.na(col)) col <- "#666666"
      is_main <- r %in% affected_routes_chr
      
      # apply perpendicular offset so co-running routes don't overlap
      off      <- anim_offsets[r]
      geom_off <- tryCatch(offset_line(geom_sfc, off, route = r), error = function(e) geom_sfc)
      
      tryCatch({
        proxy <- proxy %>% addPolylines(
          data    = st_sf(geometry = st_sfc(geom_off, crs = 4326)),
          color   = unname(col),
          weight  = if (is_main) 5 else 3,
          opacity = if (is_main) 0.55 else 0.35
        )
        drawn <- c(drawn, r)
      }, error = function(e) {
        message(sprintf("[ANIM] failed to draw route %s: %s", r, e$message))
      })
    }
  })
  
  
  output$sum_ranking_chart <- renderPlotly({
    rank <- sum_ranking()
    sel  <- input$sum_line
    if (is.null(rank)) return(NULL)
    
    # order worst to best (bottom to top in horizontal bar)
    rank <- rank[order(total_score)]
    rank[, route := factor(route, levels = route)]
    
    # color each bar by line color; highlight selected line
    bar_colors <- sapply(rank$route, function(r) {
      if (!is.na(sel) && sel != "ALL" && r == sel) "#fff3cd"
      else {
        col <- line_colors[as.character(r)]
        if (is.na(col)) "#546E7A" else col
      }
    })
    border_colors <- sapply(rank$route, function(r) {
      if (!is.na(sel) && sel != "ALL" && r == sel) "#f59e0b"
      else {
        col <- line_colors[as.character(r)]
        if (is.na(col)) "#546E7A" else col
      }
    })
    
    plot_ly(rank,
            x = ~total_score,
            y = ~route,
            type = "bar",
            orientation = "h",
            marker = list(
              color       = bar_colors,
              line        = list(color = border_colors, width = 1.5)
            ),
            hovertemplate = paste0(
              "<b>Route %{y}</b><br>",
              "Weighted score: %{x:,}<br>",
              "Total delays: ", formatC(rank$total_delays, format="f", digits=0, big.mark=","), "<br>",
              "Percentile: ", rank$percentile, "%",
              "<extra></extra>"
            )
    ) %>% layout(
      xaxis     = list(title = "Weighted Score", tickformat = ","),
      yaxis     = list(title = "", tickfont = list(size = 11)),
      margin    = list(l = 10, r = 10, t = 5, b = 40),
      hovermode = "closest",
      showlegend = FALSE
    ) %>% plotly::config(responsive = TRUE)
  })
}

# =========================
# RUN APP
# =========================

shinyApp(ui, server)