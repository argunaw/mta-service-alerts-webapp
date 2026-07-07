###############################################################################
# NYC SERVICE ALERTS PRE-PROCESSING — FOR SHINY APP
###############################################################################

library(dplyr)
library(sf)
library(stringr)
library(data.table)
library(lubridate)
library(tidytransit)
library(httr2)
library(jsonlite)
library(qs2)
library(duckdb)
library(DBI)
library(future.apply)

setwd("your_filepath_here")

# =========================
# RUN MODE
# =========================
# INCREMENTAL = FALSE : full pipeline (first run, or full reprocess)
# INCREMENTAL = TRUE  : monthly update — fetches only new records since
#                       last run and appends to existing .qs2 files.
#                       Section 12 (historical) is auto-skipped in this mode.
#
# Defaults to FALSE when this script is run standalone (e.g. sourced directly
# or run via Rscript on its own). monthly_update.R sets INCREMENTAL <- TRUE
# in the environment it sources this into *before* sourcing — the check below
# preserves that instead of clobbering it with the standalone default.
if (!exists("INCREMENTAL")) INCREMENTAL <- FALSE

pipeline_start <- Sys.time()
message(sprintf("Pipeline started: %s", format(pipeline_start, "%Y-%m-%d %H:%M:%S")))
message(sprintf("Mode: %s", if (INCREMENTAL) "INCREMENTAL" else "FULL"))

# =========================
# HELPERS
# =========================

clean_text <- function(header, desc) {
  header <- as.character(header)
  desc   <- as.character(desc)
  header <- ifelse(is.na(header) | header == "NA", "", header)
  desc   <- ifelse(is.na(desc)   | desc   == "NA", "", desc)
  text   <- str_squish(paste(header, desc))
  text   <- str_replace_all(text, "\\bNA\\b", "")
  str_squish(text)
}

normalize_text <- function(x) {
  x <- tolower(x)
  x <- gsub("-", " ", x)
  x <- gsub("/", " ", x)
  x <- str_replace_all(x, "[^a-z0-9 ]", "")
  x <- str_squish(x)
  x
}

GENERIC_TOKENS <- c(
  "street","st","avenue","av","road","rd",
  "square","center","place","park","parkway","pkwy","sq",
  "ctr","hwy","highway",
  # added: "station" and "bound" are noise in NYC subway alert text
  "station","bound"
)

get_tokens <- function(x) {
  toks <- unique(unlist(str_split(x, "\\s+")))
  toks <- toks[nzchar(toks)]
  toks <- toks[
    nchar(toks) > 1 |
      str_detect(toks, "^[0-9]+$") |
      str_detect(toks, "^[a-z]$")
  ]
  setdiff(toks, GENERIC_TOKENS)
}

# ---- severity from status_label ----
# Takes the pipe-separated status_label string for one update.
# Returns an integer 1-3: worst component wins.

severity_from_status <- function(label) {
  if (is.na(label) || label == "") return(1L)
  parts <- str_split(tolower(label), "\\|")[[1]]
  parts <- str_squish(parts)
  sev <- 1L
  for (p in parts) {
    s <- dplyr::case_when(
      str_detect(p, "suspended|part-suspended") ~ 3L,
      str_detect(p, "severe-delays")            ~ 3L,
      str_detect(p, "reroute|delays|stops-skipped|express-to-local") ~ 2L,
      TRUE                                       ~ 1L
    )
    sev <- max(sev, s)
  }
  sev
}

# ---- status group (Option A display categories) ----
# Maps raw pipe-separated status_label to one of 6 friendly groups.
# Worst component wins when multiple labels are present.

status_group_from_label <- function(label) {
  if (is.na(label) || label == "") return("Notice")
  parts <- str_split(tolower(trimws(label)), "\\|")[[1]]
  parts <- str_squish(parts)
  # priority order: worst first
  if (any(str_detect(parts, "suspended|part-suspended")))          return("Suspended")
  if (any(str_detect(parts, "severe-delays")))                     return("Severe Delays")
  if (any(str_detect(parts, "^delays$|^reroute$")))                return(ifelse(
    any(str_detect(parts, "reroute")), "Reroute", "Delays"))
  if (any(str_detect(parts, "delays")))                            return("Delays")
  if (any(str_detect(parts, "reroute|stops-skipped|express-to-local|boarding-change")))
    return("Reroute")
  if (any(str_detect(parts, "information-outage|special-notice|station-notice")))
    return("Notice")
  return("Notice")
}

# ---- station resolution detection ----
# Returns TRUE if the text is a blanket all-stops-restored signal.
# Used to clear the entire cumulative station set for an event.

is_blanket_resolution <- function(text) {
  # Patterns derived from actual MTA alert corpus.
  # These indicate the incident is fully resolved and all stations
  # are back in service — safe to clear all station dots for this hour.
  #
  # NOTE: "running with delays after" is NOT a resolution —
  # it means residual delays remain. Do not match it here.
  txt <- tolower(text)
  str_detect(txt, paste(c(
    # only match FULL service restoration — not partial (express/local changes)
    "have resumed making (scheduled|regular|all) stops",
    "have resumed (regular|normal|scheduled|full) service",
    "trains are making all (scheduled )?stops",
    "making all scheduled stops",
    "back on (or close to )?schedule",
    "running on or close to schedule",
    "service has been restored",
    "delays have (ended|cleared)",
    "resuming normal service"
    # removed: "have resumed making local/express stops" — these are reroutes not resolutions
    # removed: "have resumed service" alone — too broad, matches partial restorations
  ), collapse = "|"))
}

# Returns stop_ids of stations explicitly resolved in a text update.
# Looks for "resumed at X", "no longer bypassing X", "open at X", etc.
# station_set is a data.table with stop_id and stop_name columns.

resolved_stations <- function(texts, station_set) {
  if (nrow(station_set) == 0) return(character(0))
  
  combined <- paste(tolower(texts), collapse = " ")
  
  # resolution patterns — station name follows the keyword phrase
  # Patterns derived from actual MTA alert corpus.
  # Each captures a station name after the resolution keyword phrase.
  # Group 2 (index [,2]) contains the station name in str_match_all output.
  resolution_patterns <- c(
    # "trains are stopping at X again" — explicit per-station restoration
    "trains are (?:now )?stopping at (.+?) again",
    # "no longer bypassing/skipping X" — explicit per-station restoration
    "no longer (?:bypassing|skipping) (.+?)(?:\\.|,|$)",
    # "now open at X" — explicit per-station restoration
    "(?:station )?(?:is )?now open(?: at)? (.+?)(?:\\.|,|$)"
    # removed: "resumed making express/local stops from X to Y" — reroute, not restoration
    # removed: "resumed service from/between X and Y" — too broad, matches partial changes
  )
  
  resolved_names <- character(0)
  for (pat in resolution_patterns) {
    m <- str_match_all(combined, pat)[[1]]
    if (nrow(m) > 0) {
      # extract all capture groups (cols 2+), flatten, drop NAs
      # this handles patterns with 1 or 2 station captures
      caps <- as.vector(m[, -1, drop = FALSE])
      caps <- caps[!is.na(caps) & nzchar(str_squish(caps))]
      resolved_names <- c(resolved_names, str_squish(caps))
    }
  }
  
  if (length(resolved_names) == 0) return(character(0))
  
  # match resolved names against the current station set
  resolved_ids <- character(0)
  for (rname in resolved_names) {
    rname_norm <- normalize_text(rname)
    matched <- station_set[
      sapply(stop_name, function(sn) {
        str_detect(normalize_text(sn), fixed(rname_norm)) ||
          str_detect(rname_norm, fixed(normalize_text(sn)))
      })
    ]
    if (nrow(matched) > 0) {
      resolved_ids <- c(resolved_ids, matched$stop_id)
    }
  }
  
  unique(resolved_ids)
}

# ---- incident type classification ----
# Applied to update_0 text only (clearest causal language).
# Returns a pipe-separated string of all matching categories,
# with redundant suppressions applied:
#   - trespasser suppresses police/security
#   - cleaning/vandalism suppresses mechanical

all_incident_types <- c(
  "mechanical",
  "signal/switch",
  "medical",
  "police/security",
  "trespasser",
  "track fire/smoke",
  "power issue",
  "maintenance",
  "drawbridge",
  "debris/obstruction",
  "weather",
  "train incident (investigation)",
  "cleaning",
  "vandalism",
  "special event"
)

classify_incident <- function(text) {
  if (is.null(text) || length(text) == 0 || is.na(text)) return("unclassified")
  txt  <- tolower(as.character(text))
  cats <- character(0)
  
  if (str_detect(txt, str_c(c(
    "door (problem|malfunction)",
    "troubleshoot a door",
    "brakes? (activated|applied|malfunction|were activated)",
    "mechanical (problem|issue|failure)",
    "train car (in need|that need|from service)",
    "remove a (vandalized )?train (with|that|in|from|car)",
    "removed a train (with|that|in|from|car|in need)",
    "train unable to move",
    "unable to move a train",
    "work to correct a door",
    "address a door",
    "train.{0,20}brakes (were|have been) activated",
    "in need of repair",
    "stalled train",
    "derailment",
    "electronic gap filler",
    "train.{0,10}brakes automatically activated"
  ), collapse = "|"))) cats <- c(cats, "mechanical")
  
  if (str_detect(txt, str_c(c(
    "signal (problem|malfunction|issue|failure|maintenance)",
    "switch (problem|malfunction|issue|failure|maintenance)",
    "perform (signal|switch) maintenance",
    "conduct (signal|switch) maintenance",
    "unable to move (track )?switches",
    "loss of (signal|communication)",
    "\\brail condition\\b",
    "\\btrack condition\\b",
    "ongoing rail condition"
  ), collapse = "|"))) cats <- c(cats, "signal/switch")
  
  if (str_detect(txt, str_c(c(
    "person in need",
    "someone in need",
    "get (medical help|medical assistance|help for someone)",
    "get (nypd and )?ems",
    "request (ems|medical)",
    "ems (assistance|respond|request|assisted|helped)",
    "sick (customer|passenger|person)",
    "struck by a train",
    "was struck",
    "someone (on|in) a train",
    "help for someone",
    "(passenger|customer) in need of medical assistance",
    "(injured|unconscious) (passenger|customer|person)",
    "(customer|passenger) injury",
    "we (help|helped|get|got) (someone|medical)",
    "medical assistance for someone",
    "we requested medical assistance"
  ), collapse = "|"))) cats <- c(cats, "medical")
  
  if (str_detect(txt, str_c(c(
    "disruptive",
    "nypd",
    "police (investigation|activity|response)",
    "assault",
    "fight",
    "altercation",
    "suspicious (package|item|object|device)",
    "conducts? an investigation",
    "request nypd",
    "unruly (passenger|customer)",
    "\\binvestigation\\b"
  ), collapse = "|"))) cats <- c(cats, "police/security")
  
  if (str_detect(txt, str_c(c(
    "\\bperson on the (track|roadbed|rail)\\b",
    "\\bindividual on the (track|roadbed)\\b",
    "\\bpeople on the track\\b",
    "trespasser",
    "unauthorized person"
  ), collapse = "|"))) cats <- c(cats, "trespasser")
  
  if (str_detect(txt, str_c(c(
    "track fire",
    "\\bfire (near|at|on|between)\\b",
    "smoke (condition|near|at|on|from|in the)",
    "fdny"
  ), collapse = "|"))) cats <- c(cats, "track fire/smoke")
  
  if (str_detect(txt, str_c(c(
    "\\bpower (outage|failure|loss|issue)\\b",
    "loss of (power|third.rail power|3rd rail)",
    "third.rail (problem|issue|failure|power)",
    "investigate a (temporary )?loss of third",
    "restored third.rail power",
    "electrical (problem|issue|failure)"
  ), collapse = "|"))) cats <- c(cats, "power issue")
  
  if (str_detect(txt, str_c(c(
    "(perform|conduct|urgent|scheduled|complete|planned) (track|rail|signal|switch) (maintenance|work|repair|replacement)",
    "track (maintenance|repair|replacement|work)",
    "replace (rails?|ties|track|signals?)",
    "rail replacement",
    "work train",
    "conduct planned work",
    "maintenance (work|crews)",
    "broken rail",
    "crews replaced rails?",
    "repaired? a rail",
    "replace a rail",
    "\\bbroken (switch|track)\\b"
  ), collapse = "|"))) cats <- c(cats, "maintenance")
  
  if (str_detect(txt, str_c(c(
    "south channel bridge",
    "(draw)?bridge (open|raised|opening|swing)",
    "marine traffic",
    "maritime traffic",
    "\\bboats? to pass\\b"
  ), collapse = "|"))) cats <- c(cats, "drawbridge")
  
  if (str_detect(txt, str_c(c(
    "remove debris",
    "debris (on|from|near) the (track|roadbed|platform)",
    "object (on|near) the (track|roadbed)",
    "tire (from|on) the track"
  ), collapse = "|"))) cats <- c(cats, "debris/obstruction")
  
  if (str_detect(txt, str_c(c(
    "\\bflooding?\\b",
    "flood (condition|damage|water)",
    "\\bsnow(fall)?\\b",
    "\\bblizzard\\b",
    "\\bice (condition|on track)\\b",
    "\\bfrozen\\b",
    "\\bhigh winds?\\b",
    "\\bstorm\\b",
    "\\bhurricane\\b",
    "cold weather plan",
    "inclement weather",
    "weather condition",
    "water condition",
    "water main break",
    "tree (on|near) the (track|rail)"
  ), collapse = "|"))) cats <- c(cats, "weather")
  
  if (str_detect(txt, str_c(c(
    "investigate why a train",
    "what caused a train",
    "investigate what (caused|activated)",
    "brakes (activated|were activated)",
    "our crews investigate",
    "investigate the cause of a train",
    "we investigate what activated",
    "train.{0,20}brakes automatically activated"
  ), collapse = "|"))) cats <- c(cats, "train incident (investigation)")
  
  if (str_detect(txt, str_c(c(
    "in need of cleaning",
    "remove a train (car|in need of cleaning)",
    "removed a dirty (car|train)",
    "dirty (car|train)"
  ), collapse = "|"))) cats <- c(cats, "cleaning")
  
  if (str_detect(txt, str_c(c(
    "vandalized train",
    "graffiti",
    "vandalism"
  ), collapse = "|"))) cats <- c(cats, "vandalism")
  
  if (str_detect(txt, str_c(c(
    "event at (yankee|citi|barclays|madison|metlife|arena|stadium)",
    "extra service|additional service",
    "crowd (condition|management)"
  ), collapse = "|"))) cats <- c(cats, "special event")
  
  # suppress redundancies
  if ("cleaning"  %in% cats) cats <- setdiff(cats, "mechanical")
  if ("vandalism" %in% cats) cats <- setdiff(cats, "mechanical")
  
  if (length(cats) == 0) return("unclassified")
  paste(sort(cats), collapse = " | ")
}


# ---- scope classification ----
# "both"       = "between...and" + station preposition
# "segment"    = only "between...and"
# "station"    = only station preposition
# "route_wide" = neither

classify_scope <- function(text) {
  txt         <- tolower(text)
  has_segment <- str_detect(txt, "between .+ and ")
  # " from " omitted — it appears in route descriptors ("running from A to B")
  # not in causal prepositions; " at " and " near " are reliable causal markers
  has_station <- str_detect(txt, " at | near ")
  if (has_segment && has_station) return("both")
  if (has_segment)                return("segment")
  if (has_station)                return("station")
  return("route_wide")
}

# ---- segment bound extraction ----

extract_segment_bounds <- function(text) {
  txt     <- tolower(text)
  matches <- str_match_all(
    txt,
    "between\\s+(.+?)\\s+and\\s+(.+?)(?=\\s+(?:due|because|as a result|while|until|on the|$)|[,.])"
  )[[1]]
  if (nrow(matches) == 0) return(NULL)
  list(
    a         = str_squish(matches[1, 2]),
    b         = str_squish(matches[1, 3]),
    n_pairs   = nrow(matches),
    all_pairs = lapply(seq_len(nrow(matches)), function(i)
      list(a = str_squish(matches[i, 2]), b = str_squish(matches[i, 3])))
  )
}


# =========================
# 1. DOWNLOAD ALERT DATA
# — no status_label filter; all NYCT Subway events
# =========================

# determine cutoff date for incremental mode
if (INCREMENTAL) {
  existing_lines <- qs2::qs_read("data/alerts_lines.qs2", nthreads = 2)
  message(sprintf("existing_lines loaded: %d rows, %s in memory",
                  nrow(existing_lines),
                  format(object.size(existing_lines), units = "MB")))
  last_date      <- max(existing_lines$alert_date, na.rm = TRUE)
  # 2-day buffer catches late-arriving updates on events still open at last run
  cutoff_date    <- last_date - lubridate::days(2)
  cutoff_str     <- format(cutoff_date, "%Y-%m-%dT00:00:00")
  message(sprintf("Incremental mode: fetching from %s (last date: %s)",
                  cutoff_date, last_date))
  
  # also load existing stations for later append. This file is the single
  # largest read in the pipeline (station-level = one row per affected
  # station per hour slice, so it grows much faster than alerts_lines) and
  # is what triggered a std::bad_alloc (out-of-memory) failure once the
  # dataset passed ~4.5M rows. gc() first to release anything still held
  # from the alerts_lines read above, minimizing peak memory before the
  # biggest allocation in the whole script.
  gc(verbose = FALSE)
  existing_stations <- qs2::qs_read("data/alerts_stations.qs2", nthreads = 2)
  message(sprintf("existing_stations loaded: %d rows, %s in memory",
                  nrow(existing_stations),
                  format(object.size(existing_stations), units = "MB")))
  # (No CRS handling needed here — this object only gets used for plain
  # row-filtering and geometry-dropped merging below; the final sf object
  # is rebuilt fresh from scratch in Section 9, see the comment there.)
  
  # event_ids already processed (used to identify updated vs new events)
  existing_event_ids <- unique(existing_lines$event_id)
} else {
  cutoff_str         <- NULL
  existing_event_ids <- character(0)
}

fetch_page <- function(offset = 0, retries = 5) {
  where_clause <- if (!is.null(cutoff_str)) {
    sprintf("agency='NYCT Subway' AND date >= '%s'", cutoff_str)
  } else {
    "agency='NYCT Subway'"
  }
  req <- request("https://data.ny.gov/resource/7kct-peq7.json") %>%
    req_url_query(
      `$where` = where_clause,
      `$order` = "date ASC",
      `$limit` = 1000,
      `$offset` = offset
    ) %>%
    req_retry(max_tries = retries, backoff = ~ 10)  # retry up to 5x with 10s backoff
  
  resp <- req_perform(req)
  jsonlite::fromJSON(resp_body_string(resp))
}

all_chunks <- list()
offset     <- 0
limit      <- 1000

repeat {
  message("Fetching offset: ", offset)
  chunk <- fetch_page(offset)
  if (length(chunk) == 0 || nrow(chunk) == 0) break
  all_chunks[[length(all_chunks) + 1]] <- chunk
  if (nrow(chunk) < limit) break
  offset <- offset + limit
}

raw <- data.table::rbindlist(all_chunks, fill = TRUE)
message(sprintf("Fetched %d raw rows", nrow(raw)))


# =========================
# 2. PARSE DATETIME + CLEAN RAW
# =========================

parse_dt <- function(x) {
  x <- as.character(x)
  x <- str_replace(x, "T", " ")
  x <- str_replace(x, "\\.\\d+$", "")
  ymd_hms(x, tz = "America/New_York", quiet = TRUE)
}

raw[, CreatedTime := parse_dt(date)]
raw <- raw[!is.na(CreatedTime)]

# ensure key columns are clean
raw[, `:=`(
  event_id       = as.character(event_id),
  alert_id       = as.character(alert_id),
  update_number  = as.integer(update_number),
  status_label   = as.character(status_label),
  affected       = as.character(affected),
  text           = mapply(clean_text, header, description)
)]

# pre-compute severity per alert_id row
raw[, sev := as.integer(sapply(status_label, severity_from_status))]

# consolidate express/local variants
raw[, affected := str_replace_all(affected, "\\b7X\\b", "7")]
raw[, affected := str_replace_all(affected, "\\bFX\\b", "F")]
raw[, affected := str_replace_all(affected, "\\b6X\\b", "6")]

# valid NYC subway routes — filters out bus routes and agency leakage
valid_routes <- c(
  "1","2","3","4","5","6","7",
  "A","B","C","D","E","F","FS",
  "G","GS","H","J","L","M","N",
  "Q","R","SI","W","Z"
)

# keep only alert rows where at least one affected route is a valid subway route
raw[, has_valid := any(
  toupper(str_squish(unlist(str_split(affected, "\\|")))) %in% valid_routes
), by = alert_id]

raw <- raw[has_valid == TRUE]
raw[, has_valid := NULL]

message(sprintf("After route filter: %d rows, %d events",
                nrow(raw), uniqueN(raw$event_id)))

setkey(raw, event_id, update_number)

# in incremental mode: split into truly new vs updated events
# updated events need their old slices removed before reprocessing
if (INCREMENTAL && nrow(raw) > 0) {
  new_event_ids     <- unique(raw$event_id)
  updated_event_ids <- intersect(new_event_ids, existing_event_ids)
  truly_new_ids     <- setdiff(new_event_ids,   existing_event_ids)
  
  message(sprintf("New events: %d | Updated events: %d",
                  length(truly_new_ids), length(updated_event_ids)))
  
  # remove old slices for updated events — will be fully reprocessed
  if (length(updated_event_ids) > 0) {
    existing_lines    <- existing_lines[!event_id %in% updated_event_ids]
    # existing_stations is a data.frame/sf object (carries geometry), not a
    # data.table — needs the explicit trailing comma for row-filtering.
    # Without it, single-bracket indexing selects COLUMNS by position,
    # which is what caused "undefined columns selected" here.
    existing_stations <- existing_stations[
      !existing_stations$event_id %in% updated_event_ids,
    ]
  }
}

# Park existing_lines/existing_stations to disk and drop them from memory
# before the parallel-processing section below. process_one_event_lines,
# classify_incident, and status_group_from_label get shipped to future_lapply
# workers, which requires R to serialize their ENTIRE enclosing environment —
# not just the specific values they reference. Any large object merely bound
# in that same scope (like the full existing historical dataset) gets swept
# along for the ride, and that export keeps growing every month as history
# accumulates. That's what caused the future.globals.maxSize errors. Parking
# these to a temp file and reloading them only when Section 9 actually needs
# them (after all future_lapply calls are done) keeps them out of the closure
# entirely, regardless of how large history eventually gets.
if (INCREMENTAL) {
  qs2::qs_save(existing_lines,    "data/.tmp_existing_lines.qs2")
  qs2::qs_save(existing_stations, "data/.tmp_existing_stations.qs2")
  rm(existing_lines, existing_stations)
  gc()
}


# =========================
# 3. LOAD GTFS
# =========================

gtfs <- read_gtfs("gtfs_subway.zip")


# =========================
# 4. CLEAN STOPS + TOKEN INDEX
# =========================

station_stopwords <- c(
  "sq","square","blvd","pl","park",
  "center","terminal","parkway","pkwy",
  "highway","hwy"
)

stops <- gtfs$stops %>%
  transmute(
    stop_id,
    stop_name,
    stop_lat,
    stop_lon,
    stop_clean = str_remove_all(tolower(stop_name), " station")
  )

stops <- as.data.table(stops)

token_index <- list()
for (i in seq_len(nrow(stops))) {
  toks <- unique(get_tokens(normalize_text(stops$stop_name[i])))
  for (tok in toks) {
    token_index[[tok]] <- unique(c(token_index[[tok]], i))
  }
}

stops$match_tokens <- lapply(stops$stop_name, function(x) {
  get_tokens(normalize_text(x))
})

stops_sf <- st_as_sf(stops, coords = c("stop_lon","stop_lat"), crs = 4326, remove = FALSE)
stops_sf <- stops_sf %>%
  mutate(stop_key = str_squish(str_replace_all(tolower(stop_name), "[^a-z0-9 ]", "")))

stops_sf$stop_tokens <- lapply(stops_sf$stop_clean, function(x) {
  tokens <- unique(str_split(x, "\\W+")[[1]])
  tokens[nchar(tokens) > 2 & !(tokens %in% station_stopwords)]
})

extract_stations <- function(text) {
  txt        <- normalize_text(text)
  txt_tokens <- get_tokens(txt)
  idx        <- unique(unlist(token_index[txt_tokens]))
  idx        <- idx[!is.na(idx)]
  if (length(idx) == 0) return(NULL)
  
  candidate_stops <- stops[idx, ]
  keep <- sapply(seq_len(nrow(candidate_stops)), function(i) {
    stop_norm   <- normalize_text(candidate_stops$stop_name[i])
    st_tokens   <- candidate_stops$match_tokens[[i]]
    overlap     <- intersect(st_tokens, txt_tokens)
    exact_match <- str_detect(txt, fixed(stop_norm))
    # if ALL overlapping tokens are purely numeric, require exact match
    # numbers alone are too promiscuous (e.g. "B83 bus" matching "83 St")
    all_numeric <- length(overlap) > 0 && all(str_detect(overlap, "^[0-9]+$"))
    token_match <- length(overlap) >= 2 && !all_numeric
    exact_match || token_match
  })
  
  out <- candidate_stops[keep, .(stop_id, stop_name)]
  if (nrow(out) == 0) return(NULL)
  out <- unique(out)
  
  # expand to all platform variants (N/S suffixes, different line stop_ids)
  # e.g. Atlantic Av-Barclays Ctr has stop_ids 235, R31, D24 across lines
  # pull matched names into a plain vector first to avoid data.table scoping issues
  matched_names <- out$stop_name
  all_variants  <- stops[stop_name %in% matched_names, .(stop_id, stop_name)]
  unique(all_variants)
}

# =========================
# 5. ROUTE GEOMETRY (STORE ONCE)
# =========================

shapes <- gtfs$shapes %>%
  arrange(shape_id, shape_pt_sequence) %>%
  group_by(shape_id) %>%
  summarise(coords = list(cbind(shape_pt_lon, shape_pt_lat)), .groups = "drop") %>%
  mutate(geometry = lapply(coords, function(.x) {
    .x <- .x[complete.cases(.x), , drop = FALSE]
    if (nrow(.x) < 2) return(NULL)
    st_linestring(as.matrix(.x))
  })) %>%
  filter(!sapply(geometry, is.null)) %>%
  st_as_sf(sf_column_name = "geometry", crs = 4326)

route_shapes <- gtfs$trips %>%
  inner_join(gtfs$routes, by = "route_id") %>%
  mutate(route_short_name = str_extract(route_short_name, "^[A-Z0-9]+")) %>%
  distinct(route_id, route_short_name, shape_id)

route_geom_lookup <- route_shapes %>%
  inner_join(shapes, by = "shape_id") %>%
  st_as_sf() %>%
  st_transform(32618) %>%
  group_by(route_short_name) %>%
  summarise(geometry = st_union(geometry), .groups = "drop") %>%
  st_transform(4326)

route_buffer_lookup <- route_geom_lookup %>%
  st_transform(32618) %>%
  st_buffer(250) %>%
  st_transform(4326)


# =========================
# 6. ROUTE-STATION LOOKUP + STOP SEQUENCE INDEX
# =========================

route_station_lookup <- gtfs$stop_times %>%
  inner_join(gtfs$trips %>% select(trip_id, route_id), by = "trip_id") %>%
  inner_join(gtfs$routes %>% select(route_id, route_short_name), by = "route_id") %>%
  distinct(route_short_name, stop_id) %>%
  inner_join(stops, by = "stop_id") %>%
  mutate(stop_clean = str_remove_all(tolower(stop_name), " station"))

route_station_lookup <- as.data.table(route_station_lookup)

route_station_lookup$stop_tokens <- lapply(route_station_lookup$stop_clean, function(x) {
  tokens <- unique(str_split(x, "\\W+")[[1]])
  tokens[nchar(tokens) > 2 & !(tokens %in% station_stopwords)]
})

route_station_lookup <- route_station_lookup %>%
  mutate(stop_key = str_squish(str_replace_all(tolower(stop_name), "[^a-z0-9 ]", "")))

route_index <- split(route_station_lookup, route_station_lookup$route_short_name)

stop_sequence_index <- gtfs$stop_times %>%
  inner_join(gtfs$trips %>% select(trip_id, route_id, direction_id), by = "trip_id") %>%
  inner_join(gtfs$routes %>% select(route_id, route_short_name), by = "route_id") %>%
  group_by(route_short_name, direction_id, trip_id) %>%
  mutate(n_stops = n()) %>%
  ungroup() %>%
  group_by(route_short_name, direction_id) %>%
  # pick the representative trip with the most stops per direction
  filter(trip_id == trip_id[which.max(n_stops)][1]) %>%
  ungroup() %>%
  select(route_short_name, direction_id, stop_id, stop_sequence) %>%
  rename(min_seq = stop_sequence) %>%
  inner_join(stops %>% select(stop_id, stop_name, stop_lat, stop_lon), by = "stop_id") %>%
  as.data.table()

get_segment_stops <- function(route, bound_a, bound_b, stop_seq_index) {
  a_norm <- normalize_text(bound_a)
  b_norm <- normalize_text(bound_b)
  
  best_result <- NULL
  best_len    <- Inf
  
  # try each direction separately — picks the one with the shortest segment
  for (dir in c(0L, 1L)) {
    route_stops <- stop_seq_index[
      route_short_name == route & direction_id == dir
    ][order(min_seq)]
    if (nrow(route_stops) == 0) next
    
    names_norm <- normalize_text(route_stops$stop_name)
    idx_a      <- which(str_detect(names_norm, fixed(a_norm)))
    idx_b      <- which(str_detect(names_norm, fixed(b_norm)))
    if (length(idx_a) == 0 || length(idx_b) == 0) next
    
    # within this direction, pick the closest pair of occurrences
    for (ia in idx_a) {
      for (ib in idx_b) {
        lo  <- min(ia, ib)
        hi  <- max(ia, ib)
        len <- hi - lo
        if (len < best_len) {
          best_len    <- len
          best_result <- route_stops[lo:hi]
        }
      }
    }
  }
  
  best_result
}



# =========================
# 7. BUILD EVENT-HOUR SLICES
# =========================

parse_routes <- function(affected_vec) {
  routes <- toupper(str_squish(unlist(str_split(affected_vec, "\\|"))))
  sort(unique(routes[nzchar(routes)]))
}

event_ids <- unique(raw$event_id)
message(sprintf("Building alerts_lines (%d events)...", length(event_ids)))

# set up parallel workers after all functions/data are defined
# limit to 6 workers to avoid out-of-memory on Windows
# each worker gets its own R session with a copy of all exported objects
n_workers <- min(6L, max(1L, parallel::detectCores() - 2L))

# The helper functions below (process_one_event_lines, classify_incident,
# status_group_from_label, etc.) are defined in this same top-level scope as
# `raw` (the full fetched dataset). future_lapply has to export each
# function's entire enclosing environment to the workers, which means `raw`
# gets carried along even though the functions don't reference it directly.
# As the dataset grows month over month this export keeps growing too, so we
# raise future's default 500 MiB safety cap rather than hard-code a number
# that will eventually be too small again: give it 3x headroom over what's
# needed right now.
options(future.globals.maxSize = 8 * 1024^3)  # 8 GiB

plan(multisession, workers = n_workers)
message(sprintf("Using %d parallel workers", n_workers))

process_one_event_lines <- function(eid) {
  ev <- raw[event_id == eid][order(update_number)]
  if (nrow(ev) == 0) return(NULL)
  
  t_start       <- min(ev$CreatedTime)
  t_end         <- max(ev$CreatedTime)
  duration_mins <- as.numeric(difftime(t_end, t_start, units = "mins"))
  n_updates     <- nrow(ev)
  text_u0       <- ev[update_number == min(update_number), text][1]
  incident_type <- classify_incident(text_u0)
  
  h_start <- floor_date(t_start, "hour")
  h_end   <- floor_date(t_end,   "hour")
  hours   <- seq(h_start, h_end, by = "hour")
  
  results_list <- list()
  
  for (h in hours) {
    h      <- as.POSIXct(h, tz = "America/New_York", origin = "1970-01-01")
    h_next <- h + 3600
    
    ev_cumul  <- ev[CreatedTime <  h_next]
    ev_within <- ev[CreatedTime >= h & CreatedTime < h_next]
    if (nrow(ev_cumul) == 0) next
    
    routes <- parse_routes(ev_cumul$affected)
    if (length(routes) == 0) next
    
    if (nrow(ev_within) > 0) {
      sev        <- max(ev_within$sev)
      status_lbl <- ev_within[which.max(ev_within$sev), status_label][1]
      latest_text <- ev_within[which.max(ev_within$update_number), text]
    } else {
      sev         <- ev_cumul[nrow(ev_cumul), sev]
      status_lbl  <- ev_cumul[nrow(ev_cumul), status_label]
      latest_text <- ev_cumul[nrow(ev_cumul), text]
    }
    
    is_continuation <- (h > floor_date(t_start, "hour"))
    if (is_continuation) latest_text <- paste0("\U0001f501 Ongoing: ", latest_text)
    
    results_list[[length(results_list) + 1]] <- data.table(
      event_id        = eid,
      alert_date      = as.Date(h),
      alert_hour      = hour(h),
      route           = routes,
      severity        = sev,
      status_label    = status_lbl,
      status_group    = status_group_from_label(status_lbl),
      incident_type   = incident_type,
      text            = latest_text,
      is_continuation = is_continuation,
      duration_mins   = round(duration_mins, 1),
      n_updates       = n_updates
    )
  }
  
  if (length(results_list) == 0) return(NULL)
  data.table::rbindlist(results_list, fill = TRUE)
}

# chunk events into batches to reduce scheduling overhead and peak memory
chunk_size <- ceiling(length(event_ids) / n_workers)
event_chunks <- split(event_ids, ceiling(seq_along(event_ids) / chunk_size))

process_chunk_lines <- function(ids) {
  rbindlist(lapply(ids, process_one_event_lines), fill = TRUE)
}
chunk_results <- future_lapply(event_chunks, process_chunk_lines)
lines_results <- list(rbindlist(chunk_results, fill = TRUE))
lines_flat    <- lines_results[[1]]

# routes already expanded to one row each inside process_one_event_lines
alerts_lines <- unique(lines_flat, by = c("event_id","alert_date","alert_hour","route"))
setkey(alerts_lines, alert_date, route, severity)


# =========================
# 8. BUILD ALERT-STATION TABLE
# =========================

message(sprintf("Building alerts_stations (%d events, %d workers)...", length(event_ids), n_workers))

process_one_event_stations <- function(eid) {
  ev <- raw[event_id == eid][order(update_number)]
  if (nrow(ev) == 0) return(NULL)
  
  t_start <- min(ev$CreatedTime)
  t_end   <- max(ev$CreatedTime)
  h_start <- floor_date(t_start, "hour")
  h_end   <- floor_date(t_end,   "hour")
  hours   <- seq(h_start, h_end, by = "hour")
  
  text_u0       <- ev[update_number == min(update_number), text][1]
  scope         <- classify_scope(text_u0)
  incident_type <- classify_incident(text_u0)
  
  if (scope == "route_wide") return(NULL)
  
  # extract stations once from text_u0 — same for all hours
  base_station_match <- NULL
  base_segment_match <- NULL
  
  if (scope == "station") {
    sm <- extract_stations(text_u0)
    if (!is.null(sm) && nrow(sm) > 0) {
      base_station_match <- sm
    }
  }
  
  if (scope %in% c("segment", "both")) {
    bounds <- extract_segment_bounds(text_u0)
    if (!is.null(bounds)) {
      base_segment_match <- bounds
    }
    if (scope == "both") {
      sm <- extract_stations(text_u0)
      if (!is.null(sm) && nrow(sm) > 0) {
        base_station_match <- sm
      }
    }
  }
  
  results_list <- list()
  
  for (h in hours) {
    h      <- as.POSIXct(h, tz = "America/New_York", origin = "1970-01-01")
    h_next <- h + 3600
    
    ev_cumul  <- ev[CreatedTime <  h_next]
    ev_within <- ev[CreatedTime >= h & CreatedTime < h_next]
    if (nrow(ev_cumul) == 0) next
    
    routes <- parse_routes(ev_cumul$affected)
    if (length(routes) == 0) next
    
    sev <- if (nrow(ev_within) > 0) max(ev_within$sev) else ev_cumul[nrow(ev_cumul), sev]
    
    if (nrow(ev_within) > 0 && any(sapply(ev_within$text, is_blanket_resolution))) next
    
    if (nrow(ev_within) > 0) {
      latest_text <- ev_within[which.max(update_number), text]
    } else {
      latest_text <- ev_cumul[nrow(ev_cumul), text]
    }
    is_continuation <- (h > floor_date(t_start, "hour"))
    if (is_continuation) latest_text <- paste0("\U0001f501 Ongoing: ", latest_text)
    
    station_match <- NULL
    
    # ---- SEGMENT ----
    if (scope == "segment" && !is.null(base_segment_match)) {
      station_match <- rbindlist(lapply(routes, function(r) {
        seg <- get_segment_stops(r, base_segment_match$a, base_segment_match$b, stop_sequence_index)
        if (is.null(seg)) return(NULL)
        seg[, `:=`(route_short_name = r, is_causal = FALSE)]
      }), fill = TRUE)
    }
    
    # ---- STATION ----
    if (scope == "station" && !is.null(base_station_match)) {
      sm <- route_station_lookup[base_station_match, on = .(stop_id), nomatch = 0][
        route_short_name %in% routes]
      if (nrow(sm) > 0) { sm[, is_causal := TRUE]; station_match <- sm }
    }
    
    # ---- BOTH ----
    if (scope == "both") {
      seg_match <- NULL
      if (!is.null(base_segment_match)) {
        seg_match <- rbindlist(lapply(routes, function(r) {
          seg <- get_segment_stops(r, base_segment_match$a, base_segment_match$b, stop_sequence_index)
          if (is.null(seg)) return(NULL)
          seg[, `:=`(route_short_name = r, is_causal = FALSE)]
        }), fill = TRUE)
      }
      causal_match <- NULL
      if (!is.null(base_station_match)) {
        cm <- route_station_lookup[base_station_match, on = .(stop_id), nomatch = 0][
          route_short_name %in% routes]
        if (nrow(cm) > 0) { cm[, is_causal := TRUE]; causal_match <- cm }
      }
      parts <- list(seg_match, causal_match)
      parts <- parts[!sapply(parts, function(x) is.null(x) || nrow(x) == 0)]
      if (length(parts) > 0) {
        station_match <- rbindlist(parts, fill = TRUE)
        station_match <- station_match[order(-is_causal)][
          !duplicated(paste(stop_id, route_short_name))]
      }
    }
    
    if (is.null(station_match) || nrow(station_match) == 0) next
    
    # dedup by stop_name + route — remove platform variant duplicates
    station_match <- station_match[order(-is_causal)]
    station_match <- station_match[!duplicated(paste(stop_name, route_short_name))]
    
    # resolve explicitly resolved stations
    if (nrow(ev_within) > 0) {
      resolved_ids <- resolved_stations(ev_within$text, station_match)
      if (length(resolved_ids) > 0) {
        station_match <- station_match[!stop_id %in% resolved_ids]
      }
    }
    
    if (is.null(station_match) || nrow(station_match) == 0) next
    
    station_match[, `:=`(
      event_id        = eid,
      alert_date      = as.Date(h),
      alert_hour      = hour(h),
      severity        = sev,
      incident_type   = incident_type,
      text            = latest_text,
      is_continuation = is_continuation
    )]
    
    results_list[[length(results_list) + 1]] <- station_match
  }
  
  if (length(results_list) == 0) return(NULL)
  data.table::rbindlist(results_list, fill = TRUE)
}

process_chunk_stations <- function(ids) {
  rbindlist(lapply(ids, process_one_event_stations), fill = TRUE)
}
chunk_results_s <- future_lapply(event_chunks, process_chunk_stations)
station_results <- list(rbindlist(chunk_results_s, fill = TRUE))
alerts_stations <- station_results[[1]]

# =========================
# 9. ADD GEOMETRY + SAVE
# =========================

# section 9 st_as_sf prep — whitelist only known scalar column types
alerts_stations <- as.data.table(alerts_stations)

# remove any column that is not a simple scalar type
bad_cols <- names(alerts_stations)[!sapply(alerts_stations, function(x)
  is.numeric(x) || is.character(x) || is.logical(x) ||
    inherits(x, "Date") || inherits(x, "POSIXct") || inherits(x, "integer")
)]
if (length(bad_cols) > 0) {
  message("Removing non-scalar columns before st_as_sf: ", paste(bad_cols, collapse = ", "))
  alerts_stations[, (bad_cols) := NULL]
}

alerts_stations[, stop_lat := as.numeric(stop_lat)]
alerts_stations[, stop_lon := as.numeric(stop_lon)]
alerts_stations <- alerts_stations[!is.na(stop_lat) & !is.na(stop_lon)]
message(sprintf("alerts_stations ready for st_as_sf: %d rows, %d cols", 
                nrow(alerts_stations), ncol(alerts_stations)))
message("Column classes: ", paste(sapply(alerts_stations, function(x) class(x)[1]), collapse=", "))

alerts_stations <- st_as_sf(
  as.data.frame(alerts_stations),
  coords = c("stop_lon", "stop_lat"),
  crs    = 4326,
  remove = FALSE
)

if (INCREMENTAL) {
  # reload the historical data parked to disk before the parallel-processing
  # section above (kept it out of future_lapply's closure export — see the
  # comment where these were parked, right after the "remove old slices"
  # step earlier in this script)
  gc(verbose = FALSE)
  existing_lines    <- qs2::qs_read("data/.tmp_existing_lines.qs2", nthreads = 2)
  existing_stations <- qs2::qs_read("data/.tmp_existing_stations.qs2", nthreads = 2)
  message(sprintf("Reloaded for append: existing_lines %s | existing_stations %s",
                  format(object.size(existing_lines), units = "MB"),
                  format(object.size(existing_stations), units = "MB")))

  # append new/updated slices to existing data
  alerts_lines_out <- rbindlist(
    list(as.data.table(existing_lines), alerts_lines),
    fill = TRUE
  )
  alerts_lines_out <- unique(
    alerts_lines_out,
    by = c("event_id", "alert_date", "alert_hour", "route")
  )
  setkey(alerts_lines_out, alert_date, route, severity)

  # Stations: merge and dedup as PLAIN data (no sf/geometry involved) rather
  # than rbind()-ing two sf objects together. Every st_as_sf() call in this
  # script uses remove = FALSE, so stop_lon/stop_lat always survive as plain
  # numeric columns alongside the geometry column — which means we don't
  # need the geometry at all for merging. This sidesteps a CRS mismatch
  # between existing_stations and alerts_stations that kept surfacing even
  # after re-tagging both as EPSG:4326 (their $input labels matched exactly,
  # but sf's rbind still flagged them as different — likely a deeper WKT-level
  # discrepancy from the qs2 save/reload round-trip that re-tagging the label
  # doesn't fix). Building exactly one fresh sf object at the end from a
  # single st_as_sf() call guarantees a single, internally-consistent CRS,
  # instead of trying to reconcile two independently-created ones.
  existing_stations_df <- as.data.table(sf::st_drop_geometry(existing_stations))
  alerts_stations_df   <- as.data.table(sf::st_drop_geometry(alerts_stations))

  stations_combined_df <- rbindlist(
    list(existing_stations_df, alerts_stations_df),
    fill = TRUE
  )
  stations_combined_df <- stations_combined_df[
    !duplicated(paste(event_id, alert_date, alert_hour, stop_id, route_short_name))
  ]

  alerts_stations_out <- sf::st_as_sf(
    stations_combined_df,
    coords = c("stop_lon", "stop_lat"),
    crs    = 4326,
    remove = FALSE
  )

  message(sprintf(
    "Appended: alerts_lines %d -> %d rows | alerts_stations %d -> %d rows",
    nrow(existing_lines),    nrow(alerts_lines_out),
    nrow(existing_stations), nrow(alerts_stations_out)
  ))

  # clean up the parked temp files now that they've served their purpose
  file.remove("data/.tmp_existing_lines.qs2", "data/.tmp_existing_stations.qs2")
  
  qs2::qs_save(alerts_lines_out,    "data/alerts_lines.qs2")
  qs2::qs_save(alerts_stations_out, "data/alerts_stations.qs2")
  
  # flat versions for app loading
  qs2::qs_save(as.data.table(alerts_lines_out),                        "data/alerts_lines_flat.qs2")
  qs2::qs_save(as.data.table(st_drop_geometry(alerts_stations_out)),   "data/alerts_stations_flat.qs2")
} else {
  # save alerts_lines and routes only
  # alerts_stations stays as plain data.table — section 12 merges, deduplicates,
  # and saves everything including flat files
  qs2::qs_save(alerts_lines, "data/alerts_lines.qs2")
  
  # save simplified route geometries
  # route_geom_lookup is an sf data frame — simplify directly then extract geometry
  rgl_simplified <- st_simplify(route_geom_lookup, dTolerance = 0.0001, preserveTopology = TRUE)
  route_geom_sfc <- st_geometry(rgl_simplified)
  names(route_geom_sfc) <- rgl_simplified$route_short_name
  qs2::qs_save(route_geom_sfc, "data/routes.qs2")
  
  # convert to plain data.table for section 12 merge
  alerts_stations <- as.data.table(st_drop_geometry(alerts_stations))
  message(sprintf("alerts_stations (2020+): %d rows, section 12 will dedup and save", nrow(alerts_stations)))
}


# =========================
# 12. PROCESS 2012-2020 HISTORICAL DATA
# =========================
# Different data model from 2020+ dataset:
#   - No event_id / update_number — uses status_id
#   - Multiple rows per status_id are SIMULTANEOUS (same timestamp)
#     representing parallel updates (e.g. opening + closing alert)
#   - No hourly expansion — one event = one alert_date x alert_hour slice
#   - Duration is unknown (all timestamps within a status_id are identical)
#   - is_continuation is always FALSE
#   - Use opening row text for station extraction and incident classification
#   - Agency field is "Subway" not "NYCT Subway"
#
# Only runs on a FULL pipeline run. In INCREMENTAL mode this is skipped —
# section 9 already appended the new/updated slices onto the existing
# (historical-inclusive) alerts_lines.qs2 / alerts_stations.qs2, so re-running
# this section would overwrite that with a merge that's missing the
# incremental update (it only has access to the newly-fetched slice, not the
# full appended dataset).

if (!INCREMENTAL) {

message("Loading 2012-2020 historical data from CSV...")

# download the full CSV from:
# https://data.ny.gov/Transportation/MTA-Service-Alerts-2012-2020/3h5b-5ktz
# and place it at the path below
raw_hist <- data.table::fread(
  "data/MTA_Service_Alerts_2012_2020.csv",
  colClasses = "character"  # read all as character to avoid type coercion
)

# standardise column names to snake_case (fread preserves original names)
setnames(raw_hist,
         old = c("Status ID", "Date", "Agency", "Status Label", "Affected", "Header", "Description"),
         new = c("status_id", "date",  "agency", "status_label", "affected", "header", "description")
)

# keep only Subway agency rows
raw_hist <- raw_hist[agency == "Subway"]
message(sprintf("Loaded %d historical rows", nrow(raw_hist)))

# ---- clean historical raw ----
# historical CSV uses US format: "06/05/2015 02:08:56 PM"
# parse_dt handles ISO format only, so use a separate parser here
parse_dt_hist <- function(x) {
  x <- as.character(x)
  # try US 12-hour format first, then ISO as fallback
  parsed <- mdy_hms(x, tz = "America/New_York", quiet = TRUE)
  # fallback for any rows already in ISO format
  na_idx <- is.na(parsed)
  if (any(na_idx)) parsed[na_idx] <- parse_dt(x[na_idx])
  parsed
}

raw_hist[, CreatedTime := parse_dt_hist(date)]
raw_hist <- raw_hist[!is.na(CreatedTime)]

raw_hist[, `:=`(
  status_id    = as.character(status_id),
  status_label = as.character(status_label),
  affected     = as.character(affected),
  text         = mapply(clean_text, header, description)
)]

# consolidate variant routes and legacy route names
raw_hist[, affected := str_replace_all(affected, "\\b7X\\b", "7")]
raw_hist[, affected := str_replace_all(affected, "\\bFX\\b", "F")]
raw_hist[, affected := str_replace_all(affected, "\\b6X\\b", "6")]
raw_hist[, affected := str_replace_all(affected, "Franklin Av Shuttle", "FS")]
raw_hist[, affected := str_replace_all(affected, "42 St Shuttle",       "GS")]

# filter to valid subway routes
raw_hist[, has_valid := any(
  toupper(str_squish(unlist(str_split(affected, "\\|")))) %in% valid_routes
), by = status_id]
raw_hist <- raw_hist[has_valid == TRUE]
raw_hist[, has_valid := NULL]

# severity from status_label (simpler taxonomy in historical data)
raw_hist[, sev := as.integer(sapply(status_label, severity_from_status))]

setkey(raw_hist, status_id, CreatedTime)

# ---- classify opening vs closing rows ----
# opening rows have causal language; closing rows say "has resumed" etc.
# use opening row for station extraction and incident classification

raw_hist[, is_closing := str_detect(
  tolower(text),
  "has resumed|following an earlier|residual delays|service restored|back on or close|trains are back"
)]

# ---- build alerts_lines_hist via DuckDB ----
# DuckDB handles the aggregation per status_id much faster than R loops
message("Building alerts_lines_hist via DuckDB...")

con <- duckdb::dbConnect(duckdb::duckdb(), dbdir = ":memory:")

# register raw_hist as a DuckDB view
duckdb::duckdb_register(con, "raw_hist_tbl", as.data.frame(raw_hist))

# aggregate per status_id: max severity, first timestamp, all affected routes
hist_agg <- DBI::dbGetQuery(con, "
  SELECT
    a.status_id,
    MIN(a.CreatedTime)        AS t_event,
    MAX(a.sev)                AS severity,
    STRING_AGG(a.affected, '|') AS affected_all,
    COUNT(*)                  AS n_updates,
    -- opening row text: first non-closing text per status_id
    (SELECT b.text
     FROM raw_hist_tbl b
     WHERE b.status_id = a.status_id
       AND b.is_closing = false
     ORDER BY b.CreatedTime
     LIMIT 1)                 AS popup_text,
    (SELECT b.status_label
     FROM raw_hist_tbl b
     WHERE b.status_id = a.status_id
       AND b.is_closing = false
     ORDER BY b.CreatedTime
     LIMIT 1)                 AS status_label
  FROM raw_hist_tbl a
  GROUP BY a.status_id
")

duckdb::duckdb_unregister(con, "raw_hist_tbl")
duckdb::dbDisconnect(con, shutdown = TRUE)

hist_agg <- as.data.table(hist_agg)
hist_agg[, t_event := as.POSIXct(t_event, tz = "America/New_York")]

# parse routes and classify in R (DuckDB can't do this)
message(sprintf("Expanding %d historical events...", nrow(hist_agg)))

hist_lines_list <- lapply(seq_len(nrow(hist_agg)), function(i) {
  row     <- hist_agg[i]
  routes  <- parse_routes(strsplit(row$affected_all, "\\|")[[1]])
  routes  <- routes[routes %in% valid_routes]
  if (length(routes) == 0) return(NULL)
  
  popup_text    <- if (is.na(row$popup_text) || is.null(row$popup_text)) {
    if (!is.na(row$status_label) && !is.null(row$status_label)) row$status_label else ""
  } else row$popup_text
  incident_type <- classify_incident(popup_text)
  status_lbl    <- if (is.na(row$status_label) || is.null(row$status_label)) "" else row$status_label
  
  data.table(
    event_id        = row$status_id,
    alert_date      = as.Date(row$t_event),
    alert_hour      = hour(row$t_event),
    route           = routes,
    severity        = as.integer(row$severity),
    status_label    = status_lbl,
    status_group    = status_group_from_label(status_lbl),
    incident_type   = incident_type,
    text            = popup_text,
    is_continuation = FALSE,
    duration_mins   = NA_real_,
    n_updates       = as.integer(row$n_updates),
    source          = "historical"
  )
})

alerts_lines_hist <- rbindlist(lapply(hist_lines_list, function(x) {
  if (is.null(x)) return(NULL)
  if (length(x$route) == 1) return(x)
  rbindlist(lapply(x$route, function(r) { y <- copy(x); y$route <- r; y }))
}), fill = TRUE)

alerts_lines_hist <- alerts_lines_hist[!is.null(route) & nzchar(route)]

message("Distinct route values in historical data:")
message(paste(sort(unique(alerts_lines_hist$route)), collapse = ", "))
alerts_lines_hist <- alerts_lines_hist[route %in% valid_routes]
message(sprintf("alerts_lines_hist: %d rows", nrow(alerts_lines_hist)))

# event ids for station extraction loop
hist_event_ids <- unique(raw_hist$status_id)


# ---- build alerts_stations_hist ----
message(sprintf("Building alerts_stations_hist (%d events, %d workers)...",
                length(hist_event_ids), n_workers))

process_one_hist_station <- function(sid) {
  ev <- raw_hist[status_id == sid]
  if (nrow(ev) == 0) return(NULL)
  
  routes <- parse_routes(ev$affected)
  routes <- routes[routes %in% valid_routes]
  if (length(routes) == 0) return(NULL)
  
  sev     <- max(ev$sev)
  t_event <- ev$CreatedTime[1]
  
  opening <- ev[is_closing == FALSE]
  text_for_stations <- if (nrow(opening) > 0) {
    paste(opening$text, collapse = " ")
  } else {
    paste(ev$text, collapse = " ")
  }
  
  incident_type <- classify_incident(
    if (nrow(opening) > 0) opening$text[1] else ev$text[1]
  )
  popup_text <- if (nrow(opening) > 0) opening$text[1] else ev$text[1]
  
  scope <- classify_scope(text_for_stations)
  if (scope == "route_wide") return(NULL)
  
  station_match <- NULL
  bounds <- if (scope %in% c("segment", "both")) extract_segment_bounds(text_for_stations) else NULL
  
  if (scope == "segment" && !is.null(bounds)) {
    station_match <- rbindlist(lapply(routes, function(r) {
      seg <- get_segment_stops(r, bounds$a, bounds$b, stop_sequence_index)
      if (is.null(seg)) return(NULL)
      seg[, `:=`(route_short_name = r, is_causal = FALSE)]
    }), fill = TRUE)
  }
  
  if (scope == "station") {
    sm <- extract_stations(text_for_stations)
    if (!is.null(sm) && nrow(sm) > 0) {
      sm <- route_station_lookup[sm, on = .(stop_id), nomatch = 0][route_short_name %in% routes]
      if (nrow(sm) > 0) { sm[, is_causal := TRUE]; station_match <- sm }
    }
  }
  
  if (scope == "both") {
    seg_match <- NULL
    if (!is.null(bounds)) {
      seg_match <- rbindlist(lapply(routes, function(r) {
        seg <- get_segment_stops(r, bounds$a, bounds$b, stop_sequence_index)
        if (is.null(seg)) return(NULL)
        seg[, `:=`(route_short_name = r, is_causal = FALSE)]
      }), fill = TRUE)
    }
    causal_match <- NULL
    sm <- extract_stations(text_for_stations)
    if (!is.null(sm) && nrow(sm) > 0) {
      sm <- route_station_lookup[sm, on = .(stop_id), nomatch = 0][route_short_name %in% routes]
      if (nrow(sm) > 0) { sm[, is_causal := TRUE]; causal_match <- sm }
    }
    parts <- list(seg_match, causal_match)
    parts <- parts[!sapply(parts, function(x) is.null(x) || nrow(x) == 0)]
    if (length(parts) > 0) {
      station_match <- rbindlist(parts, fill = TRUE)
      station_match <- station_match[order(-is_causal)][
        !duplicated(paste(stop_id, route_short_name))]
    }
  }
  
  if (is.null(station_match) || nrow(station_match) == 0) return(NULL)
  
  # dedup by stop_name
  station_match <- station_match[order(-is_causal)]
  station_match <- station_match[!duplicated(paste(stop_name, route_short_name))]
  
  station_match[, `:=`(
    event_id        = sid,
    alert_date      = as.Date(t_event),
    alert_hour      = hour(t_event),
    severity        = sev,
    incident_type   = incident_type,
    text            = popup_text,
    is_continuation = FALSE,
    source          = "historical"
  )]
  
  station_match
}

hist_station_results <- future_lapply(hist_event_ids, process_one_hist_station)
alerts_stations_hist  <- data.table::rbindlist(
  hist_station_results[!sapply(hist_station_results, is.null)],
  fill = TRUE
)

# add geometry
alerts_stations_hist <- st_as_sf(
  alerts_stations_hist,
  coords = c("stop_lon", "stop_lat"),
  crs    = 4326,
  remove = FALSE
)

# ---- merge with 2020+ data ----
message("Merging historical with 2020+ data...")

# add source column to 2020+ data if not present
if (!"source" %in% names(alerts_lines)) {
  alerts_lines[, source := "current"]
}

alerts_lines_combined <- rbindlist(
  list(alerts_lines, alerts_lines_hist),
  fill = TRUE
)

alerts_lines_combined <- unique(
  alerts_lines_combined,
  by = c("event_id", "alert_date", "alert_hour", "route")
)

setkey(alerts_lines_combined, alert_date, route, severity)

# stations
if (!"source" %in% names(alerts_stations)) {
  alerts_stations$source <- "current"
}

# drop geometry, bind as data.tables, re-attach geometry once
# avoids rbind.sf CRS mismatch errors entirely
drop_geom_clean <- function(sf_obj) {
  dt <- as.data.table(st_drop_geometry(sf_obj))
  # remove any residual geometry list-columns
  geom_cols <- names(dt)[sapply(dt, function(x) inherits(x, c("sfc","sfg","list")))]
  if (length(geom_cols) > 0) dt[, (geom_cols) := NULL]
  dt
}

# alerts_stations is already a plain data.table from section 9
# alerts_stations_hist is sf — drop geometry
alerts_stations_dt_curr <- if (inherits(alerts_stations, "sf")) {
  drop_geom_clean(alerts_stations)
} else {
  as.data.table(alerts_stations)
}
alerts_stations_dt_hist <- drop_geom_clean(alerts_stations_hist)

alerts_stations_combined_dt <- rbindlist(
  list(alerts_stations_dt_curr, alerts_stations_dt_hist),
  fill = TRUE
)
rm(alerts_stations_dt_curr, alerts_stations_dt_hist)
# NOTE: do NOT create sf object here — work entirely in data.table
# until the very end to avoid geometry column contamination

# ---- save merged outputs ----
message("Saving merged outputs...")

# ── alerts_lines: normalise, consolidate, add time columns ───────────────────
alerts_lines_combined[, route := toupper(trimws(route))]
alerts_lines_combined[route == "7X", route := "7"]
alerts_lines_combined[route == "FX", route := "F"]
alerts_lines_combined[route == "6X", route := "6"]
alerts_lines_combined <- alerts_lines_combined[route %in% valid_routes]
alerts_lines_combined[is.na(text), text := ""]

# drop columns not needed at runtime
cols_drop_l <- intersect(c("n_updates", "source"), names(alerts_lines_combined))
if (length(cols_drop_l) > 0) alerts_lines_combined[, (cols_drop_l) := NULL]

# pre-compute time columns for trends tab
alerts_lines_combined[, `:=`(
  alert_year  = year(alert_date),
  alert_week  = isoweek(alert_date),
  alert_month = month(alert_date)
)]
setkey(alerts_lines_combined, alert_date, route, severity)

# ── alerts_stations: dedup, normalise, join status_group ────────────────────
# already a plain data.table — no st_drop_geometry needed

# normalise route column
if ("route_short_name" %in% names(alerts_stations_combined_dt)) {
  alerts_stations_combined_dt[, route := toupper(trimws(route_short_name))]
}
alerts_stations_combined_dt[route == "7X", route := "7"]
alerts_stations_combined_dt[route == "FX", route := "F"]
alerts_stations_combined_dt[route == "6X", route := "6"]
alerts_stations_combined_dt <- alerts_stations_combined_dt[route %in% valid_routes]
alerts_stations_combined_dt[, is_causal := as.logical(is_causal)]

# join status_group from lines
if (!"status_group" %in% names(alerts_stations_combined_dt)) {
  sg_priority <- c(Suspended=6L,"Severe Delays"=5L,Reroute=4L,
                   Delays=3L,"Service Change"=2L,Notice=1L)
  sg_lookup <- alerts_lines_combined[, .(event_id, status_group)]
  sg_lookup[, prio := sg_priority[status_group]]
  sg_lookup[is.na(prio), prio := 1L]
  sg_lookup <- sg_lookup[, .(status_group = status_group[which.max(prio)]), by = event_id]
  alerts_stations_combined_dt <- sg_lookup[alerts_stations_combined_dt, on = "event_id"]
  rm(sg_lookup)
}

# drop columns not needed at runtime
cols_drop_s <- intersect(
  c("match_tokens","stop_tokens","stop_key","stop_clean","source","i.stop_name","n_updates"),
  names(alerts_stations_combined_dt)
)
if (length(cols_drop_s) > 0) alerts_stations_combined_dt[, (cols_drop_s) := NULL]

# dedup to one dot per stop_name + route + event_id + alert_date + alert_hour
message(sprintf("alerts_stations before dedup: %d rows", nrow(alerts_stations_combined_dt)))
message(sprintf("columns: %s", paste(names(alerts_stations_combined_dt), collapse=", ")))
alerts_stations_combined_dt <- alerts_stations_combined_dt[order(-is_causal, -severity)]
dedup_route_col <- if ("route" %in% names(alerts_stations_combined_dt)) "route" else "route_short_name"
message(sprintf("dedup_route_col: %s", dedup_route_col))
alerts_stations_combined_dt <- unique(alerts_stations_combined_dt,
                                      by = c("stop_name", dedup_route_col, "event_id", "alert_date", "alert_hour"))
message(sprintf("alerts_stations after dedup:  %d rows", nrow(alerts_stations_combined_dt)))
message("*** UPDATED FILE CONFIRMED — applying numeric coercion ***")
setkey(alerts_stations_combined_dt, alert_date, route)

# coerce lat/lon to numeric and drop NAs — they may be character after rbindlist
alerts_stations_combined_dt[, stop_lat := as.numeric(stop_lat)]
alerts_stations_combined_dt[, stop_lon := as.numeric(stop_lon)]
alerts_stations_combined_dt <- alerts_stations_combined_dt[
  !is.na(stop_lat) & !is.na(stop_lon)]

# remove any residual geometry list-columns before rebuilding sf
geom_cols_c <- names(alerts_stations_combined_dt)[
  sapply(alerts_stations_combined_dt, function(x) inherits(x, c("sfc","sfg","list")))
]
if (length(geom_cols_c) > 0) alerts_stations_combined_dt[, (geom_cols_c) := NULL]

# select only plain scalar columns — belt and suspenders
keep_cols_c <- c("stop_id","stop_name","stop_lat","stop_lon","route_short_name",
                 "route","event_id","alert_date","alert_hour","severity",
                 "incident_type","text","is_continuation","is_causal","status_group",
                 "source","alert_year","alert_week","alert_month")
keep_cols_c <- intersect(keep_cols_c, names(alerts_stations_combined_dt))
alerts_stations_combined_dt <- alerts_stations_combined_dt[, ..keep_cols_c]

# rebuild sf from clean flat table
alerts_stations_combined <- st_as_sf(
  as.data.frame(alerts_stations_combined_dt),
  coords = c("stop_lon", "stop_lat"), crs = 4326, remove = FALSE
)

qs2::qs_save(alerts_lines_combined,    "data/alerts_lines.qs2")
qs2::qs_save(alerts_stations_combined, "data/alerts_stations.qs2")

# flat files: already normalised/deduped above
qs2::qs_save(as.data.table(alerts_lines_combined),   "data/alerts_lines_flat.qs2")
qs2::qs_save(alerts_stations_combined_dt,            "data/alerts_stations_flat.qs2")
rm(alerts_stations_combined_dt)

message(sprintf(
  "Done. alerts_lines: %d rows (%d historical), alerts_stations: %d rows (%d historical)",
  nrow(alerts_lines_combined),
  nrow(alerts_lines_hist),
  nrow(alerts_stations_combined),
  nrow(alerts_stations_hist)
))

} # end if (!INCREMENTAL) — section 12


# =========================
# 10. TRIP COUNTS PER ROUTE (FOR RATE DENOMINATOR)
# =========================
# NOTE: Based on a static GTFS snapshot (current scheduled frequency).
# Pre-2022 rates will appear inflated due to COVID-era service reductions.

trip_counts <- gtfs$stop_times %>%
  inner_join(gtfs$trips %>% select(trip_id, route_id, service_id), by = "trip_id") %>%
  inner_join(gtfs$routes %>% select(route_id, route_short_name), by = "route_id") %>%
  distinct(route_short_name, trip_id) %>%
  group_by(route_short_name) %>%
  summarise(daily_trips = n(), .groups = "drop") %>%
  mutate(route_short_name = toupper(trimws(route_short_name))) %>%
  as.data.table()

qs2::qs_save(trip_counts, "data/trip_counts.qs2")


# =========================
# 13. ANIMATION DATA
# =========================
# Pre-computes trip waypoints for the animation tab.
# For each trip: ordered stop sequence with arrival_time in seconds
# since midnight, stop lat/lon. Covers all routes in valid_routes.
# 
# arrival_time in GTFS can exceed 24:00:00 (e.g. 25:30:00 for trips
# past midnight) — convert to integer seconds since midnight.

message("Building animation data...")

parse_gtfs_time <- function(t) {
  # converts "HH:MM:SS" (possibly HH > 23) to integer seconds since midnight
  parts <- str_split(t, ":")[[1]]
  as.integer(parts[1]) * 3600L +
    as.integer(parts[2]) * 60L +
    as.integer(parts[3])
}

# build trip waypoints: trip_id x stop_sequence x {arr_secs, lat, lon}
anim_stop_times <- gtfs$stop_times %>%
  select(trip_id, stop_id, stop_sequence, arrival_time) %>%
  inner_join(gtfs$trips %>%
               select(trip_id, route_id, service_id, direction_id),
             by = "trip_id") %>%
  inner_join(gtfs$routes %>%
               select(route_id, route_short_name),
             by = "route_id") %>%
  inner_join(stops %>% select(stop_id, stop_lat, stop_lon),
             by = "stop_id") %>%
  filter(toupper(trimws(route_short_name)) %in% valid_routes) %>%
  mutate(
    route_short_name = toupper(trimws(route_short_name)),
    arr_secs = sapply(arrival_time, parse_gtfs_time)
  ) %>%
  select(trip_id, route_short_name, service_id, direction_id,
         stop_sequence, arr_secs, stop_lat, stop_lon) %>%
  arrange(trip_id, stop_sequence) %>%
  as.data.table()

# service calendar: service_id -> day_type (weekday/saturday/sunday)
# used to select the right trips for a given alert date
if (!is.null(gtfs$calendar)) {
  service_cal <- as.data.table(gtfs$calendar)
  service_cal[, day_type := fcase(
    monday   == 1, "weekday",
    tuesday  == 1, "weekday",
    wednesday == 1, "weekday",
    thursday == 1, "weekday",
    friday   == 1, "weekday",
    saturday == 1, "saturday",
    sunday   == 1, "sunday",
    default  = "weekday"
  )]
  service_cal <- service_cal[, .(service_id, day_type)]
} else {
  # fallback if calendar not present — use calendar_dates
  service_cal <- data.table(service_id = character(0), day_type = character(0))
}

qs2::qs_save(anim_stop_times, "data/anim_stop_times.qs2")
qs2::qs_save(service_cal,     "data/service_cal.qs2")
message(sprintf("anim_stop_times: %d rows across %d trips",
                nrow(anim_stop_times),
                uniqueN(anim_stop_times$trip_id)))

# =========================
# PIPELINE COMPLETE
# =========================

pipeline_end      <- Sys.time()
pipeline_duration <- as.numeric(difftime(pipeline_end, pipeline_start, units = "mins"))

message(sprintf("\n%s", strrep("=", 60)))
message(sprintf("Pipeline complete: %s", format(pipeline_end, "%Y-%m-%d %H:%M:%S")))
message(sprintf("Total runtime:     %.1f minutes (%.0f seconds)",
                pipeline_duration, pipeline_duration * 60))
message(strrep("=", 60))

# clean up parallel workers
plan(sequential)
