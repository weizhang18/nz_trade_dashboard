# Prepare a Pacific-centred Highcharter world map
# Source: the worldgeojson dataset bundled with highcharter (e.g. 0.9.5).
# Run once; the saved RDS stores true longitude/latitude coordinates.
# Pacific centring is applied when plotting, using mapView.rotation.
# No external map downloads are needed. Requires highcharter and sf.

output_file <- "worldgeojson_pacific.rds"
central_longitude <- 150
projection_name <- "Miller"
show_preview <- interactive()

for (pkg in c("highcharter", "sf")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Please install the R package: ", pkg, call. = FALSE)
  }
}

# Load the original dataset without changing it.
map_env <- new.env()
utils::data("worldgeojson", package = "highcharter", envir = map_env)
worldgeojson_original <- map_env$worldgeojson

# Undo Highcharts' legacy coordinate compression and projection.
# References:
# https://www.highcharts.com/docs/maps/custom-geojson-maps
# https://app.unpkg.com/highcharts@9.0.1/files/es-modules/Extensions/GeoJSON.js
convert_worldgeojson <- function(map) {
  stopifnot(is.list(map), identical(map$type, "FeatureCollection"),
            length(map$features) > 0L)
  transforms <- map[["hc-transform"]]
  if (is.null(transforms) || is.null(transforms$default)) {
    stop("Expected the legacy projected worldgeojson with hc-transform$default.",
         call. = FALSE)
  }
  if (length(transforms) != 1L) {
    stop("Multiple map transforms detected; this script only supports a single world-map transform.",
         call. = FALSE)
  }
  tr <- transforms$default
  if (is.null(tr$crs)) stop("Missing source projection.", call. = FALSE)
  val <- function(name, default = 0) {
    x <- tr[[name]]
    if (is.null(x)) default else as.numeric(x)
  }
  scale <- val("scale", 1)
  res <- val("jsonres", 1)
  stopifnot(is.finite(scale), is.finite(res), scale != 0, res != 0)

  # All raw GeoJSON pairs use a north-positive Y. Highcharts flips Y
  # internally for legacy SVG paths; do not apply that flip a second time.
  inverse_project <- function(xy) {
    x <- ((xy[, 1] - val("jsonmarginX")) / res - val("xpan")) /
      scale + val("xoffset")
    y <- ((xy[, 2] - val("jsonmarginY")) / res + val("ypan")) /
      scale + val("yoffset")

    # Undo an optional rotation, expressed in radians in hc-transform.
    angle <- val("rotation")
    if (angle != 0) {
      ca <- val("cosAngle", cos(angle))
      sa <- val("sinAngle", sin(angle))
      p <- cbind(x * ca - y * sa, x * sa + y * ca)
    } else {
      p <- cbind(x, y)
    }

    ll <- sf::sf_project(from = tr$crs,
                         to = "+proj=longlat +datum=WGS84 +no_defs",
                         pts = p)
    if (nrow(ll) != nrow(xy) || any(!is.finite(ll))) {
      stop("Inverse projection returned invalid coordinates.", call. = FALSE)
    }
    if (any(abs(ll[, 2]) > 90.01)) {
      stop("Latitude outside expected geographic range.", call. = FALSE)
    }
    # Allow for minor rounding at the old map's edges.
    ll[, 1] <- pmax(-180, pmin(180, ll[, 1]))
    ll[, 2] <- pmax(-90, pmin(90, ll[, 2]))
    ll
  }

  # Convert whole polygon rings in batches; retain nested GeoJSON structure.
  is_pair <- function(z) {
    v <- unlist(z, use.names = FALSE)
    (is.atomic(z) || (is.list(z) && all(vapply(z, is.atomic, logical(1))))) &&
      is.numeric(v) && length(v) == 2L && all(is.finite(v))
  }
  convert_ring <- function(ring) {
    if (is.matrix(ring) || is.data.frame(ring)) {
      xy <- as.matrix(ring)
    } else if (is.list(ring) && length(ring) > 0L &&
               all(vapply(ring, is_pair, logical(1)))) {
      xy <- do.call(rbind, lapply(ring, function(z) as.numeric(unlist(z))))
    } else {
      stop("Unexpected polygon coordinate structure.", call. = FALSE)
    }
    stopifnot(is.numeric(xy), ncol(xy) == 2L, nrow(xy) >= 4L,
              all(is.finite(xy)))
    ll <- inverse_project(xy)
    lapply(seq_len(nrow(ll)), function(i) unname(ll[i, ]))
  }

  map$features <- lapply(map$features, function(feature) {
    geom <- feature$geometry
    geom$coordinates <- switch(geom$type,
      Polygon = lapply(geom$coordinates, convert_ring),
      MultiPolygon = lapply(geom$coordinates, function(polygon) {
        lapply(polygon, convert_ring)
      }),
      stop("Unexpected geometry type: ", geom$type, call. = FALSE)
    )
    geom$bbox <- NULL
    feature$geometry <- geom
    feature$bbox <- NULL
    feature
  })

  # Remove metadata describing the old projected coordinates. All country
  # properties (including ISO codes and hc-key) and copyright are retained.
  map[["hc-transform"]] <- NULL
  map[["hc-recommended-mapview"]] <- NULL
  map$crs <- NULL
  map$bbox <- NULL
  map$title <- "World map (geographic coordinates; suitable for Pacific centring)"
  map
}

worldgeojson_pacific <- convert_worldgeojson(worldgeojson_original)

# Check that all country features and properties have been retained.
stopifnot(
  length(worldgeojson_pacific$features) == length(worldgeojson_original$features),
  identical(lapply(worldgeojson_original$features, `[[`, "properties"),
            lapply(worldgeojson_pacific$features, `[[`, "properties"))
)

# Geographical sanity check: New Zealand should be in the South Pacific.
is_nz <- function(f) {
  p <- f$properties
  isTRUE(p$iso3 == "NZL") || isTRUE(p[["hc-key"]] == "nz") ||
    isTRUE(p$name == "New Zealand")
}
nz <- Filter(is_nz, worldgeojson_pacific$features)
if (length(nz) == 1L) {
  xy <- matrix(unlist(nz[[1]]$geometry$coordinates, use.names = FALSE),
               ncol = 2L, byrow = TRUE)
  if (!any(xy[, 1] > 160 & xy[, 1] <= 180 &
           xy[, 2] > -50 & xy[, 2] < -30)) {
    stop("New Zealand failed the geographic sanity check.", call. = FALSE)
  }
} else {
  warning("Could not uniquely identify New Zealand for the sanity check.")
}

# Save a portable RDS (version 2 also supports older R environments).
dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
saveRDS(worldgeojson_pacific, file = output_file, compress = "xz", version = 2)
stopifnot(identical(readRDS(output_file), worldgeojson_pacific))
message("Saved: ", normalizePath(output_file, winslash = "/"))
message("Country/territory features retained: ", length(worldgeojson_pacific$features))

# Compatibility helper: no hc_mapView() function required in highcharter 0.9.5.
hc_pacific_view <- function(hc, longitude = 150, projection = "Miller") {
  hc$x$hc_opts$mapView <- utils::modifyList(
    if (is.null(hc$x$hc_opts$mapView)) list() else hc$x$hc_opts$mapView,
    list(projection = list(name = projection, rotation = c(-longitude, 0, 0)))
  )
  hc
}

# Example choropleth. Run this section to check the seam and country joins.
# No additional map downloads or sf calls are needed when plotting the RDS.
if (show_preview) {
  sample_data <- df <-  data.frame(
    iso3 = c("NZL", "AUS", "CHN", "USA", "JPN", "GBR"),
    value = c(100, 80, 90, 70, 50, 40)
  )
  hc <- highcharter::highchart(type = "map")
  hc <- highcharter::hc_chart(hc, map = worldgeojson_pacific)
  hc <- highcharter::hc_add_series_map(
    hc, map = worldgeojson_pacific, df = sample_data,
    value = "value", joinBy = "iso3", name = "Example values",
    nullColor = "#E5E5E5", borderWidth = 0.5
  )
  hc <- hc_pacific_view(hc, central_longitude, projection_name)
  hc <- highcharter::hc_mapNavigation(hc, enabled = TRUE)
  hc <- highcharter::hc_title(hc, text = "Pacific-centred world map")
  print(hc)
}





hcmap_pacific <- function(
      data = NULL,
      value = NULL,
      joinBy = NULL,
      longitude = 160,
      ...
) {
   
   hc <- highchart(type = "map")
   
   if (is.null(data)) {
      
      hc <- hc %>%
         hc_add_series(
            mapData = worldgeojson_pacific,
            ...
         )
      
   } else {
      
      hc <- hc %>%
         hc_add_series_map(
            map = worldgeojson_pacific,
            df = data,
            value = value,
            joinBy = joinBy,
            ...
         )
      
   }
   
   hc$x$hc_opts$mapView <- list(
      projection = list(
         name = "EqualEarth",
         rotation = c(-longitude, 0, 0)
      )
   )
   
   hc %>% hc_credits(enabled = TRUE)
}


hcmap_pacific(
   data = df,
   value = "value",
   joinBy = c( "iso3"),
   name = "Exports",
   borderWidth = 0.5,
   nullColor = "#EEEEEE"
) %>%
   hc_mapNavigation(enabled = TRUE) %>%
   hc_colorAxis(stops = color_stops()) %>%
   hc_tooltip(valuePrefix = "$")
