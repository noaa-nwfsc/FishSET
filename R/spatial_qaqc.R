#' Spatial data quality checks
#' 
#' This function performs spatial quality checks and outputs summary tables and 
#' plots. Checks include percent of observations on land, outside regulatory zone
#' (\code{spat}), and on a zone boundary. If any observation occurs outside the 
#' regulatory zones then summary information on distance from nearest zone is 
#' provided. \code{spatial_qaqc} can filter out observations that are not within
#' the distance specified in \code{filter_dist}. 
#' 
#' @param dat Primary data containing information on hauls or trips. Table in 
#'   FishSET database contains the string 'MainDataTable'.
#' @param project Name of project.
#' @param spat Spatial data containing information on fishery management or 
#'   regulatory zones. \code{sf} objects are recommended, but \code{sp} objects
#'   can be used as well. If using a spatial table read from a csv file, then
#'   arguments \code{lon.spat} and \code{lat.spat} are required. To upload your
#'   spatial data to the FishSETFolder see \code{\link{load_spatial}}.
#' @param lon.dat Longitude variable in \code{dat}.
#' @param lat.dat Latitude variable in \code{dat}.
#' @param lon.spat Variable or list from \code{spat} containing longitude data. 
#'    Required for spatial tables read from csv files. Leave as \code{NULL} if 
#'    \code{spat} is an \code{sf} or 
#'   \code{sp} object.
#' @param lat.spat Variable or list from \code{spat} containing latitude data. 
#'   Required for spatial tables read from csv files. Leave as \code{NULL} if 
#'   \code{spat} is an \code{sf} or \code{sp} object.
#' @param id.spat Polygon ID column. Required for spatial tables read from csv 
#'   files. Leave as \code{NULL} if \code{spat} is an \code{sf} or \code{sp} object.
#' @param epsg EPSG number. Manually set the epsg code, which will be applied to 
#'   \code{spat} and \code{dat}. If epsg is not specified but is defined for 
#'   \code{spat}, then the \code{spat} epsg will be applied to \code{dat}. In addition,
#'   if epsg is not specified and epsg is not defined for \code{spat}, then a default
#'   epsg value will be applied to \code{spat} and \code{dat} (\code{epsg = 4326}).
#'   See \url{http://spatialreference.org/} to help identify optimal epsg number.
#' @param date String, name of date variable. Used to summarize over year. If
#'   \code{NULL} the first date column will be used. Returns an error if no date
#'   columns can be found. 
#' @param group String, optional. Name of variable to group spatial summary by. 
#' @param filter_dist (Optional) Numeric, distance value to filter primary data by
#'   (in meters). Rows containing distance values greater than or equal to \code{filter_dist}
#'   will be removed from the data. This action will be saved to the filter table.
#' @export
#' @import ggplot2
#' @import sf
#' @importFrom rlang sym
#' @importFrom dplyr group_by summarize %>% left_join
#' @importFrom stats dist reformulate aggregate
#' @return A list of plots and/or dataframes depending on whether spatial data 
#' quality issues are detected. The list includes:
#'   \describe{
#'     \item{dataset}{Primary data. Up to five logical columns will be added if
#'       spatial issues are found: "ON_LAND" (if obs fall on land), "OUTSIDE_ZONE"
#'       (if obs occur at sea but outside zone), "ON_ZONE_BOUNDARY" (if obs occurs
#'       on zone boundary), "EXPECTED_LOC" (whether obs occurs at sea, within a zone,
#'       and not on zone boundary), and "NEAREST_ZONE_DIST_M" (distance in meters from
#'       nearest zone. Applies only to obs outside zone or on land).}
#'     \item{spatial_summary}{Dataframe containing the percentage of observations 
#'       that occur at sea and within zones, on land, outside zones but at sea, 
#'       or on zone boundary by year and/or group. The total number of observations by 
#'       year/group are in the "N" column.}
#'     \item{outside_plot}{Plot of observations outside regulatory zones.}
#'     \item{land_plot}{Plot of observations that fall on land.}
#'     \item{land_out_plot}{Plot of observations that occur on land and are outside
#'       the regulatory zones (combines outside_plot and land_plot if both occur).}
#'     \item{boundary_plot}{Plot of observations that fall on zone boundary.}
#'     \item{expected_plot}{Plot of observations that occur at sea and within zones.}
#'     \item{distance_plot}{Histogram of distance form nearest zone (meters) by year 
#'       for observations that are outside regulatory grid.}
#'     \item{distance_freq}{Binned frequency table of distance values.}
#'     \item{distance_summary}{Dataframe containing the minimum, 1st quartile, 
#'       median, mean, 3rd quartile, and maximum distance values by year and/or group.}
#'   }
#' @examples 
#' \dontrun{
#' # run spatial checks
#' spatial_qaqc("pollockMainDataTable", "pollock", spat = NMFS_AREAS, 
#'              lon.dat = "LonLat_START_LON", lat.dat = "LonLat_START_LAT")
#'              
#' # filter obs by distance
#' spat_out <- 
#'      spatial_qaqc(pollockMainDataTable, "pollock", spat = NMFS_AREAS,
#'                   lon.dat = "LonLat_START_LON", lat.dat = "LonLat_START_LAT",
#'                   filter_dist = 100)
#' mod.dat <- spat_out$dataset
#' }
#'   
spatial_qaqc <- function(dat, 
                         project, 
                         spat, 
                         lon.dat, 
                         lat.dat, 
                         lon.spat = NULL,
                         lat.spat = NULL, 
                         id.spat = NULL, 
                         epsg = NULL, 
                         date = NULL, 
                         group = NULL, 
                         filter_dist = NULL) {
  
  # Pull primary data and spatial data
  out <- data_pull(dat, project)
  dataset <- out$dataset
  dat <- parse_data_name(dat, "main", project)
  
  spatout <- data_pull(spat, project)
  spatdat <- spatout$dataset
  spat <- parse_data_name(spat, "spat", project)
  
  # Create a temporary file to store messages and warnings
  tmp <- tempfile()
  on.exit(unlink(tmp), add = TRUE)
  
  # Initialize YEAR variable to be used later
  YEAR <- c()
  
  # Initialize columns for spatial flags
  out_col <- NULL
  land_col <- NULL
  bound_col <- NULL
  expected_col <- NULL
  
  # Year parsing and handling ---------------------------------------------------------------------
  if (!is.null(date)) {
    # If a date column is specified, parse it and extract the year
    dataset[[date]] <- date_parser(dataset[[date]])
    dataset$YEAR <- as.integer(format(dataset[[date]], "%Y"))
    
  } else {
    # If no date column, find the first one
    date <- date_cols(dataset)[1]
    
    if (length(date) == 0) {
      # Stop if no date column found
      stop("'date' column required.", call. = FALSE)
      
    } else {
      # Otherwise, parse the date column found
      dataset[[date]] <- date_parser(dataset[[date]])
      dataset$YEAR <- as.integer(format(dataset[[date]], "%Y"))
    }
  }
  
  # Lon and lat validation checks -----------------------------------------------------------------
  # Combine lon and lat column names for easier checks
  lon_cols <- c(lon.dat, lon.spat)
  lat_cols <- c(lat.dat, lat.spat)
  
  # Check if lon/lat columns are numeric
  num_ll <- !qaqc_helper(dataset[c(lon_cols, lat_cols)], is.numeric)
  
  # Check if lon/lat values are in decimal degrees
  lat_deg <- qaqc_helper(dataset[lat_cols], function(x) {
    if (!is.numeric(x)) TRUE
    else any(nchar(trunc(abs(x))) > 2)}) 
  
  lon_deg <- qaqc_helper(dataset[lon_cols], function(x) {
    if (!is.numeric(x)) TRUE
    else any(nchar(trunc(abs(x))) > 3)}) 
  
  # If any of the checks fail, stop and provide message
  if (any(c(lat_deg, lon_deg, num_ll))) {
    
    lat_deg_ind <- which(lat_deg)
    lon_deg_ind <- which(lon_deg)
    num_ind <- which(num_ll)
    
    stop(paste("The following latitude/longitude variables are not in decimal degrees:", 
               paste(names(dataset)[unique(c(num_ind, lat_deg_ind, lon_deg_ind))], collapse = ","), 
               "\nRun 'degree' function to convert to decimal degrees."),
         call. = FALSE)
  } 
  
  # Check if lon values are within the valid range
  if (any(abs(dataset[[lon.dat]]) > 180)) {
    stop("Longitude is not valid (outside -180:180). Function not run", call. = FALSE)
  }
  
  # Check if lat values are within the valid range
  if (any(abs(dataset[[lat.dat]]) > 90)) {
    stop("Latitude is not valid (outside -90:90. Function not run", call. = FALSE)
  }
  
  # Filter distance validation --------------------------------------------------------------------
  if (!is.null(filter_dist)) {
    if (!is.numeric(filter_dist)) {
      stop("filter_dist must be numeric", call. = FALSE)
      
    } else if (filter_dist < 0) {
      stop("filter_dist must be positive", call. = FALSE)
    }
  }
  
  # Data conversion and CRS handling --------------------------------------------------------------
  # Convert dat to sf object
  dat_sf <- sf::st_as_sf(x = dataset, coords = c(lon.dat, lat.dat), crs = 4326)
  
  # Check and prepare spatial data
  spatdat <- check_spatdat(spatdat, lon.dat, lat.dat, id.spat)
  
  # Warn the user if the CRSs of the datasets don't match
  if (sf::st_crs(spatdat) != sf::st_crs(dat_sf)) {
    warning("Spatial reference EPSG codes for the spatial and primary datasets do not match. 
            The detected projection in the", 
            " spatial file will be used unless epsg is specified.", 
            call. = FALSE)
  }
  
  # UPDATED: Assign default EPSG:4326 if spatdat has no CRS before any st_transform()
  if (is_empty(epsg)) epsg <- NULL # set epsg to null if empty value passed via shiny
  
  if (is.na(sf::st_crs(spatdat))) {
    spatdat <- sf::st_set_crs(spatdat, 4326)
  }
  
  if (!is.null(epsg)) { # user-defined epsg
    dat_sf <- sf::st_transform(dat_sf, crs = epsg)
    spatdat <- sf::st_transform(spatdat, crs = epsg)
    
  } else { # use CRS from spatdat (defaults to 4326 if it was missing)
    dat_sf <- sf::st_transform(dat_sf, sf::st_crs(spatdat))
  }
  
# Base map creation -----------------------------------------------------------------------------
  # Get bbox in 4326 and pad by 5 degrees so nearby coastline is included
  bbox_4326 <- sf::st_bbox(sf::st_transform(dat_sf, 4326))
  pad_bbox <- c(
    xmin = max(-180, unname(bbox_4326["xmin"]) - 5),
    ymin = max(-90,  unname(bbox_4326["ymin"]) - 5),
    xmax = min(180,  unname(bbox_4326["xmax"]) + 5),
    ymax = min(90,   unname(bbox_4326["ymax"]) + 5)
  )
  
  # Load world map without xlim/ylim to avoid "all regions out of bounds" error
  base_map <- ggplot2::map_data("world")
  base_map <- dat_to_sf(base_map, lon = "long", lat = "lat", id = "group",
                        cast = "POLYGON", multi = TRUE, crs = 4326)
  
  # Crop in 4326 before projecting to a regional CRS (like 3338)
  sf::sf_use_s2(FALSE)
  base_map <- suppressWarnings(sf::st_crop(base_map, pad_bbox))
  base_map <- sf::st_transform(base_map, crs = sf::st_crs(spatdat))
  
  # Keep the projected bounding box for coord_sf()
  bbox <- sf::st_bbox(dat_sf)
  
  # Plotting helpers ------------------------------------------------------------------------------
  # Helper function to get the grouping expression for plots
  group_exp <- function() {
    if (!is.null(group)) {
      g_sym <- rlang::sym(group)
      rlang::expr(as.factor(!!g_sym))
      
    } else NULL
  }
  
  # Spatial quality checks and plot generation ----------------------------------------------------
  
  # Disable 's2' geography engine to prevent errors with 'st_intersects'
  sf_use_s2(FALSE) 
  
  ## 1. Observations on land ----------------------------------------------------------------------
  # Use st_intersects to check if data points intersect with land polygons
  land_pts <- sf::st_intersects(dat_sf, base_map)
  obs_on_land <- lengths(land_pts) > 0
  
  # If any observations are on land, log the warning and generate a plot
  if (sum(obs_on_land) > 0) {
    land_ind <- which(obs_on_land)
    n_land <- sum(obs_on_land)
    p_land <- round(n_land/nrow(dataset) * 100, 1)
    land_msg <- paste0(n_land, " observations (", p_land, "%) occur on land.\n")
    cat(land_msg, file = tmp)
    warning(land_msg, call. = FALSE)
    
    # Add a flag column to the dataset
    land_col <- "ON_LAND"
    dataset[[land_col]] <- obs_on_land
    
    # UPDATED: Use geom_sf(data = dat_sf[...]) so points align with projected CRS
    land_plot <-
      ggplot2::ggplot() +
      ggplot2::geom_sf(data = base_map) +
      ggplot2::geom_sf(data = dat_sf[land_ind, ],
                       size = 2, alpha = .25, color = "red") +
      ggplot2::coord_sf(xlim = c(bbox[1], bbox[3]), ylim = c(bbox[2], bbox[4]),
                        expand = TRUE) +
      ggplot2::labs(title = "Obs on land", x = "Longitude", y = "Latitude",
                    subtitle = paste0("N:", n_land, " (", p_land, "%)")) +
      fishset_theme() +
      theme(axis.text.x = ggplot2::element_text(size = 14),
            axis.text.y = ggplot2::element_text(size = 14),
            axis.title.x = ggplot2::element_text(size = 14),
            axis.title.y = ggplot2::element_text(size = 14),
            plot.title = ggplot2::element_text(size = 14),
            plot.subtitle = ggplot2::element_text(size = 14))
  }
  
  ## 2. Observations outside of the spatial data bounds -------------------------------------------
  # Use st_intersects to check if data points fall within any zone
  pts_int <- sf::st_intersects(dat_sf, spatdat)
  obs_outside <- lengths(pts_int) == 0
  
  # Separate observations that are outside the zones but not on land
  if (sum(obs_outside) > 0) {
    if (any(obs_outside & obs_on_land)) {
      obs_out_not_land_ind <- which(obs_outside & obs_on_land)
      obs_outside[obs_out_not_land_ind] <- FALSE
      obs_out_not_land <- obs_outside
      
    } else {
      obs_out_not_land <- obs_outside
    }
  } else {
    obs_out_not_land <- FALSE
  }
  
  # If any observations are outside the spatial bounds, log and plot
  if (sum(obs_out_not_land) > 0) {
    out_nl_ind <- which(obs_out_not_land)
    n_out <- sum(obs_out_not_land)
    p_out <- round(n_out/nrow(dataset) * 100, 1)
    out_msg <- paste0(n_out, " observations (", p_out, "%) are outside the regulatory zones.\n")
    cat(out_msg, file = tmp, append = TRUE)
    warning(out_msg, call. = FALSE)
    
    # Add a flag column
    out_col <- "OUTSIDE_ZONE"
    dataset[[out_col]] <- obs_out_not_land
    
    # UPDATED: Use geom_sf(data = dat_sf[...])
    outside_plot <-
      ggplot2::ggplot() +
      ggplot2::geom_sf(data = base_map) +
      ggplot2::geom_sf(data = dat_sf[out_nl_ind, ],
                       size = 2, alpha = .25, color = "red") +
      ggplot2::coord_sf(xlim = c(bbox[1], bbox[3]), ylim = c(bbox[2], bbox[4]),
                        expand = TRUE) +
      ggplot2::labs(title = "Obs outside zone", x = "Longitude", y = "Latitude",
                    subtitle = paste0("N:", n_out, " (", p_out, "%)")) +
      fishset_theme() +
      theme(axis.text.x = ggplot2::element_text(size = 14),
            axis.text.y = ggplot2::element_text(size = 14),
            axis.title.x = ggplot2::element_text(size = 14),
            axis.title.y = ggplot2::element_text(size = 14),
            plot.title = ggplot2::element_text(size = 14),
            plot.subtitle = ggplot2::element_text(size = 14))
  }
  
  ## 3. Observations on zone boundary lines -------------------------------------------------------
  # An observation is on a boundary if it intersects with more than one polygon
  obs_on_bound <- lengths(pts_int) > 1
  
  # If any observations are on boundaries, log and plot
  if (sum(obs_on_bound) > 0) {
    bound_ind <- which(obs_on_bound)
    n_bound <- sum(obs_on_bound)
    p_bound <- round(n_bound/nrow(dataset) * 100, 1)
    bound_msg <- paste0(n_bound, " observations (", p_bound, "%) occur on boundary",
                        " line between regulatory zones.\n")
    cat(bound_msg, file = tmp, append = TRUE)
    warning(bound_msg, call. = FALSE)
    
    # Add flag column
    bound_col <- "ON_ZONE_BOUNDARY"
    dataset[[bound_col]] <- obs_on_bound
    
    # UPDATED: Use geom_sf(data = dat_sf[...])
    bound_plot <-
      ggplot2::ggplot() +
      ggplot2::geom_sf(data = base_map) +
      ggplot2::geom_sf(data = dat_sf[bound_ind, ],
                       size = 1, alpha = .25, color = "red") +
      ggplot2::coord_sf(xlim = c(bbox[1], bbox[3]), ylim = c(bbox[2], bbox[4]),
                        expand = TRUE) +
      ggplot2::labs(title = "Obs on zone boundary", x = "Longitude", y = "Latitude",
                    subtitle = paste0("N:", n_bound, " (", p_bound, "%)")) +
      fishset_theme() +
      theme(axis.text.x = ggplot2::element_text(size = 14),
            axis.text.y = ggplot2::element_text(size = 14),
            axis.title.x = ggplot2::element_text(size = 14),
            axis.title.y = ggplot2::element_text(size = 14),
            plot.title = ggplot2::element_text(size = 14),
            plot.subtitle = ggplot2::element_text(size = 14))
  }
  
  ## 4. Observations in the "expected" locations --------------------------------------------------
  # Points not on boundaries, land, or outside spatial bounds
  obs_expected_loc <- !obs_on_bound & !obs_on_land & !obs_outside
  
  # Add a flag column
  expected_col <- "EXPECTED_LOC"
  dataset[[expected_col]] <- obs_expected_loc
  
  n_expected <- sum(obs_expected_loc)
  p_expected <- round(n_expected/nrow(dataset) * 100, 1)
  
  # UPDATED: Use geom_sf(data = dat_sf[...])
  expected_plot <-
    ggplot2::ggplot() +
    ggplot2::geom_sf(data = base_map) +
    ggplot2::geom_sf(data = dat_sf[obs_expected_loc, ],
                     size = 1, alpha = .15, color = "red") +
    ggplot2::coord_sf(xlim = c(bbox[1], bbox[3]), ylim = c(bbox[2], bbox[4]),
                      expand = TRUE) +
    ggplot2::labs(title = "Obs in expected location", x = "Longitude", y = "Latitude",
                  subtitle = paste0("N:", n_expected, " (", p_expected, "%)")) +
    fishset_theme() +
    theme(axis.text.x = ggplot2::element_text(size = 14),
          axis.text.y = ggplot2::element_text(size = 14),
          axis.title.x = ggplot2::element_text(size = 14),
          axis.title.y = ggplot2::element_text(size = 14),
          plot.title = ggplot2::element_text(size = 14),
          plot.subtitle = ggplot2::element_text(size = 14))
  
  # Spatial summary table -------------------------------------------------------------------------
  # Create a summary table of the spatial checks
  spat_tab <- agg_helper(dataset, 
                         value = c(expected_col, out_col, land_col, bound_col),
                         group = c("YEAR", group), fun = sum)
  
  year_tab <- agg_helper(dataset, value = "YEAR", group = group, count = TRUE, fun = "percent")
  
  spat_tab <- dplyr::left_join(spat_tab, year_tab, by = "YEAR")
  
  last_cols <- names(spat_tab)[!names(spat_tab) %in% c("YEAR", "n", group)]
  
  spat_tab <- spat_tab[order(spat_tab$YEAR),
                       c("YEAR", "n", group, last_cols)]
  
  # Distance from nearest zone calculation and analysis -------------------------------------------
  # If more than half of the observations are outside the spatial bounds, show an error
  if(p_expected < 50) {
    showNotification("Over 50% of the observations are outside of the study location and/or 
                     on land. Check for errors in latitude and longitude values in the primary 
                     data table.",
                     type = "error",
                     duration = 60)
    
  } else if (sum(obs_outside) > 0) {
    # If any observations are outside the zones, calculate distances
    
    # UPDATED: Use the current projected CRS (e.g., EPSG:3338) if already projected;
    # only fall back to EPSG:3857 when data are in geographic (long/lat) coordinates.
    if (isTRUE(sf::st_is_longlat(dat_sf))) {
      metric_crs <- 3857
      pts_calc <- sf::st_transform(dat_sf[obs_outside, ], metric_crs)
      spat_metric <- sf::st_transform(spatdat, metric_crs)
    } else {
      pts_calc <- dat_sf[obs_outside, ]
      spat_metric <- spatdat
    }
    
    # Simplify spatial data in metric units (dTolerance = 50m)
    spat_simp <- sf::st_simplify(spat_metric, preserveTopology = TRUE, dTolerance = 50)
    
    # Handle empty geometries from simplification
    empty_idx <- sf::st_is_empty(spat_simp)
    if (any(empty_idx)) spat_simp[empty_idx, ] <- spat_metric[empty_idx, ]
    
    # Cast to boundary lines
    spat_calc <- sf::st_boundary(spat_simp)
    
    # Initialize distance vector
    dist_vec <- numeric(nrow(pts_calc))
    
    # Parallel or serial computation
    # Only pay the "startup cost" of parallel processing if we have many points (> 2000).
    run_parallel <- nrow(pts_calc) > 2000
    
    if (run_parallel) {
      # --- PARALLEL MODE (For Large Data) ---
      n_cores <- parallel::detectCores(logical = FALSE) - 1
      if (n_cores < 1) n_cores <- 1
      
      parts <- split(1:nrow(pts_calc), cut(1:nrow(pts_calc), n_cores))
      
      calc_dist_chunk <- function(indices, points, polys) {
        # Explicitly ensure sf is loaded inside worker to prevent method errors
        pts_sub <- points[indices, ]
        near_idx <- sf::st_nearest_feature(pts_sub, polys)
        sf::st_distance(pts_sub, polys[near_idx, ], by_element = TRUE)
      }
      
      cl <- parallel::makeCluster(n_cores)
      on.exit(parallel::stopCluster(cl), add = TRUE)
      
      parallel::clusterEvalQ(cl, {
        sf::sf_use_s2(FALSE)
      })
      
      # Use tryCatch to fall back to serial if parallel fails
      tryCatch({
        dist_list <- parallel::parLapply(cl, parts, calc_dist_chunk, 
                                         points = pts_calc, 
                                         polys = spat_calc)
        dist_vec <- unlist(dist_list)
      }, error = function(e) {
        warning("Parallel processing failed. Falling back to serial calculation.")
        run_parallel <<- FALSE # Fallback flag
      })
    }
    
    if (!run_parallel) {
      # --- SERIAL MODE (For Unit Tests & Small Data) ---
      # This runs simply in the main process, avoiding firewall checks and method errors.
      nearest <- sf::st_nearest_feature(pts_calc, spat_calc)
      dist_vec <- sf::st_distance(pts_calc, spat_calc[nearest, ], by_element = TRUE)
    }
    
    # Add the distance to the dataset
    dataset[obs_outside, "dist"] <- as.numeric(dist_vec)
    
    dataset$dist[is.na(dataset$dist)] <- 0
    dist_vec <- dataset$dist
    
    # Create a distance plot (histogram)
    dist_df <- dataset[obs_outside, c(lat.dat, lon.dat, "YEAR", group, "dist")]
    dist_rng <- range(dist_df$dist, finite = TRUE)
    p_brks <- pretty(dist_rng, n = 15, min.n = 1)
    
    dist_plot <-
      ggplot2::ggplot(data = dist_df, ggplot2::aes(dist)) +
      ggplot2::labs(title = "Distance (m) from nearest zone",
                    x = "Distance (m)", fill = "Year") +
      ggplot2::stat_density(ggplot2::aes(fill = factor(YEAR)), position = "stack",
                            adjust = 2, color = "black") +
      fishset_theme() +
      ggplot2::theme(legend.position = "bottom") +
      theme(axis.text.x = ggplot2::element_text(size = 14),
            axis.text.y = ggplot2::element_text(size = 14),
            axis.title.x = ggplot2::element_text(size = 14),
            axis.title.y = ggplot2::element_text(size = 14),
            plot.title = ggplot2::element_text(size = 14),
            plot.subtitle = ggplot2::element_text(size = 14))
    
    # Create a frequency table of distances
    dist_freq <- freq_table(dist_df, "dist", group = c("YEAR", group),
                            bins = 15, type = "freq", format_lab = "decimal")
    
    # Distance summary table
    dist_fm <- stats::reformulate(c("YEAR", group), "dist")
    dist_sum <- stats::aggregate(dist_fm, FUN = summary, data = dataset, digits = 2)
    
    dsm <- as.data.frame(dist_sum$dist)
    dist_sum$dist <- NULL
    dist_sum <- cbind(dist_sum, dsm)
    dist_sum <- dist_sum[order(dist_sum$YEAR), ]
    row.names(dist_sum) <- 1:nrow(dist_sum)
    
    # Rename the distance column and, if a filter is specified apply it
    names(dataset)[names(dataset) == "dist"] <- "NEAREST_ZONE_DIST_M"
    
    if (!is.null(filter_dist)) {
      dataset <- dataset[dataset$NEAREST_ZONE_DIST_M < filter_dist, ]
      filter_table(dataset, project, x = "NEAREST_ZONE_DIST_M",
                   exp = paste0("NEAREST_ZONE_DIST_M < ", filter_dist))
    }
  }
  
  # If no spatial issues are found, write message to temp file
  if (sum(obs_on_bound, obs_on_land, obs_outside) == 0) {
    cat(c("All observations occur within regulatory zones.",
          "No observations fall on zone boundaries."), file = tmp)
  }
  
  # Arrange plots and log outputs -----------------------------------------------------------------
  msg_print(tmp)
  
  # Log function call and its arguments
  spatial_qaqc_function <- list()
  spatial_qaqc_function$functionID <- "spatial_qaqc"
  spatial_qaqc_function$args <- list(deparse(substitute(dat)), project, spat, lon.dat, lat.dat,
                                     lon.spat, lat.spat, id.spat, epsg, date, group,
                                     filter_dist)
  spatial_qaqc_function$msg <- suppressWarnings(readLines(tmp))
  
  log_call(project, spatial_qaqc_function)
  
  # Helper functions to conditionally return plots
  f_plot <- function(x) if (!is.null(x)) gridExtra::grid.arrange(x) else NULL
  f_land <- function() {
    if (sum(obs_on_land) > 0) land_plot
    else NULL
  }
  f_outside <- function() {
    if (sum(obs_out_not_land) > 0) outside_plot
    else NULL
  }
  
  # Create final output list
  out <-
    list(dataset = dataset,
         spatial_summary = get0("spat_tab"),
         land_plot = f_land(),
         outside_plot =  f_outside(),
         boundary_plot = get0("bound_plot"),
         expected_plot = expected_plot,
         distance_plot = get0("dist_plot"),
         distance_freq = get0("dist_freq"),
         distance_summary = get0("dist_sum"),
         land_ind = get0("land_ind"),
         outside_ind = get0("out_nl_ind"),
         bound_ind = get0("bound_ind"),
         dist_vector = get0("dist_vec")
    )
  
  # Filter out null entries
  ind <- vapply(out, function(x) !is.null(x), logical(1))
  out_nms <- names(ind[ind][-1]) # skip primary data
  
  # Save output to project folder -----------------------------------------------------------------
  lapply(out_nms, function(nm) {
    if (!is.null(out[[nm]])) {
      if (is.data.frame(out[[nm]])) {
        save_table(out[[nm]], project, paste0("spatial_qaqc_", nm))
        
      } else if (nm %in% c("land_ind", "outside_ind", "bound_ind", "dist_vector")) {
        out_ind <- data.frame(out[[nm]])
        names(out_ind) <- nm
        save_table(out_ind, project, paste0("spatial_qaqc_", nm))
        
      } else {
        save_plot(project, paste0("spatial_qaqc_", nm), out[[nm]])
      }
    }
    
  })
  
  # Return the output list, excluding the index vectors
  ind[c("land_ind", "outside_ind", "bound_ind", "dist_vector")] <- FALSE
  out[ind]
}


spat_qaqc_gui <- function(dataset, project, spatdat, checks = NULL) {
  #' GUI for spatial data checks
  #' 
  #' Runs the spatial checks performed by \code{\link{spatial_qaqc}} in a shiny
  #' application. 
  #' 
  #' @param dataset Primary data containing information on hauls or trips. Table in 
  #'   FishSET database contains the string 'MainDataTable'.
  #' @param project Name of project.
  #' @param spatdat Spatial data containing information on fishery management or 
  #'   regulatory zones. See \code{\link{read_dat}} for details on importing 
  #'   spatial data. 
  #' @param checks (Optional) A list of spatial data quality checks outputted by
  #'   \code{spatial_qaqc}.
  # @param ... Additional arguments passed to \code{\link{spat_qaqc}}.
  #' @export
  #' @import shiny
  #' @importFrom shinycssloaders withSpinner
  #' @importFrom DT DTOutput renderDT dataTableProxy editData replaceData
  #' @importFrom gridExtra grid.arrange
  #' @importFrom utils capture.output
  #' @seealso \code{\link{spatial_qaqc}}
  
  # plot rendering function
  n_plot_output <- function(out, ...) {
    
    if ("ggplot" %in% class(out)) {
      
      tagList(renderPlot(out, ...))
      
    } else if ("gtable" %in% class(out)) {
      
      tagList(renderPlot(gridExtra::grid.arrange(out), ...))
      
    } else if (all(class(out) == "list")) {
      
      lapply(out, function(x) renderPlot(x, ...))
    }
  }
  
  shinyApp(
    
    ui = fluidPage(
      
      sidebarLayout(
        
        sidebarPanel(
          
          actionButton('saveData','Save data to FishSET database',
                       style = "color: white; background-color: blue;"),
          
          tags$button(
            id = 'close',
            type = "button",
            style ="color: #fff; background-color: #FF6347; border-color: #800000;",
            class = "btn action-button",
            onclick = "setTimeout(function(){window.close();},500);",  # close browser
            "Close app"),
          
          tags$br(), tags$br(), tags$br(),
          
          conditionalPanel("input.spat_qaqc_tab == 'checks'",
                           uiOutput("spatQAQC_checkUI")),
          
          conditionalPanel("input.spat_qaqc_tab == 'corrections'",
                           uiOutput("spatQAQC_correctUI")),
          
          textInput("exprQA", label = "Enter an R expression",
                    value = "values$dataset"),
          actionButton("runQA", "Run", class = "btn-success"),
          div(style = "margin-top: 2em;",
              uiOutput('resultQA'))
          
        ),
        
        mainPanel(
          
          tabsetPanel(id = "spat_qaqc_tab", selected = "checks",
                      
                      tabPanel(title = "Spatial Checks", value = "checks",
                               shinycssloaders::withSpinner(uiOutput("spatQAQC_checkOut"))      
                      ),
                      
                      tabPanel(title = "Spatial Corrections", value = "corrections",
                               uiOutput("spat_correct_msg"),
                               tags$div(
                                 shinycssloaders::withSpinner(DT::DTOutput("spat_correct_tab")), 
                                 style = "font-size: 75%; width: 100%")
                      )
          )
        )
      )
    ),
    
    server = function(input, output, session) {
      
      spat_qaqc_r <- reactiveValues(flag = FALSE, c_tab = NULL, remove = FALSE)
      
      values <- reactiveValues(dataset = dataset)
      
      spat_out <- reactive({
        
        if (is.null(checks)) spat_qaqc() else checks
      })
      
      r <- reactiveValues(done = 0, ok = TRUE, output = "")
      
      observeEvent(input$runQA, {
        shinyjs::hide("error")
        r$ok <- FALSE
        tryCatch(
          {
            r$output <- isolate(
              paste(utils::capture.output(eval(parse(text = input$exprQA))), collapse = '\n')
            )
            r$ok <- TRUE
          },
          error = function(err) {r$output <- err$message}
        )
        r$done <- r$done + 1
      })
      
      output$resultQA <- renderUI({
        if(r$done > 0 ) { 
          content <- paste(paste(">", isolate(input$exprQA)), r$output, sep = '\n')
          if(r$ok) {
            pre(content)
          } else {
            pre( style = "color: red; font-weight: bold;", content)
          }
        }
      })
      
      
      observe({
        
        if (!is.null(checks)) {
          
          flag_nms <- c("land_ind", "outside_ind", "bound_ind")
          
          spat_qaqc_r$flag <- vapply(checks[flag_nms], function(x) !is.null(x), logical(1))
        }
      })
      
      output$spatQAQC_checkUI <- renderUI({
        
        if (is.null(checks)) {
          
          tagList(         
            actionButton("runSpatQAQC", "Run spatial check",
                         style = "color: white; background-color: #0073e6;"), 
            selectInput("spat_qaqc_lat", "Select Latitude from primary data",
                        choices = find_lat(dataset)),
            selectInput("spat_qaqc_lon", "Select Longitude from primary data",
                        choices = find_lon(dataset)),
            selectInput("spat_qaqc_date", "Select date variable", 
                        choices = date_cols(dataset)),
            numericInput("spat_qaqc_epsg", "(Optional) enter EPSG code",
                         value = NULL),
            selectizeInput("spat_qaqc_grp", "(Optional) select grouping variable",
                           choices = category_cols(dataset),
                           multiple = TRUE, options = list(maxItems = 1, create = TRUE))
          )
        }
      })
      
      # run spatial checks 
      spat_qaqc <- eventReactive(input$runSpatQAQC, {
        
        if (!is.null(spatdat)) {
          
          q_test <- quietly_test(spatial_qaqc)
          
          # UPDATED: Pass input$spat_qaqc_epsg through to spatial_qaqc()
          out <- q_test(dataset, project, spatdat, lon.dat = input$spat_qaqc_lon, 
                        lat.dat = input$spat_qaqc_lat, epsg = input$spat_qaqc_epsg,
                        date = input$spat_qaqc_date, group = input$spat_qaqc_grp)
          
          flag_nms <- c("ON_LAND", "OUTSIDE_ZONE", "ON_ZONE_BOUNDARY")
          spat_qaqc_r$flag <- vapply(flag_nms, function(x) x %in% names(out$dataset), logical(1))
          
          values$dataset <- out$dataset
          
          out$dataset <- NULL
          
          out
        }
      })
      
      # spatial checks output
      output$spatQAQC_checkOut <- renderUI({
        
        render_out <- 
          lapply(names(spat_out()), function(x) {  
            
            if (is.data.frame(spat_out()[[x]])) {
              
              tab_header <- switch(x, "spatial_summary" = "Spatial summary table",
                                   "distance_freq" = "Distance (m) frequency table",
                                   "distance_summary" = "Distance (m) summary table")
              
              tagList(
                h4(strong(tab_header)),
                DT::renderDT(spat_out()[[x]])
              )
              
            } else {
              
              plot_header <- switch(
                x, "outside_plot" = "Points outside zone",
                "land_plot" = "Points on land",
                "land_outside_plot" = "Points on land/outside zone",
                "boundary_plot" = "Points on zone boundary",
                "expected_plot" = "Points at sea and within zones",
                "distance_plot" = "Density of point distance (m) from nearest zone")
              
              tagList(
                h4(strong(plot_header)),
                n_plot_output(spat_out()[[x]])
              )
            }
            
          })
        
        render_out
      })
      
      # Spatial Correction
      
      output$spatQAQC_correctUI <- renderUI({
        
        if (any(spat_qaqc_r$flag)) {
          tagList(
            
            actionButton("spat_filter_bttn", "Apply Lat/Lon sign changes",
                         style = "color: white; background-color: #0073e6;"),
            
            uiOutput("latLonCorr"),
            
            selectInput('spat_filter_lat', 'Change sign for latitude direction', 
                        choices=c('None', 'All values'='all', 'Positve to negative'='neg', 
                                  'Negative to positive'='pos'), selected='None'),
            
            selectInput('spat_filter_lon', 'Change sign for longitude direction', 
                        choices=c('None', 'All values'='all', 'Positve to negative'='neg', 
                                  'Negative to positive'='pos'), selected='None'),
            
            actionButton("dist_remove_bttn", "Remove points",
                         style = "color: white; background-color: #0073e6;"),
            numericInput("dist_remove", "Distance (m) from nearest zone",
                         value = 100, min = 1),
            sliderInput("dist_slider", "",
                        # min = floor(min(spat_qaqc()$dist_vector, na.rm = TRUE)),
                        min = 1,
                        max = ceiling(max(values$dataset$NEAREST_ZONE_DIST_M, na.rm = TRUE)),
                        value = 100)
          )
        }
        
      })
      
      output$latLonCorr <- renderUI({
        
        if (!is.null(checks)) {
          
          tagList(
            selectInput("spat_qaqc_lat", "Select Latitude from primary data",
                        choices = find_lat(dataset)), 
            selectInput("spat_qaqc_lon", "Select Longitude from primary data",
                        choices = find_lon(dataset)),
          )
        }
      })
      
      output$spat_correct_msg <- renderUI({
        
        if (names(spatdat)[1] == "var1") {
          
          p("Spatial data not loaded. Import spatial data on the 'Upload' tab.")
          
        } else if (length(spat_qaqc_r$flag) == 1) {
          
          p("Spatial checks have not been run.")
          
        } else if (length(spat_qaqc_r$flag) == 3 & all(spat_qaqc_r$flag) == FALSE) {
          
          p("No spatial issues were found.")
        }
      })
      
      # add flag cols to dataset
      observeEvent(any(spat_qaqc_r$flag), {
        
        # disable editing for non-latlon columns
        s_lon <- if (is.null(checks)) input$spat_qaqc_lon else find_lon(dataset)
        s_lat <- if (is.null(checks)) input$spat_qaqc_lat else find_lat(dataset)
        
        latlon <- which(names(dataset) %in% c(s_lon, s_lat))
        
        spat_qaqc_r$disable <- which(!(seq_along(dataset) %in% latlon))
      })
      
      # filter distance
      dist_filter <- eventReactive(any(spat_qaqc_r$flag), {
        
        if ("NEAREST_ZONE_DIST_M" %in% names(values$dataset)) {
          
          values$dataset[["NEAREST_ZONE_DIST_M"]] >= input$dist_slider
        }
      })
      
      c_tab <- eventReactive(c(sum(dist_filter()), input$spat_filter_bttn), {
        
        values$dataset[dist_filter(), ]
      })
      
      observe({
        
        spat_qaqc_r$c_tab <- c_tab()
      })
      
      # Correction table
      output$spat_correct_tab <- DT::renderDT({
        
        if (any(spat_qaqc_r$flag)) {
          
          c_tab()
        }
      },
      
      server = TRUE, 
      editable = list(target ='cell', disable = list(columns = spat_qaqc_r$disable)), 
      filter = 'top', extensions = c("Buttons"),
      options = list(autoWidth = TRUE, scrolly = TRUE, responsive = TRUE, pageLength = 15,
                     buttons = c('csv'))
      )
      
      # edit table
      spat_qaqc_proxy <- DT::dataTableProxy("spat_correct_tab", session)
      
      observeEvent(input$spat_correct_tab_cell_edit, {
        
        spat_qaqc_r$c_tab <<- DT::editData(spat_qaqc_r$c_tab,
                                           info = input$spat_correct_tab_cell_edit,
                                           proxy = "spat_correct_tab",
                                           resetPaging = FALSE)
        
        DT::replaceData(spat_qaqc_proxy, spat_qaqc_r$c_tab, resetPaging = FALSE)
      })
      
      # update correction table UI
      observeEvent(input$dist_remove, {
        
        updateSliderInput(session, "dist_slider", value = input$dist_remove)
      })
      
      observeEvent(input$dist_slider, {
        
        updateSliderInput(session, "dist_remove", value = input$dist_slider)
      })
      
      observeEvent(sum(dist_filter()), {
        
        updateActionButton(session, "dist_remove_bttn",
                           label = paste("Remove", sum(dist_filter()), "points"))
      })
      
      # remove points based on distance
      observeEvent(input$dist_remove_bttn, {
        
        # add pop-up confirming removal 
        
        showModal(
          modalDialog(title = paste("Remove", sum(dist_filter()), "rows?"),
                      
                      actionButton(
                        "confirm_dist_remove", "Remove", 
                        style = "color: white; background-color: #0073e6;"),
                      actionButton(
                        "dist_remove_cancel", "Cancel", 
                        style = "color: #fff; background-color: #FF6347; border-color: #800000;"),
                      
                      footer = tagList(modalButton("Close")),
                      easyClose = FALSE, size = "s"))
      })
      
      observeEvent(input$confirm_dist_remove, spat_qaqc_r$remove <- TRUE)
      
      observeEvent(input$dist_remove_cancel, removeModal())
      
      observeEvent(spat_qaqc_r$remove == TRUE, {
        
        nr <- sum(dist_filter())
        
        values$dataset <- values$dataset[!dist_filter(), ]
        
        removeModal()
        
        showNotification(paste(nr, "points removed"), type = "message", duration = 60)
        
        filter_table(dataset, project, x = "NEAREST_ZONE_DIST_M",
                     exp = paste0("NEAREST_ZONE_DIST_M < ", input$dist_remove))
        
      }, ignoreInit = TRUE)
      
      # update Lat Lon
      observeEvent(input$spat_correct_tab_cell_edit, {
        
        values$dataset[dist_filter(), 
                       c(input$spat_qaqc_lat, 
                         input$spat_qaqc_lon)] <- spat_qaqc_r$c_tab[c(input$spat_qaqc_lat, 
                                                                      input$spat_qaqc_lon)]
        showNotification("Latitude and longitude values updated to main table",
                         type = "message", duration = 60)
      })
      
      # change Lat/Lon signs
      observeEvent(input$spat_filter_bttn, {
        
        q_test <- quietly_test(degree)
        
        values$dataset[dist_filter(), ] <-
          q_test(c_tab(), project = project, lat = input$spat_qaqc_lat, 
                 lon = input$spat_qaqc_lon, latsign = input$spat_filter_lat,
                 lonsign = input$spat_filter_lon, replace = TRUE)
      })
      
      # save data to FishSET DB
      observeEvent(input$saveData, {
        suppressWarnings(fishset_db <- DBI::dbConnect(RSQLite::SQLite(), 
                                                      locdatabase(project = project)))
        DBI::dbWriteTable(fishset_db, 
                          paste0(project(), 'MainDataTable'), 
                          values$dataset, 
                          overwrite = TRUE)
        DBI::dbDisconnect(fishset_db)
        showNotification('Data saved to FishSET database', type = 'message', duration = 60)
      })
      
      # close app
      observeEvent(input$close, stopApp())
    }
  )
}