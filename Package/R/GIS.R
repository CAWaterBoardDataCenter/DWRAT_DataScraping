# These functions are related to geospatial operations



#' @title ...
#' 
#' @description
#' ...
#' 
#' @details
#' ...
#' 
#' @usage ...
#' 
#' @param ... ...
#' 
#' @returns ...
#' 
#' @export
#' 
#' @examples
#' # ...
read_gis <- function (path, layer = NULL, select = NULL, convert.crs = TRUE, 
                      is.raster = FALSE, raster.proxy = FALSE) {
  
  # Given a file path to a geospatial layer, read it in
  
  # Alternatively, if a geospatial container (like a geopackage) is the input path,
  # if 'layer' is given as well, extract that specific layer from the container
  
  # Or, if 'path' is a URL for ArcGIS Online / Portal, obtain that Feature Layer
  # (And if 'path' is instead a Feature Server, use the 'layer' argument to obtain
  #  the desired layer)
  
  # In all of these cases, 'select' can be used to apply a SQL-style query 
  # to extract a subset of a layer
  
  # Similarly, if 'convert.crs' is TRUE, a vector geospatial layer will be 
  # converted to the preferred SDA coordinate reference system after being read in
  
  
  # An alternative path applies to raster layers
  # In the cases where 'is.raster' is TRUE, `read_stars` is applied using `get_file`
  # Only the 'proxy' argument is considered then (which decides whether the full
  # raster is imported into the R environment)
  
  
  # Data Validation
  validate_parameter(path, type = "character")
  validate_parameter(layer, type = c("character", "numeric"), null.okay = TRUE)
  validate_parameter(select, type = "character", null.okay = TRUE)
  validate_parameter(convert.crs, type = "logical")
  validate_parameter(is.raster, type = "logical")
  validate_parameter(raster.proxy, type = "logical")
  
  
  # First check if the geospatial layer is a raster
  if (is.raster == TRUE) {
    
    # This has its own distinct pathway
    return(get_file(path, proxy = proxy, fileType = "GIS_RASTER"))
    
  }
  
  
  # Otherwise, assume the geospatial layer is a vector
  
  
  # Check if 'path' contains a URL
  if (is_gis_url(path)) {
    
    # Use ArcGIS functions in these cases
    gisRes <- read_arcgis(path, layer, select)
    
  # For all other geospatial layers, use the 'sf' package
  } else {
    
    gisRes <- get_file(path, layer = layer, select = select, fileType = "GIS_VECTOR")
    
  }
  
  
  # If 'convert.crs' is TRUE, convert the coordinate reference system of 'gisRes'
  if (convert.crs == TRUE) {
    
    # The preferred CRS for SDA workflows is specified in a separate function 
    gisRes <- gisRes |>
      sf::st_transform(preferred_crs())
    
  }
  
  
  # Either way, return 'gisRes'
  return(gisRes)
  
}



is_gis_url <- function (path) {
  
  # Check if a path is a URL for geospatial content
  
  # Look for "http" at the start of the string (as in "https://")
  
  # Alternatively, look for the phrase "FeatureServer", which appears in 
  # ArcGIS server URLs
  
  # If any of these patterns are found, return TRUE
  
  return(grepl("^http", path, ignore.case = TRUE) || 
           grepl("[/\\\\]FeatureServer($|[/\\\\])", path, ignore.case = TRUE))
  
  # NOTE: The "FeatureServer" pattern states that a forward slash "/" 
  #       or backslash "\" should precede "FeatureServer"
  #
  #       In addition, "FeatureServer" should either be at the end of the string,
  #       or it should be followed by another "/" or "\"
  
}



#' @title ...
#' 
#' @description
#' ...
#' 
#' @details
#' ...
#' 
#' @usage ...
#' 
#' @param ... ...
#' 
#' @returns ...
#' 
#' @export
#' 
#' @examples
#' # ...
read_arcgis <- function (path, layer = NULL, select = NULL) {
  
  # Use ArcGIS package functions to read in a layer from an online ArcGIS resource
  
  
  # First, validate inputs 
  validate_parameter(path, type = "character")
  validate_parameter(layer, type = c("character", "numeric"), null.okay = TRUE)
  validate_parameter(select, type = "character", null.okay = TRUE)
  
  
  # After that, access the ArcGIS resource
  arcConn <- catch_warnings_and_errors({
    arc_open(path)
  })
  
  
  # If there is an issue, stop the script
  if (caught_issue(arcConn)) {
    
    # Output the error message
    cat("\n\n")
    print(arcConn)
    cat("\n\n")
    
    
    # Generate an error message from this script too
    paste0("ArcGIS Resource Not Accessible\n\n",
           "The script could not access the resource located at URL \"",
           path, "\". The resultant error message is printed above. ",
           "Please investigate.") |>
      stop_script()
    
  }
  
  
  # If 'layer' is NULL, assume that 'path' points to a FeatureLayer
  if (is.null(layer)) {
    
    # Make sure 'arcConn' is a FeatureLayer object
    validate_parameter(arcConn, class = "FeatureLayer")
    
    
    # In that case, use `arc_select` to load in the layer as an 'sf' object
    # (if 'select' is not NULL, it will be used in the "where" argument)
    return(arcConn |>
             arc_select(where = select))
    
  }
  
  
  # If 'layer' is not NULL, then assume 'path' points to a FeatureServer
  validate_parameter(arcConn, class = "FeatureServer")
  
  
  # Use 'layer' to select one of the server's layers
  
  # There are two different ways to specify a layer:
  #   (1) With a number
  #   (2) With a name string
  
  
  # If 'layer' contains something integer-like, 
  # assume it is meant to be a layer ID
  if (grepl("^[0-9]+$", layer)) {
    
    return(arcConn |>
             get_layer(id = layer) |>
             arc_select(where = select))
    
  # Otherwise, assume 'layer' contains the name of the desired layer
  } else {
    
    return(arcConn |>
             get_layer(name = layer) |>
             arc_select(where = select))
    
  }
  
  # In both cases, 'select' is either NULL or a SQL-like 'where' filter
  
}



#' @title Get the Pole of Inaccessibility for Each Feature
#' 
#' @description
#' ...
#' 
#' @details
#' ...
#' 
#' @usage ...
#' 
#' @param ... ...
#' 
#' @returns ...
#' 
#' @export
#' 
#' @examples
#' # ...
st_poi <- function (x) {
  
  # Given an 'sf' object, estimate the location of the Pole of Inaccessibility (POI)
  
  # Return an 'sf' object with points located at each object's POI
  
  # The POI is the most inland point in a polygon
  # This is useful for labeling, but it also provides a point that is relatively
  # centered in a shape
  
  # Its main benefit for us is that the POI is always an internal point in the shape
  # (unlike the centroid, which can be outside of a concave polygon)
  
  
  # Data Validation
  # (This function is intended for 'sf' objects only)
  validate_parameter(x, class = "sf", na.okay = TRUE)
  
  
  # Take the coordinate data from the geometry of 'x' 
  # and use that to get the maximum inscribed circle for each component
  linestr <- x |>
    st_geometry() |>
    st_inscribed_circle(nQuadSegs = 0)
  
  # With the 'nQuadSegs' argument set to 0, `st_inscribed_circle` returns a 
  # linestring for each object in 'x'
  
  # Each linestring consists of two points: the POI and a point on the circle
  
  # The first point among each of these coordinates is the POI
  
  
  # Take the linestrings and extract their coordinates
  # Keep only the POI coordinates for each component of 'x'
  poiCoords <- linestr |>
    st_coordinates() |> as.data.frame() |>
    group_by(L1) |>
    filter(row_number() == 1) |>
    ungroup()
  
  # By extracting the coordinates from 'linestr', we can get a data frame 
  # that consists of three columns: "X", "Y", and "L1"
  #
  # "X" and "Y" are the longitude and latitude of the two points in each linestring
  #
  # The "L1" column uniquely identifies each linestring (one corresponds to each
  # object in 'x')
  #
  # If we group the data frame by the "L1" column, we will have pairs of coordinates
  # in each group (between each linestring has only the POI and a point on the circle)
  #
  # In each of these groups, the first set of coordinates belongs to the POI
  # 
  # So if we filter each group to the first pair of coordinates, we will have a 
  # data frame with only POI coordinates in it
  
  # Example:
  
  # The coordinate data frame originally looks like this:
  # X  Y  L1
  # 1  2   1
  # 1  7   1
  # 2  1   2
  # 2  9   2
  # 3  0   3
  # 4  0   3
  # The first set of coordinates in each unique pairing of "L1" is the POI
  # So filtering to `row_number` values of 1 will extract only those coordinates
  
  
  # The final step is to convert 'poiCoords' into an 'sf' object
  
  # Use `st_as_sf` for that
  # The coordinates are "X" and "Y" (for longitude and latitude)
  # The coordinate reference system is the same as 'x'
  
  return(poiCoords |>
           st_as_sf(coords = c("X", "Y"), crs = st_crs(x)))
  
}
