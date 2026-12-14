# These functions perform unit conversions

#### Functions ####


#' @title Convert cfs to m^3/s
#' 
#' @description
#' Convert the volume component from cubic feet to cubic meters
#' 
#' @details
#' 
#' ...
#' 
#' @usage ...
#' 
#' #' @param ... ...
#' 
#' @returns ...
#' 
#' @export
#' 
#' @examples
#' # ...
#' 
convert_cfs_to_m3s <- function (x) {
  
  # Confirm that 'x' is a numeric vector
  validate_parameter(x, type = "double", class = "vector")
  
  
  # There are 35.3147 ft^3 in 1 m^3
  
  # Therefore, to convert cfs to m^3s, the values in 'x' must be divided by 35.3147
  
  # ft^3 / s  *  1 m^3 / 35.3147 ft^3  =  m^3 / s
  
  return(x / 35.3147)
  
}



#' @title Convert m^3/s to cfs
#' 
#' @description
#' Convert the volume component from cubic meters to cubic feet
#' 
#' @details
#' 
#' ...
#' 
#' @usage ...
#' 
#' #' @param ... ...
#' 
#' @returns ...
#' 
#' @export
#' 
#' @examples
#' # ...
#' 
convert_m3s_to_cfs <- function (x) {
  
  # Confirm that 'x' is a numeric vector
  validate_parameter(x, type = "double", class = "vector")
  
  
  # There are 35.3147 ft^3 in 1 m^3
  
  # Therefore, to convert m^3/s to cfs, the values in 'x' must be multiplied by 35.3147
  
  # m^3 / s  *  35.3147 ft^3 / m^3  =  ft^3 / s
  
  return(x * 35.3147)
  
}



#' @title Convert in to mm
#' 
#' @description
#' Convert the length component from inches to millimeters
#' 
#' @details
#' 
#' ...
#' 
#' @usage ...
#' 
#' #' @param ... ...
#' 
#' @returns ...
#' 
#' @export
#' 
#' @examples
#' # ...
#' 
convert_in_to_mm <- function (x) {
  
  # Confirm that 'x' is a numeric vector
  validate_parameter(x, type = "double", class = "vector")
  
  
  # There are 25.4 millimeters in 1 inch
  
  # Therefore, to convert in to mm, the values in 'x' must be multiplied by 25.4
  
  # in  *  25.4 mm / in  =  mm
  
  return(x * 25.4)
  
}



#' @title Convert mm to in
#' 
#' @description
#' Convert the length component from millimeters to inches
#' 
#' @details
#' 
#' ...
#' 
#' @usage ...
#' 
#' #' @param ... ...
#' 
#' @returns ...
#' 
#' @export
#' 
#' @examples
#' # ...
#' 
convert_mm_to_in <- function (x) {
  
  # Confirm that 'x' is a numeric vector
  validate_parameter(x, type = "double", class = "vector")
  
  
  # There are 25.4 millimeters in 1 inch
  
  # Therefore, to convert mm to in, the values in 'x' must be divided by 25.4
  
  # mm  *  1 in / 25.4 mm  =  in
  
  return(x / 25.4)
  
}


