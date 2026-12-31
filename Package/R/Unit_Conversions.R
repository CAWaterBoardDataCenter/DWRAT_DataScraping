# These functions perform unit conversions

#### Functions ####


#' @title Convert ft^3 to AF
#' 
#' @description
#' Convert the volume component from cubic feet to acre-feet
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
convert_cf_to_af <- function (x) {
  
  # Confirm that 'x' is a numeric vector
  validate_parameter(x, type = "double", integer.is.double = TRUE, na.okay = TRUE)
  
  
  # There are 43559.9 ft^3 in 1 AF
  
  # Therefore, to convert cfs to AF/s, the values in 'x' must be divided by 43559.9
  
  # ft^3 / s  *  1 AF / 43559.9 ft^3  =  AF / s
  
  return(x / 43559.9)
  
}



#' @title Convert m^3 to AF
#' 
#' @description
#' Convert the volume component from cubic meters to acre-feet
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
convert_m3_to_af <- function (x) {
  
  # Confirm that 'x' is a numeric vector
  validate_parameter(x, type = "double", integer.is.double = TRUE, na.okay = TRUE)
  
  
  # There are 1233.48 m^3 in 1 AF
  
  # Therefore, to convert m^3/s to AF/s, the values in 'x' must be divided by 1233.48
  
  # m^3 / s  *  1 AF / 1233.48 m^3  =  AF / s
  
  return(x / 1233.48)
  
}



#' @title Convert ft^3 to m^3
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
convert_cf_to_m3 <- function (x) {
  
  # Confirm that 'x' is a numeric vector
  validate_parameter(x, type = "double", integer.is.double = TRUE, na.okay = TRUE)
  
  
  # There are 35.3147 ft^3 in 1 m^3
  
  # Therefore, to convert cfs to m^3s, the values in 'x' must be divided by 35.3147
  
  # ft^3 / s  *  1 m^3 / 35.3147 ft^3  =  m^3 / s
  
  return(x / 35.3147)
  
}



#' @title Convert m^3 to ft^3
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
convert_m3_to_cf <- function (x) {
  
  # Confirm that 'x' is a numeric vector
  validate_parameter(x, type = "double", integer.is.double = TRUE, na.okay = TRUE)
  
  
  # There are 35.3147 ft^3 in 1 m^3
  
  # Therefore, to convert m^3/s to cfs, the values in 'x' must be multiplied by 35.3147
  
  # m^3 / s  *  35.3147 ft^3 / m^3  =  ft^3 / s
  
  return(x * 35.3147)
  
}



#' @title Convert Celsius to Fahrenheit
#' 
#' @description
#' Convert temperature values from degrees Celsius to degrees Fahrenheit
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
convert_degC_to_degF <- function (x) {
  
  # Confirm that 'x' is a numeric vector
  validate_parameter(x, type = "double", integer.is.double = TRUE, na.okay = TRUE)
  
  
  # Convert from SI units to US Customary
  # deg-F = 9/5 * deg-C + 32
  return(9/5 * x + 32)
  
}



#' @title Convert Fahrenheit to Celsius
#' 
#' @description
#' Convert temperature values from degrees Fahrenheit to degrees Celsius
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
convert_degF_to_degC <- function (x) {
  
  # Confirm that 'x' is a numeric vector
  validate_parameter(x, type = "double", integer.is.double = TRUE, na.okay = TRUE)
  
  
  # Convert from US Customary to SI units
  # deg-C = 5/9 * (deg-F - 32)
  
  return(5/9 * (x - 32))
  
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
  validate_parameter(x, type = "double", integer.is.double = TRUE, na.okay = TRUE)
  
  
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
  validate_parameter(x, type = "double", integer.is.double = TRUE, na.okay = TRUE)
  
  
  # There are 25.4 millimeters in 1 inch
  
  # Therefore, to convert mm to in, the values in 'x' must be divided by 25.4
  
  # mm  *  1 in / 25.4 mm  =  in
  
  return(x / 25.4)
  
}



#' @title Convert "Per Second" to "Per Day"
#' 
#' @description
#' Convert time values in a denominator from seconds to days
#' 
#' @details
#' 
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
#' 
convert_per_sec_to_per_day <- function (x) {
  
  # Confirm that 'x' is a numeric vector
  validate_parameter(x, type = "double", integer.is.double = TRUE, na.okay = TRUE)
  
  
  # There are:
  # 60 seconds in one minute,
  # 60 minutes in one hour, and 
  # 24 hours in one day
  
  # If 'x' has units of "something / second", to convert this to "something / day",
  # we have to multiply by the above three numbers
  
  # ?/sec  *  60 sec/min  *  60 min/hr  *  24 hr/day  =  ?/day
  
  return(x * 60 * 60 * 24)
  
}
