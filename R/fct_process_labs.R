#'
#'
#' These are general purpose functions that are used in the `processing_labs` module
#'
#'
#'



#Some general process on the "ADC XXX" id that's used as a column name
adc_id_prep <- function(adc_id){

  #Make sure the ID is a string or factor
  if(!(is.character(adc_id) || is.factor(adc_id))) stop("ADCID must be a character string or factor")

  #Recast as character
  adc_id <- as.character(adc_id)

  #Eat white space
  adc_id <- stringr::str_replace_all(adc_id, "\\s", "")

  #Return processing ID
  return(adc_id)

}



#Function to get the vitals dates as a vector

get_labs_date <- function(.df, id_col, date_row, date_col_new = "labs_date",
                          gsub_string = "\\\r\\\n", drop_time = FALSE){

  #Get the row with the dates defined by `date_row`
  #Using dplyr here which as usual requires playing with quosures and symbols a bit
  dates_curr <- dplyr::filter(.df, !!as.symbol(id_col) == date_row)

  #Get the vector of date/times only
  dates_curr <- dplyr::select(dates_curr, -!!as.symbol(id_col))


  #Process the date into either an mdy object if time is dropped...
  dates_curr <- as.character(dates_curr)
  if(drop_time == TRUE){
    replace_string <- paste0(gsub_string, ".*")
    dates_curr <- gsub(replace_string, "", dates_curr)
    dates_curr <- lubridate::mdy(dates_curr)

  #...or cast as an mdy_hm object if time is kept
  } else {
    replace_string <- gsub_string
    dates_curr <- gsub(replace_string, " ", dates_curr)
    dates_curr <- lubridate::mdy_hm(dates_curr)
  }


  #Recast as a date object and make into a data.frame column
  dates_curr <- tibble::tibble(dates_curr)
  colnames(dates_curr) <- date_col_new

  #Return the date data.frame
  return(dates_curr)
}







