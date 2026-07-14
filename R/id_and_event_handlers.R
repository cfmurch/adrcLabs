#'
#'
#'  These are the functions that makes a call to REDCap to get the valid events and IDs
#'  We later have the function to identify the event closest to the a1 date for events
#'
#'







#Here's the function to pull the redcap records IDs against the ADC sub IDs

make_record_ids <- function(red_forms = c("subject_information", "a1_subject_demographics"),
                            red_fields = c("record_id", "adc_sub_id", "redcap_repeat_instance", "a1_form_dt"),
                            filled_columns = c("adc_sub_id"), key_var = "record_id",
                            event_validation_row = "a1_form_dt"){

  #Read-in the data
  redcap.conn <- redcapAPI::redcapConnection(url="https://redcap.dom.uab.edu/api/", token=Sys.getenv("REDCAP_NACC_API"))
  redcap_curr <- redcapAPI::exportRecords(redcap.conn, factors = FALSE, forms = red_forms)

  #Drop uneeded columns and empty rows
  redcap_curr <- redcap_curr[,colnames(redcap_curr) %in% red_fields]

  #Cast to data.table and fill down
  redcap_curr <- data.table::as.data.table(redcap_curr)
  redcap_curr[, (filled_columns) := lapply(.SD, function(.dat) nafill_redo(nafill_redo(.dat, type="locf"), type = "nocb")), by = key_var, .SDcols = filled_columns]
  #nafill still doesn't work on non-numerics
  redcap_curr <- data.frame(redcap_curr)


  redcap_curr <- redcap_curr[!is.na(redcap_curr[[event_validation_row]]),]

  return(redcap_curr)

}



match_event <- function(.id, .date_curr, record_dat, .id_var = "adc_sub_id", .event_var = "redcap_repeat_instance", .dt_var = "a1_form_dt"){

  #Subset the records dataframe by id
  .dat <- record_dat[record_dat[[.id_var]] == .id,]

  #If only one row, return the event
  if(nrow(.dat) == 1) return(.dat[[.event_var]])

  #Otherwise first get a vector of time differences from the current date
  time_diffs <- lubridate::as.difftime(.date_curr - .dat[[.dt_var]])

  #Get the index of the minimum of the absolute value (difference closest to 0)
  diff_idx <- which(time_diffs == min(abs(na.omit(time_diffs))) & !is.na(time_diffs))

  #Extract the valid event and return
  return(.dat[[.event_var]][diff_idx])

}





nafill_redo <- function(.vec, ...){

  #Just do nafill if numeric
  if(is.numeric(.vec)) return(data.table::nafill(.vec, type = ...))

  #Get the class and make the assign function as needed
  if(!is.factor(.vec)){
    .class <- class(.vec)
    .class <- .class[.class %not_in% "labelled"]
    .class_func <- get(paste0("as.", .class))
    .vec <- factor(.vec)
  }

  #Get the levels
  .levels <- levels(.vec)
  .levels_idx <- seq_along(.levels)

  #Make numeric
  .vec <- as.numeric(.vec)

  #Do the nafill
  .vec <- data.table::nafill(.vec, type = ...)

  #Recast to factor
  .vec <- factor(.vec, levels = .levels_idx, labels = .levels)

  #Make the original conformity if needed
  if(exists(.class)) .vec <- .class_func(.vec)

  return(.vec)

}


`%not_in%` <- Negate(`%in%`)

