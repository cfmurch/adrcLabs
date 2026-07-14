#'
#'
#'  This is the main wrapper function that makes the calls to the functions in the processing_labs module
#'
#'


#Assumes you begin with a dataframe that has been read in using one of the function in the read_in_files module

create_redcap_labs <- function(.labs_file, record_id_dat, ...){

  #Assumes .labs_file is a list, will be coerced to a list even it's a single object
  if(is.data.frame(.labs_file)) .labs_file <- list(.labs_file)


  #First call the clean up function, note each returned unit is itself a list
  #We also include the redcap records_id dataframe as an argument so we can properly map the record_id
  .labs_file <- lapply(.labs_file, labs_clean_up, records_df = record_id_dat)



  #We now have a list of lists - the outermost list corresponds to each file that was read in

  processed_labs_by_file <-
    lapply(seq_along(.labs_file), function(subj_curr){

      print(.labs_file[[subj_curr]]$ADCID)
      #Now that we're working with a single read in file for the current subject (subj_curr)
      #We note labs_clean_up has also returned a list
      #Now step through each date/column that corresponds to a given visit for subj_curr

      #So here's the list for the current subject, has their IDs, dates, and the dataframe of labs
      all_labs_by_subj <- .labs_file[[subj_curr]]

      #Step through the dates to process into a REDCap friendly format
      labs_by_date <-
        lapply(seq_len(nrow(all_labs_by_subj[["labs_dates"]])), function(date_curr_index){

          #Identify the current date (which is a dataframe with a single column so go by row then pull it out of the tibble)
          temp_date <- all_labs_by_subj[["labs_dates"]][date_curr_index,]
          temp_date <- dplyr::pull(temp_date)

          #Next pull the most likely event based on date proximity
          curr_event <- match_event(all_labs_by_subj[["ADCID"]], .date_curr = temp_date, record_dat = record_id_dat)

          #Get the corresponding labs column
          labs_index <- date_curr_index+1

          #Create the dataframe of labs to be processed consisting of the first column with lab names and the current values
          labs_curr <- all_labs_by_subj[["labs_df"]][,c(1,labs_index)]

          #With the date and dataframe, process the labs row-by-row
          processed_labs_curr <- lapply(seq_along(1:nrow(labs_curr)), function(row_index){
            row_curr <- process_labs_row(labs_curr[row_index,], date_curr = temp_date)
          })

          #Drop any nulls
          processed_labs_curr <- processed_labs_curr[!sapply(processed_labs_curr,is.null)]

          #Take this list and bind it together into a single row of a data frame
          processed_labs_curr <- do.call(cbind.data.frame, processed_labs_curr)

          #Finally, grab all the dates and return the earliest as the main form date
          form_dt <- processed_labs_curr[,grep("_dt", colnames(processed_labs_curr))]
          form_dt <- sort(t(form_dt))[1]
          form_dt <- format(as.POSIXct(form_dt), format="%Y-%m-%d")
          processed_labs_curr <- data.frame(redcap_repeat_instance = curr_event, lab_form_dt = form_dt, processed_labs_curr)

          #Return the single row with dates/values filled
          return(processed_labs_curr)

        })

      #Take the list of rows and rbind them, use dplyr's bind_rows since it can efficiently fill in missing columns
      processed_labs_by_date <- dplyr::bind_rows(labs_by_date)

      #By virtue of the match_event function we no longer need this portion

      # #Set the events as a vector, if only a single event is provided it will recycle the event
      # if(length(events) < nrow(processed_labs_by_date) & length(events) > 1){
      #   stop("Not enough events to populate, use a longer vector for 'events' argument or a single event")}
      #
      # if(length(events) == 1){ events_vec <- rep(events, nrow(processed_labs_by_date))
      # } else events_vec <- events[1:nrow(processed_labs_by_date)]

      #Add the REDCap record ID, ADC subject ID, and redcap_event
      processed_labs_by_date <- data.frame(record_id = all_labs_by_subj[["record_id"]],
                                           #adc_sub_id = all_labs_by_subj[["ADCID"]],   #Not needed with new repeat_instance structure
                                           redcap_event_name = "visit_info_arm_1",
                                           processed_labs_by_date,
                                           adc_lab_values_complete = 2,
                                           stringsAsFactors = FALSE)

      #Return the final data frame
      return(processed_labs_by_date)

    })


  #We now have a list of data frame with each entry in the list corresponding to a file that's been read in
  #We finish by rbinding these lists together, we use data.table's rbindlist to fill in blanks (dplyr's bind_rows has issues with type coersion)
  processed_labs_by_file <- data.table::rbindlist(processed_labs_by_file, fill = TRUE)

  return(processed_labs_by_file)

}

