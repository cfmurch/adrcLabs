#'
#'
#'
#' This is the set of functions used to process specimens sheet
#'
#' @importFrom data.table .SD
#'


process_specimens <- function(df_in, date_curr, make_aggregate = TRUE,

                              .dict = names_dict_spec, name_entry = "spec_names", label_entry = "spec_redcap_labels",

                              subject_name = c("ID", "Subject ID", "adrc_sub_id", "adc_sub_id"), subject_redcap_label = "adc_sub_id",
                              event_curr = "subject_data_arm_1", redcap_event_name = "redcap_event_name"){

  #Since Excel files can play funny, go a quick gsub to replace any period with a space
  colnames(df_in) <- gsub("\\.", " ", colnames(df_in))

  #Now check if multiple name columns are found
  if(length(which(colnames(df_in) %in% subject_name)) > 1){
    stop(writeLines(paste0("Multiple ID columns found in file, check and rerun\nColumns found:\n",
                           colnames(df_in)[which(colnames(df_in) %in% subject_name)], "\n\n")))
  }


  #Check if there are any additional columns in the input frame when compared to the dictionary
  spec_names_curr <- colnames(df_in)
  spec_names_curr <- spec_names_curr[-which(spec_names_curr %in% subject_name)] #Drop the single ID, leaving the specimens and any extraneous columns
  extra_names <- setdiff(spec_names_curr, .dict[[name_entry]])
  extra_names <- unique(c(extra_names, setdiff(.dict[[name_entry]], spec_names_curr)))

  #Print a warning if extra are found and drop from the dataframe
  if(length(extra_names) > 0) {
    warn_msg_curr <- writeLines(paste0("Additional column names found and will be dropped\n",
                                       "Please check specimen dictionary if necessary\n\nDropping columns: ", extra_names, "\n\n\n"))
    warning(warn_msg_curr)
    df_in <- df_in[,-which(colnames(df_in) %in% extra_names)]
    if(nrow(df_in) == 0) stop("All rows dropped, double-check column names")
  }

  #Check for aggregation if necessary
  id_col <- subject_name[which(subject_name %in% colnames(df_in))]
  if(make_aggregate == TRUE && length(unique(df_in[[id_col]])) < nrow(df_in)){
    df_in <- data.table::as.data.table(df_in)
    df_in <- df_in[, lapply(.SD, sum, na.rm=TRUE), by=id_col, .SDcols = intersect(colnames(df_in), spec_names_curr)]
    df_in <- as.data.frame(df_in)
  }




  #Assuming things line up, copy the dataframe for renaming
  df_out <- df_in

  #Recast the subject id columns
  colnames(df_out)[which(colnames(df_out) %in% subject_name)] <- subject_redcap_label

  #Rename the columns using the `vector_rename` function
  colnames(df_out) <- vector_rename(to_replace = colnames(df_out),
                                    reference_vector = .dict[[name_entry]], replace_vector = .dict[[label_entry]])



  #Get the subset of renamed columns that will have new tails as well as dates
  redcap_columns <- colnames(df_out)[colnames(df_out) %in% .dict[[label_entry]]]

  #Rename the columns to have a "count" tail
  colnames(df_out)[colnames(df_out) %in% redcap_columns] <-
    paste(colnames(df_out)[colnames(df_out) %in% redcap_columns], .dict[["count_tail"]], sep="_")



  #For the dates, create a matrix with the date coerced to a data frame
  df_dates <- data.frame(matrix(date_curr, ncol=length(redcap_columns), nrow=nrow(df_out)), stringsAsFactors = FALSE)

  #Need to make sure the date is being taken as a date and not as a numeric
  df_dates <- do.call(cbind.data.frame, lapply(df_dates, lubridate::as_date))
  #df_dates <- purrr::map_dfc(df_dates, lubrdiate::as_date)

  #Rename the dates accordingly and be sure to cast the dates as POSIXct
  colnames(df_dates) <- paste(redcap_columns, .dict[["date_tail"]], sep="_")

  #Bind `df_dates` to the main output data frame
  df_out_full <- cbind.data.frame(df_out, df_dates)



  #Add an event variable if necessary
  if(!is.null(event_curr)){
    df_out_full[[redcap_event_name]] <- event_curr
  }


  #Return the processed data frame
  return(df_out_full)

}



#A function to handle replacement of a vector

vector_rename <- function(to_replace, reference_vector, replace_vector){

  if(!is.vector(to_replace) & !is.vector(reference_vector) & !is.vector(replace_vector)){
    stop("Items to be replaced, references, and replacements must all be vectors")
  }

  #First index the names from the reference vector based on what should be replaced
  .idx <- which(reference_vector %in% to_replace)

  #Get the current references and replacements to be reordered
  reference_curr <- reference_vector[.idx]
  replace_curr <- replace_vector[.idx]

  #Make `labels_curr` a named vector with `replace_curr`
  names(replace_curr) <- reference_curr

  #Rename the elements in `to_replace`
  #This subsets `to_replace` by the names of `replace_curr` (i.e. `reference_curr`)...
  #...and then reorders `replace_curr` by using an order-match operation between replace_curr and `to_replace`
  to_replace[to_replace %in% names(replace_curr)] <- replace_curr[order(match(names(replace_curr), to_replace))]

  return(to_replace)

}




