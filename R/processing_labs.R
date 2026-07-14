#'
#'
#' These are the main functions used to process the labs taken from IMPACT
#'
#'
#'




#Some processing to clean up the labs dataframe

labs_clean_up <- function(.labs_df, records_df,
                          id_col = 1, record_var = "record_id", adc_var = "adc_sub_id",
                          date_row = "Laboratory", drop_row_grep = "^(Patient|MRN)",
                          val_col = "Values", labs_col = "Labs", .dict = units_dict_labs){


  #1 - Get the ID

  #Get the ADC ID and process if needed
  adc_col <- colnames(.labs_df)[id_col]
  adc_id <- adc_id_prep(adc_col)

  #Map the record_id based on the ADC ID
  numeric_id <- unique(records_df[[record_var]][which(records_df[[adc_var]] == adc_id)])
  numeric_id <- as.numeric(numeric_id)



  #2 - Filter extraneous rows (patient / MRN) and columns (all the NA's)

  #First filter out the rows that begin with "Patient" or "MRN" using a grep
  .labs_df <- dplyr::filter(.labs_df, !grepl(drop_row_grep, !!as.symbol(adc_col)))


  #Continute by dropping any column with nothing but NA's, uses colSums on is.na() since dplyr doesn't have an obvious solution
  .labs_df <- .labs_df[,colSums(is.na(.labs_df)) != nrow(.labs_df)]

  #Drop any columns without a valid entry in the date row, see below for details on the original merge check
  .missing_date_idx <- which(is.na(.labs_df[which(.labs_df[,id_col] == date_row),]))
  if(length(.missing_date_idx) > 0) {
    .labs_df <- .labs_df[,-.missing_date_idx]
    cat(paste0("Possible missing dates found at column ", .missing_date_idx, " - Check file for ", adc_id, " e.g. possible merged columns"))
  }


  # #This whole bit below was a merge check that I'm not super pleased with and was my first attempt
  # #I'm keeping it written in for legacy purposes but for now I'm just dropping any columns that are missing the date field
  # #I might return to this later but readxl and openxlsx just aren't doing what I want with merged cells
  #
  # #Since merged cells can be a problem, drop any column that is missing a date field as a minimum requirement
  # .merge_check_idx <- which(is.na(.labs_df[which(.labs_df[,id_col] == date_row),]))
  # if(length(.merge_check_idx) > 0){
  #
  #   #To check if the column appears anywhere else, we do use lapply comparisons using all()
  #   #First get the comparison data frame
  #   .merge_check_df <- as.data.frame(.labs_df[3:nrow(.labs_df),-c(id_col, .merge_check_idx)])
  #
  #   #If multiple merged columns are found, just fix the file itself
  #   if(length(.merge_check_idx) > 1) stop("Merge index check is greater than one, check file for multiple merged columns")
  #
  #   .merge_check_all <- suppressWarnings(
  #     lapply(.merge_check_df, function(xx){
  #       all(as.data.frame(na.omit(.labs_df[3:nrow(.labs_df),.merge_check_idx])) == na.omit(xx))
  #     }))
  #
  #   #If an equatable column is found, drop it; otherwise send an error that the file should be checked for a missing date
  #   if(do.call(sum, .merge_check_all) > 0 ) {
  #     .labs_df <- .labs_df[,-.merge_check_idx]
  #   } else stop("Error in labs_clean_up - Possible missing date for column during merge check")
  # }

  #Use fcoalsce to merge columns if more than two are found
  if(ncol(.labs_df) > 2) {
    .labs_df[,2] <- data.table::fcoalesce(.labs_df[,-1])
    .labs_df <- .labs_df[,c(1:2)]
  }


  #Now we can drop all rows with any NA's - any of these options can work
  #They're all included here just for completion purposes

  #Option 1 - complete.cases using base R
  .labs_df <- .labs_df[complete.cases(.labs_df),]  # `.labs_df <- na.omit(.labs_df) does the same things, could also use rowSums if feeling fancy`

  #Option 2 - using dplyr::drop_na()
  # .labs_df <- dplyr::drop_na(.labs_df)

  #Option 3 - also using dplyr but uses `filter()` and `across(everything())` with an anonymous function
  # .labs_df <- dplyr::filter(.labs_df, .cols = dplyr::across(dplyr::everything()), .f = ~ !is.na(.x))





  #Rename all other columns to Values_1, Values_2, etc
  #These should be blank and are read in as "...2", "...3", etc
  .col_count <- ncol(.labs_df) - 1
  colnames(.labs_df)[-id_col] <- paste(val_col, c(1:.col_count), sep="_")




  #Get the dates in the dataframe using the `get_labs_date` function (see `fct_process_labs`)
  #Assumes the dates and on the same row as "Laboratory" based on the impact formatting
  labs_dates <- get_labs_date(.labs_df, id_col = adc_col, date_row = date_row)

  #Drop the date row, rename the primary column to labs_col
  .labs_df <- dplyr::filter(.labs_df, !!as.symbol(adc_col) != date_row)
  colnames(.labs_df)[id_col] <- labs_col

  #A final call does specialty name clean-up as needed, for example replacing "Insulin Level" with "Insulin"
  for(ii in seq_len(nrow(.dict[["lab_name_cleanup"]]))){
    .labs_df[[labs_col]] <- gsub(.dict[["lab_name_cleanup"]]$old_name[ii], .dict[["lab_name_cleanup"]]$new_name[ii], .labs_df[[labs_col]])
  }



  #With the clean-up done, return a list with the ADCID, numeric id, the dates and the cleaned data frame
  .labs_out <- list(adc_id, numeric_id, labs_dates, .labs_df)
  names(.labs_out) <- .dict[["clean_up_list_names"]]
  return(.labs_out)

}





#The primary processing function for labs for individual rows
#This is designed to handle a single set of values associated with a column of names

#row_curr is the row of the dataframe currently being processed, date_curr is for the current column/date
#All other arguments are labels and names


process_labs_row <- function(row_curr, date_curr,
                             labs_dict = units_dict_labs, labs_col = "Labs", redcap_dict = redcap_dict_labs){

  #First identify which lab is being processed by pulling the names from the `labs_col` column
  lab_curr <- row_curr[[labs_col]]

  #Get the label and units from the data dictionary
  label_curr <- labs_dict[["redcap_labels"]][labs_dict[["names"]] == lab_curr]
  units_curr <- labs_dict[["units"]][labs_dict[["names"]] == lab_curr]

  #Print an error if the current lab isn't found in the dictionary
  if(length(label_curr) == 0){
    writeLines(paste0("\nBiomarker not found in dictionary, please check source file - ", lab_curr,""))
    .input <- ""
    #Read in if to continue
    while(length(grep("Y(es)?|N(o)?", .input, ignore.case = TRUE)) == 0){
      .input <- readline("Drop row and continue? (Y/N)   ")
    }
    if(length(grep("Y(es)?", .input, ignore.case = TRUE))){
      return(NULL)
    } else stop(paste0("Stopping processing, please check source file for ", lab_curr))
  }



  #Initialize a list for output
  df_out <- vector(mode = "list", length = redcap_dict[["df_size"]])

  #Create the REDCap column label names for lab_curr (val, lvl, dt) using the redcap_dict_labs dictionary
  redcap_cols_temp <- paste0(redcap_dict[["redcap_header"]], label_curr, redcap_dict[["redcap_link"]], redcap_dict[["redcap_col_tails"]])
  names(df_out) <- redcap_cols_temp


  #Process the cell with values and levels
  values_curr <- process_labs_cell(row_curr[,colnames(row_curr)!=labs_col], numeric_lab = labs_dict[["numeric_lab"]][which(labs_dict[["redcap_labels"]] == label_curr)])
  #Hard assign the variables to make use of get0 in the next step
  value_curr <- values_curr$value
  level_curr <- values_curr$level


  #Populate the output list with the value, level, date and units
  #This is done by stepping through the redcap_dict object to match the tail names to the processed values, levels, etc
  for(ii in 1:length(redcap_dict[["processed_list_col_tails"]])){

    #This creates a grep string to match the name of the column e.g. "_dt$"
    var_curr <- paste0(redcap_dict[["redcap_col_tails"]][[ii]], "$")

    #This uses the same index to identify which value gets put into df_out
    df_out[[grep(var_curr, names(df_out))]] <- get0(redcap_dict[["processed_list_col_tails"]][[ii]])

  }
  rm(ii)


  #Bind the list together column-wise (need to use cbind.data.frame to avoid losing class) and return
  df_out <- do.call(cbind.data.frame, df_out)
  return(df_out)
}



#This is the function that processes a single lab cell to extract the value and the level

process_labs_cell <- function(cell_curr, lab_levels = c("H", "L"), normal_level = "N", value_rounding = 2, numeric_lab = FALSE){

  #Return an NA is the cell is blank
  if(is.na(cell_curr)) return(NA)

  #If the cell is a non-numeric, return the text field
  if(numeric_lab == FALSE) return(data.frame(value = cell_curr, level = "", stringsAsFactors = FALSE))

  #Extract the last character to see if it's a High or Low
  last_char <- stringr::str_sub(cell_curr, nchar(cell_curr), nchar(cell_curr))

  #Get the numeric values of the cell, which is going to be anything prior to a space
  number_curr <- gsub("\\s.*", "", cell_curr)

  #Check if it has a "<" or ">" in the value, otherwise cast it to a numeric
  if(length(grep("<|>", number_curr))==0) number_curr <- as.numeric(number_curr)

  #Round the number to value_rounding decimals, defaults to 2
  if(length(grep("\\.", number_curr))>0 & is.numeric(number_curr)) number_curr <- round(number_curr, value_rounding)

  #Check if last_char is NOT in the lab levels (default of "H", or "L") cast to an "N" for normal
  if(!(last_char %in% lab_levels)) last_char <- "N"


  #Return the value and the levels
  .out <- data.frame(value = number_curr, level = last_char, stringsAsFactors = FALSE)
  return(.out)

}







