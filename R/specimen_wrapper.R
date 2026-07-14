#'
#'
#'  This is the main wrapper function that makes the calls to the functions in the processing_specimens module
#'  Only a single sheet is used in this case, having been read in from one of the read_file options
#'  Very few functions are called, a wrapper is used for some minimal clean-up and for later expansion if needed
#'


#Assumes you begin with a dataframe that has been read in using one of the function in the read_in_files module

create_redcap_specimens <- function(.spec_file, date_curr,
                                    zeros = FALSE,
                                    record_field = "record_id", subject_id = "adc_sub_id",
                                    redcap_complete_string = "biospecimen_inventory_complete",
                                    redcap_complete_value = 2,
                                    ...){

  #A single file is assumed so just called the main processing file - include ... for things like event names if needed
  processed_specimen <- process_specimens(.spec_file, date_curr, ...)

  #The main utility is to make sure all NA's are replaced with blanks or zeros for printing
  if(zeros == TRUE){
    processed_specimen[is.na(processed_speciemen)] <- 0

  } else {
    processed_specimen[is.na(processed_specimen)] <- ""
  }

  #We need to match the ADCIDs to the record IDs for upload so we make a call to get the mapping
  id_map <- make_record_ids(ids_only = TRUE)
  id_map <- id_map[id_map[[subject_id]] %in% processed_specimen[[subject_id]],]

  #Then just do a simple merge (may want to consider a data.table merge if the data ever gets too big); do need to reorder for REDCap upload
  processed_specimen <- merge(id_map, processed_specimen, by = subject_id)
  processed_specimen <- processed_specimen[,c(which(colnames(processed_specimen) == record_field), which(colnames(processed_specimen) %not_in% record_field))]

  #Finally, if we're uploading to REDCap, we'll add the completion value
  if(!is.null(redcap_complete_string)) processed_specimen[[redcap_complete_string]] <- redcap_complete_value

  #Return the processed dataframe which can be written to a CSV
  return(processed_specimen)

}



