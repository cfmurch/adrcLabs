#'
#' Functions to read in the labs and the vitals
#' Also includes help functions for things like reading multiple files
#' or getting a list of files
#'
#'
#' Currently using one general purpose read_file function
#'
#'


#Helper function that does directory processing and returns a path to a folder or file
get_directory <- function(.dir, .work_dir = NULL, .file = NULL){

  #Note, we keep .file to default as none to default to returning a folder

  #Get the working directory if none listed
  if(is.null(.work_dir)) .work_dir <- getwd()

  #Set the path where the excel file is located
  .path <- paste(.work_dir, .dir, .file, sep="/")

  #Clean up the path name in case .dir is NULL
  .path <- stringr::str_replace_all(.path, "//", "/")

  #Return the path
  return(.path)

}





#Main read in file, checks if .xls* .csv or .txt file

read_file <- function(file_curr, .excel = TRUE, ...){

  #Check if Excel file, returns 1st sheet
  if(length(grep("\\.xls.?$", file_curr)) > 0) {
    #.out <- readxl::read_excel(file_curr, sheet = NULL)
    .out <- openxlsx::read.xlsx(file_curr, sheet = 1, fillMergedCells = FALSE)
    if(tibble::is_tibble(.out)) .out <- as.data.frame(.out)
  }

  #Check if csv
  if(length(grep("\\.csv$", file_curr)) > 0) {
    .out <- read.csv(file_curr, header = TRUE, stringsAsFactors = FALSE, check.names=FALSE)
  }

  #Check if tab-delimited txt file
  if(length(grep("\\.txt$", file_curr)) > 0) {
    .out <- read.table(file_curr, header = TRUE, sep="\t", stringsAsFactors = FALSE, check.names=FALSE)
  }

  #Return the object but cast an error if none of the above are found
  if(exists(".out")){ return(.out)
  } else {
    stop("Invalid file type: must be Excel, .csv or .txt\n")
  }

}


#A specific function to read in an Excel file with multiple sheets to a list

read_multi_file <- function(file_curr, .dir = "labs_data", ...){

  #Get the path with `get_directory`
  .path <- get_directory(.dir, .file = file_curr)

  #Get the Excel sheet names
  .excel_path <- readxl::excel_sheets(.path)

  #Use lapply to iterate over the sheets
  .out <- lapply(.excel_path, readxl::read_excel, path = .path)

  #Return the list of tibbles
  return(.out)
}





#A wrapper function that can call `read_file` multiple times to read in several files to a list

read_all_files <- function(.dir = "Input", ...){

  #Get the path with `get_directory`
  .path <- get_directory(.dir)

  #Get a list of all the file names in the directory
  all_files <- list.files(path = .path)
  all_files <- paste(.path, all_files, sep="/")

  #Iterate of the files and create a list
  .out_list <- lapply(all_files, read_file)

  #Return the list of files
  return(.out_list)

}


