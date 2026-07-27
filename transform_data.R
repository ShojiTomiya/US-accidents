library(readr)
library(dplyr)
library(lubridate)

target_year <- 2017
output_path <- "US_Accidents_2017.csv"

args <- commandArgs(trailingOnly = TRUE)
input_file <- if (length(args) >= 1) args[1] else "US_Accidents_March23.csv" 

if (!file.exists(input_file)) {
  stop(
    "File not found: ", input_file, "\n",
    "Download dataset from https://www.kaggle.com/datasets/sobhanmoosavi/us-accidents ",
    "and type the path: Rscript transform_data.R file/to/path.csv"
  )
}

message("Filtering ", input_file, " to year ", target_year, "...")
if (file.exists(output_path)) file.remove(output_path)

first_chunk <- TRUE

filter_chunk <- function(chunk, pos) {
  chunk <- chunk %>%
    filter(year(ymd_hms(Start_Time, quiet = TRUE)) == target_year)

  if (nrow(chunk) > 0) {
    write_csv(chunk, output_path, append = !first_chunk)
    first_chunk <<- FALSE
  }
}

read_csv_chunked(
  input_file,
  callback = SideEffectChunkCallback$new(filter_chunk),
  chunk_size = 100000,
  col_types = cols(Start_Time = col_character(), .default = col_guess())
)

if (file.exists(output_path)) {
  message("Done -> ", output_path)
} else {
  warning(
    "No rows found ", target_year,
    ". Check Start_Time column format."
  )
}
