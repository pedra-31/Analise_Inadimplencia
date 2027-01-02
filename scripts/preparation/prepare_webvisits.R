# Prepare daily unique website visits series from raw source file.
input_file <- "data/raw/daily-website-visitors.xls"
output_file <- "data/processed/prepared_series/webvisits_filtered.csv"

if (!file.exists(input_file)) {
  stop("Raw input file not found: ", input_file)
}

# Despite the .xls extension, the source dataset is comma-separated text.
raw_data <- read.csv(
  input_file,
  sep = ",",
  header = TRUE,
  stringsAsFactors = FALSE,
  check.names = FALSE
)
required_columns <- c("Date", "Unique.Visits")
missing_columns <- setdiff(required_columns, names(raw_data))
if (length(missing_columns)) {
  stop("Missing columns in raw file: ", paste(missing_columns, collapse = ", "))
}

clean_visits <- gsub(",", "", raw_data[["Unique.Visits"]], fixed = TRUE)
prepared_series <- data.frame(
  date = as.Date(raw_data$Date, format = "%m/%d/%Y"),
  y = as.numeric(clean_visits)
)
prepared_series <- prepared_series[complete.cases(prepared_series), ]
prepared_series <- prepared_series[order(prepared_series$date), ]

if (!nrow(prepared_series)) {
  stop("Raw file contains no valid observations.")
}
if (anyDuplicated(prepared_series$date)) {
  stop("Duplicate dates found in raw file.")
}
if (any(as.integer(diff(prepared_series$date)) != 1L)) {
  stop("Series must contain consecutive daily observations.")
}

dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
write.csv(prepared_series, output_file, row.names = FALSE)
message("Prepared series saved to ", output_file)
