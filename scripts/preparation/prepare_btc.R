# Prepare daily Bitcoin closing price series from raw CSV data.
input_file <- "data/raw/btc.csv"
output_file <- "data/processed/prepared_series/btc_filtered.csv"

if (!file.exists(input_file)) {
  stop("Raw input file not found: ", input_file)
}

raw_data <- read.csv(input_file, sep = ",", header = TRUE, stringsAsFactors = FALSE)
required_columns <- c("Date", "Close")
missing_columns <- setdiff(required_columns, names(raw_data))
if (length(missing_columns)) {
  stop("Missing columns in raw file: ", paste(missing_columns, collapse = ", "))
}

prepared_series <- data.frame(
  date = as.Date(raw_data$Date),
  y = as.numeric(raw_data$Close)
)
prepared_series <- prepared_series[complete.cases(prepared_series), ]

# Retain only the most recent 120 daily observations.
prepared_series <- tail(prepared_series, 120)

dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
write.csv(prepared_series, output_file, row.names = FALSE)
message("Prepared series saved to ", output_file)
