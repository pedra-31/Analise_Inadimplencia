# Prepare monthly Central Bank credit default rate series from raw CSV data.
input_file <- "data/raw/serie_temporal_inadimplencia_total.csv"
output_file <- "data/processed/prepared_series/serie_temporal_inadimplencia_filtered.csv"

if (!file.exists(input_file)) {
  stop("Raw input file not found: ", input_file)
}

raw_data <- read.csv(
  input_file,
  sep = ";",
  header = FALSE,
  skip = 1,
  stringsAsFactors = FALSE
)
if (ncol(raw_data) < 2L) {
  stop("Raw input file must contain date and value columns.")
}

raw_data <- raw_data[, 1:2]
names(raw_data) <- c("raw_date", "raw_value")

prepared_series <- data.frame(
  date = as.Date(paste0("01/", raw_data$raw_date), format = "%d/%m/%Y"),
  y = as.numeric(gsub(",", ".", raw_data$raw_value, fixed = TRUE))
)
prepared_series <- prepared_series[complete.cases(prepared_series), ]

dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
write.csv(prepared_series, output_file, row.names = FALSE)
message("Prepared series saved to ", output_file)
