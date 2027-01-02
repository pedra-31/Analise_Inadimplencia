# Aggregate daily unique website visits from the raw source file into monthly totals.
input_file <- "data/raw/daily-website-visitors.xls"
output_file <- "data/processed/prepared_series/webvisits_monthly_filtered.csv"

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
daily_series <- data.frame(
  date = as.Date(raw_data$Date, format = "%m/%d/%Y"),
  y = as.numeric(clean_visits)
)
daily_series <- daily_series[complete.cases(daily_series), ]
daily_series <- daily_series[order(daily_series$date), ]

if (!nrow(daily_series) || any(!is.finite(daily_series$y))) {
  stop("Raw file contains no valid finite observations.")
}
if (anyDuplicated(daily_series$date)) {
  stop("Duplicate dates found in raw file.")
}
if (length(daily_series$date) > 1L && any(as.integer(diff(daily_series$date)) != 1L)) {
  stop("Series must contain consecutive daily observations.")
}

year_month <- format(daily_series$date, "%Y-%m")
monthly_totals <- aggregate(daily_series$y, by = list(year_month = year_month), FUN = sum)
month_start_dates <- as.Date(paste0(monthly_totals$year_month, "-01"))

monthly_series <- data.frame(
  date = month_start_dates,
  y = monthly_totals$x
)
monthly_series <- monthly_series[order(monthly_series$date), ]

# Drop the first and last months because they contain partial daily coverage.
monthly_series <- monthly_series[-c(1L, nrow(monthly_series)), ]
row.names(monthly_series) <- NULL

dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
write.csv(monthly_series, output_file, row.names = FALSE)
message("Monthly series saved to ", output_file, " (", nrow(monthly_series), " months).")
