# Aggregate prepared daily website visits into monthly totals.
input_file <- "data/processed/webvisits_filtered.csv"
output_file <- "data/processed/webvisits_monthly_filtered.csv"

if (!file.exists(input_file)) {
  stop("Prepared daily input file not found: ", input_file)
}

daily_data <- read.csv(input_file, stringsAsFactors = FALSE)
required_columns <- c("date", "y")
missing_columns <- setdiff(required_columns, names(daily_data))
if (length(missing_columns)) {
  stop("Missing columns in daily input file: ", paste(missing_columns, collapse = ", "))
}

series_dates <- as.Date(daily_data$date)
series_values <- as.numeric(daily_data$y)
if (!nrow(daily_data) || anyNA(series_dates) || anyNA(series_values) ||
    any(!is.finite(series_values))) {
  stop("Daily input file contains invalid dates or values.")
}
if (anyDuplicated(series_dates)) {
  stop("Duplicate dates found in daily input file.")
}

date_order <- order(series_dates)
series_dates <- series_dates[date_order]
series_values <- series_values[date_order]
if (length(series_dates) > 1L && any(as.integer(diff(series_dates)) != 1L)) {
  stop("Daily input series must contain consecutive daily observations.")
}

year_month <- format(series_dates, "%Y-%m")
monthly_totals <- aggregate(series_values, by = list(year_month = year_month), FUN = sum)
month_start_dates <- as.Date(paste0(monthly_totals$year_month, "-01"))

monthly_series <- data.frame(
  date = month_start_dates,
  y = monthly_totals$x
)
monthly_series <- monthly_series[order(monthly_series$date), ]
row.names(monthly_series) <- NULL

dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
write.csv(monthly_series, output_file, row.names = FALSE)
message("Monthly series saved to ", output_file, " (", nrow(monthly_series), " months).")
