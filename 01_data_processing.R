# 1. LOAD LIBRARIES
suppressPackageStartupMessages({
  library(tidyquant)
  library(tidyverse)
  library(TTR)
  library(slider)
  library(tidyr)
  library(lubridate)
})

# 2. DEFINE HELPER FUNCTIONS

#' Adds moving average columns to a data frame
#' 1 week = 5 trading days
process_data <- function(df, weeks = c(4, 16, 52), sizes = c(10, 75)) {
  
  df <- df %>%
    arrange(date) %>%
    
    # *** THIS IS THE NEW LINE ***
    # Fill any NAs in 'close' column using the previous day's value
    # This prevents the "non-leading NAs" error
    tidyr::fill(close, .direction = "down")
  
  # Add Moving Averages
  for (week in weeks) {
    days <- week * 5
    ma_col_name <- paste0("MA_", week, "w")
    df <- df %>%
      mutate(!!ma_col_name := SMA(close, n = days))
  }
  
  # Add Rolling Windows (using slider for exact window size)
  for (size in sizes) {
    mean_col_name <- paste0("rolling_mean_", size, "d")
    std_col_name <- paste0("rolling_std_", size, "d")
    
    df <- df %>%
      mutate(
        # We use na.rm = TRUE here to handle NAs safely
        !!mean_col_name := slide_dbl(close, ~mean(.x, na.rm = TRUE), .before = size - 1, .complete = TRUE),
        !!std_col_name := slide_dbl(close, ~sd(.x, na.rm = TRUE), .before = size - 1, .complete = TRUE)
      )
  }
  return(df)
}

#' Creates dummy time series for volume and price shocks
add_dummy_vars <- function(df) {
  # Use 'volume' column, ensure it exists
  if (!"volume" %in% colnames(df)) {
    warning("No 'volume' column found, filling with 0. (Likely an index)")
    df$volume <- 0
  }
  
  # *** ADDED A FILL FOR VOLUME AS WELL, just in case ***
  df <- df %>%
    tidyr::fill(volume, .direction = "down")
  
  df %>%
    mutate(
      # 3.1 Volume Shocks
      Volume_Prev_Day = lag(volume, 1),
      Volume_Change_Pct = (volume - Volume_Prev_Day) / Volume_Prev_Day,
      Volume_Shock = if_else(is.na(Volume_Change_Pct), 0, if_else(abs(Volume_Change_Pct) > 0.10, 1, 0)),
      Volume_Shock_Dir = case_when(
        Volume_Shock == 1 & Volume_Change_Pct > 0 ~ 1,
        Volume_Shock == 1 & Volume_Change_Pct < 0 ~ -1,
        TRUE ~ 0 # Default case
      ),
      
      # 3.2 Price Shocks (T vs T-1)
      Price_Prev_Day = lag(close, 1),
      Price_Change_Pct = (close - Price_Prev_Day) / Price_Prev_Day,
      Price_Shock = if_else(is.na(Price_Change_Pct), 0, if_else(abs(Price_Change_Pct) > 0.02, 1, 0)),
      Price_Shock_Dir = case_when(
        Price_Shock == 1 & Price_Change_Pct > 0 ~ 1,
        Price_Shock == 1 & Price_Change_Pct < 0 ~ -1,
        TRUE ~ 0
      ),
      
      # 3.3 Pricing Black Swan (same as 3.2)
      Black_Swan = Price_Shock,
      Black_Swan_Dir = Price_Shock_Dir,
      
      # 3.4 Price Shock w/o Volume Shock
      Price_Shock_No_Volume = if_else(Price_Shock == 1 & Volume_Shock == 0, 1, 0)
    ) %>%
    # Clean up helper columns
    select(-Volume_Prev_Day, -Volume_Change_Pct, -Price_Prev_Day, -Price_Change_Pct)
}


# 3. MAIN SCRIPT
main <- function() {
  
  # Define tickers and date range
  # Use Yahoo Finance tickers. "^CNXIT" is NIFTY IT.
  tickers <- c("INFY.NS", "TCS.NS", "^CNXIT")
  start_date <- "2015-01-01"
  end_date <- "2016-12-31"
  
  # Create data directory
  output_dir <- "data"
  if (!dir.exists(output_dir)) {
    dir.create(output_dir)
  }
  
  # Fetch data
  print("Fetching data from tidyquant...")
  all_data <- tq_get(tickers, from = start_date, to = end_date)
  
  # Group by stock and process
  print("Processing data...")
  processed_data <- all_data %>%
    group_by(symbol) %>%
    # Apply feature engineering
    group_modify(~ .x %>% 
                   process_data() %>% 
                   add_dummy_vars()) %>%
    ungroup()
  
  # Resample to handle unequal time series (stock holidays)
  print("Resampling and forward-filling for holidays...")
  resampled_data <- processed_data %>%
    group_by(symbol) %>%
    # Create a full sequence of weekdays
    complete(date = seq.Date(min(date), max(date), by = "day")) %>%
    filter(!weekdays(date) %in% c("Saturday", "Sunday")) %>%
    # Forward-fill missing values (for holidays)
    fill(everything(), .direction = "down") %>%
    ungroup()
  
  # Save processed data to CSVs
  # We split the combined tibble into separate files
  tickers_processed <- unique(resampled_data$symbol)
  
  for (ticker in tickers_processed) {
    ticker_data <- resampled_data %>% filter(symbol == ticker)
    
    # Clean ticker name for file
    file_ticker_name <- str_replace(ticker, "\\^", "")
    output_path <- file.path(output_dir, paste0(file_ticker_name, "_processed.csv"))
    
    write.csv(ticker_data, output_path, row.names = FALSE)
    print(paste("Successfully processed and saved data for", ticker, "to", output_path))
  }
}

# Run the main function
if (sys.nframe() == 0) {
  main()
}