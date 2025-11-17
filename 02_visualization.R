# 1. LOAD LIBRARIES
suppressPackageStartupMessages({
  library(tidyverse)
  library(plotly)
  library(stats)
  library(htmlwidgets)
  library(lubridate)
})

# 2. DEFINE HELPER FUNCTIONS

#' Creates a complex timeseries plot for the given stock/index data
plot_stock_timeseries <- function(df, ticker) {
  
  print(paste("Generating timeseries plot for", ticker))
  
  # Ensure date is in Date format
  df <- df %>% mutate(date = as.Date(date))
  
  # Plotly syntax is pipe-based
  p <- plot_ly(data = df, x = ~date) %>%
    
    # 2. Color timeseries in simple blue color
    add_lines(y = ~close, name = "Close Price", line = list(color = "#1f77b4")) %>%
    
    # Add 52-week MA
    add_lines(y = ~MA_52w, name = "52w MA", line = list(color = "#999999", dash = "dash"))
  
  # 3. Color timeseries between two volume shocks in Red
  shock_dates <- df$date[df$Volume_Shock == 1]
  if (length(shock_dates) > 1 & "volume" %in% colnames(df)) {
    for (i in 1:(length(shock_dates) - 1)) {
      segment_data <- df %>%
        filter(date >= shock_dates[i] & date <= shock_dates[i+1])
      
      p <- p %>% add_lines(
        data = segment_data,
        y = ~close,
        name = "Period Between Volume Shocks",
        line = list(color = "red", width = 3, opacity = 0.6),
        legendgroup = "vol_shock",
        showlegend = (i == 1) # Only show legend once
      )
    }
  }
  
  # 5. Mark Price Shock w/o Volume Shock
  shock_no_vol_df <- filter(df, Price_Shock_No_Volume == 1)
  if(nrow(shock_no_vol_df) > 0) {
    p <- p %>% add_markers(
      data = shock_no_vol_df,
      y = ~close,
      name = "Price Shock w/o Volume",
      marker = list(color = "orange", symbol = "triangle-up", size = 8)
    )
  }
  
  # Add layout and hover
  p <- p %>% layout(
    title = paste(ticker, "Close Price (2015-2016)"),
    xaxis = list(title = "Date"),
    yaxis = list(title = "Close Price (INR)"),
    hovermode = "x unified",
    legend = list(orientation = 'h', y = -0.2)
  )
  
  return(p)
}

#' Hand-crafts a Partial Autocorrelation (PACF) plot
plot_pacf <- function(series, ticker, nlags = 40) {
  
  print(paste("Generating PACF plot for", ticker))
  
  # Calculate PACF
  clean_series <- na.omit(series)
  pacf_data <- stats::pacf(clean_series, lag.max = nlags, plot = FALSE)
  
  # Create a data frame for plotting
  pacf_df <- data.frame(
    lag = pacf_data$lag[,1,1],
    pacf = pacf_data$acf[,1,1]
  )
  
  # Get confidence interval
  conf_int <- 0.95
  ci <- qnorm((1 + conf_int) / 2) / sqrt(length(clean_series))
  
  # Plot with Plotly
  pacf_plot <- plot_ly(data = pacf_df, x = ~lag, y = ~pacf) %>%
    # Plot stems
    add_segments(x = ~lag, xend = ~lag, y = 0, yend = ~pacf, name = "PACF", line = list(color = 'black')) %>%
    # Plot dots
    add_markers(name = "PACF Value", marker = list(color = '#1f77b4')) %>%
    # Plot confidence interval lines
    add_lines(y = ci, name = "95% CI", line = list(color = "blue", dash = "dash")) %>%
    add_lines(y = -ci, name = "95% CI", line = list(color = "blue", dash = "dash"), showlegend = FALSE) %>%
    add_lines(y = 0, name = "Zero Line", line = list(color = "gray"), showlegend = FALSE) %>%
    layout(
      title = paste(ticker, "- Partial Autocorrelation (PACF)"),
      xaxis = list(title = "Lag"),
      yaxis = list(title = "PACF"),
      showlegend = FALSE
    )
  
  return(pacf_plot)
}


# 3. MAIN SCRIPT
main <- function() {
  data_dir <- "data"
  plot_dir <- "plots"
  
  if (!dir.exists(plot_dir)) {
    dir.create(plot_dir)
  }
  
  # Use the file names
  tickers <- c("INFY.NS", "TCS.NS", "CNXIT")
  
  for (ticker in tickers) {
    file_path <- file.path(data_dir, paste0(ticker, "_processed.csv"))
    
    if (!file.exists(file_path)) {
      warning(paste("File not found:", file_path, ". Skipping visualization."))
      next
    }
    
    print(paste("Loading data for", ticker, "..."))
    df <- read.csv(file_path)
    
    # 1. Create Timeseries Plot
    ts_plot <- plot_stock_timeseries(df, ticker)
    
    # 2. Create PACF Plot
    pacf_plot <- plot_pacf(df$close, ticker)
    
    # 3. Combine and save
    output_filename <- file.path(plot_dir, paste0(ticker, "_plots.html"))
    
    # Combine plots vertically
    combined_plot <- subplot(ts_plot, pacf_plot, nrows = 2, heights = c(0.7, 0.3),
                             titleY = TRUE, shareX = TRUE)
    
    saveWidget(combined_plot, output_filename, selfcontained = TRUE)
    print(paste("Successfully saved plots to", output_filename))
  }
}

# Run the main function
if (sys.nframe() == 0) {
  main()
}