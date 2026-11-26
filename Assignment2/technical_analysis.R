
# BDA400 - Assignment 2
# Technical Analysis using R

# Load required packages
library(quantmod)
library(TTR)

# Read stock symbols
portfolio <- readLines("Assignment2/portfolio.txt")

# Function to load stock data
load_stock_data <- function(file_name = "Assignment2/portfolio.txt") {
  
  symbols <- readLines(file_name)
  
  stock_data <- list()
  
  for (symbol in symbols) {
    
    data <- tryCatch(
      getSymbols(
        symbol,
        src = "yahoo",
        auto.assign = FALSE
      ),
      error = function(e) NULL
    )
    
    if (!is.null(data)) {
      
      stock_df <- data.frame(
        Date = index(data),
        Open = as.numeric(Op(data)),
        High = as.numeric(Hi(data)),
        Low = as.numeric(Lo(data)),
        Close = as.numeric(Cl(data)),
        Volume = as.numeric(Vo(data)),
        Adjusted = as.numeric(Ad(data))
      )
      
      stock_data[[symbol]] <- stock_df
      
      cat(symbol, "data loaded successfully\n")
      
    } else {
      cat("Could not load data for", symbol, "\n")
    }
  }
  
  return(stock_data)
}

# Function to calculate mode
calculate_mode <- function(x) {
  
  x <- x[!is.na(x)]
  
  if (length(x) == 0) {
    return(NA)
  }
  
  values <- unique(x)
  counts <- tabulate(match(x, values))
  
  return(values[which.max(counts)])
}

# Function to calculate statistics
calculate_statistics <- function(stock_df) {
  
  prices <- stock_df$Adjusted
  prices <- prices[!is.na(prices)]
  
  moving_average <- SMA(prices, n = 20)
  
  statistics <- data.frame(
    Moving_Average = tail(moving_average, 1),
    Mean = mean(prices),
    Mode = calculate_mode(prices),
    Median = median(prices),
    Standard_Deviation = sd(prices)
  )
  
  return(statistics)
}

# Function to display stock data
display_stock_data <- function(stock_data) {
  
  for (symbol in names(stock_data)) {
    
    cat("\nStock Symbol:", symbol, "\n")
    
    print(head(stock_data[[symbol]]))
    
    cat("\nStock Statistics:\n")
    
    print(calculate_statistics(stock_data[[symbol]]))
  }
}

my_stocks <- load_stock_data()

display_stock_data(my_stocks)


# Function to display stock price charts

plot_stock_data <- function(stock_data) {
  
  for (symbol in names(stock_data)) {
    
    stock_df <- stock_data[[symbol]]
    
    moving_average <- SMA(stock_df$Adjusted, n = 20)
    
    plot(
      stock_df$Date,
      stock_df$Adjusted,
      type = "l",
      main = paste("Stock Price:", symbol),
      xlab = "Date",
      ylab = "Adjusted Price",
      lwd = 1
    )
    
    lines(
      stock_df$Date,
      moving_average,
      lty = 2,
      lwd = 2
    )
    
    legend(
      "topleft",
      legend = c("Adjusted Price", "20-Day Moving Average"),
      lty = c(1, 2),
      bty = "n"
    )
  }
}

# Display charts
plot_stock_data(my_stocks)


# Save all stock charts in one PDF file

pdf("Assignment2/stock_charts.pdf",
    width = 10,
    height = 6)

plot_stock_data(my_stocks)

dev.off()


# Calculate statistics for all stocks

all_statistics <- data.frame()

for (symbol in names(my_stocks)) {
  
  stock_stats <- calculate_statistics(my_stocks[[symbol]])
  
  stock_stats$Symbol <- symbol
  
  all_statistics <- rbind(
    all_statistics,
    stock_stats
  )
}

# Save statistics to CSV
write.csv(
  all_statistics,
  "Assignment2/stock_statistics.csv",
  row.names = FALSE
)

# Display the results
print(all_statistics)

