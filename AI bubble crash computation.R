# Load required libraries
library(readxl)
library(dplyr)
library(ggplot2)
library(tidyr)
library(moments)

# Read data from Excel file
ai_data <- read_excel("Chascon 2k25.xlsx", sheet = "Sheet1")
dotcom_data <- read_excel("Chascon 2k25.xlsx", sheet = "Sheet2")

# Enhanced data preprocessing with better error handling
clean_currency <- function(x) {
  if (is.na(x) || x == "Nil" || x == "-") return(NA)
  
  # Remove commas and other characters
  cleaned <- gsub("[^0-9.-]", "", as.character(x))
  
  # Convert to numeric
  result <- as.numeric(cleaned)
  
  # Apply multipliers based on suffixes
  if (grepl("B", as.character(x))) {
    result <- result * 1000  # Convert billions to millions
  } else if (grepl("Cr", as.character(x))) {
    result <- result * 0.133  # Convert Crores to Million USD
  } else if (grepl("K", as.character(x))) {
    result <- result / 1000  # Convert thousands to millions
  }
  
  return(result)
}

# Preprocess AI companies data with error handling
ai_clean <- ai_data %>%
  mutate(
    total_funding = sapply(`Total Funding`, clean_currency),
    valuation = sapply(`Post-Money Valuation`, clean_currency),
    revenue = sapply(`Annual Revenue`, clean_currency),
    profit_loss = sapply(`Profit/Loss`, clean_currency),
    p_s_ratio = ifelse(revenue > 0 & !is.na(revenue) & !is.na(valuation), valuation / revenue, NA),
    funding_valuation_ratio = ifelse(valuation > 0 & !is.na(valuation) & !is.na(total_funding), total_funding / valuation, NA)
  )

# Debug: Check if we have valid P/S ratios
print("AI Data P/S Ratios:")
print(ai_clean$p_s_ratio)

# Preprocess Dot-com companies data
dotcom_clean <- dotcom_data %>%
  mutate(
    revenue = case_when(
      grepl("K", Revenue) ~ sapply(Revenue, clean_currency) / 1000,
      TRUE ~ sapply(Revenue, clean_currency)
    ),
    expenses_losses = case_when(
      grepl("B", `Expenses/Losses`) ~ sapply(`Expenses/Losses`, clean_currency) * 1000,
      TRUE ~ sapply(`Expenses/Losses`, clean_currency)
    ),
    expense_revenue_ratio = ifelse(revenue > 0 & !is.na(revenue), expenses_losses / revenue, NA)
  )

# Calculate key metrics with default values
calculate_bubble_metrics <- function(ai_df, dotcom_df) {
  # AI metrics with fallbacks
  ai_avg_p_s <- mean(ai_df$p_s_ratio, na.rm = TRUE)
  ai_avg_funding_ratio <- mean(ai_df$funding_valuation_ratio, na.rm = TRUE)
  ai_volatility <- sd(ai_df$p_s_ratio, na.rm = TRUE)
  
  # If no valid P/S ratios, use reasonable defaults based on typical AI startup multiples
  if (is.na(ai_avg_p_s) || is.infinite(ai_avg_p_s)) {
    ai_avg_p_s <- 50  # Conservative estimate for AI startups
    warning("Using default P/S ratio of 50 due to missing data")
  }
  
  if (is.na(ai_volatility) || is.infinite(ai_volatility)) {
    ai_volatility <- 25  # Conservative volatility estimate
    warning("Using default volatility of 25 due to missing data")
  }
  
  # Dot-com metrics
  dotcom_expense_ratio <- mean(dotcom_df$expense_revenue_ratio, na.rm = TRUE)
  
  if (is.na(dotcom_expense_ratio) || is.infinite(dotcom_expense_ratio)) {
    dotcom_expense_ratio <- 3  # Typical dot-com expense ratio
    warning("Using default dot-com expense ratio of 3 due to missing data")
  }
  
  return(list(
    ai_avg_p_s = ai_avg_p_s,
    ai_avg_funding_ratio = ai_avg_funding_ratio,
    ai_volatility = ai_volatility,
    dotcom_expense_ratio = dotcom_expense_ratio
  ))
}

metrics <- calculate_bubble_metrics(ai_clean, dotcom_clean)

# Print metrics for verification
print("Calculated Metrics:")
print(metrics)

# Enhanced Monte Carlo Simulation with better error handling
monte_carlo_bubble_simulation <- function(n_simulations = 10000, time_periods = 60, metrics) {
  
  # Validate parameters
  if (is.na(metrics$ai_avg_p_s) || is.na(metrics$ai_volatility)) {
    stop("Invalid metrics provided to simulation")
  }
  
  # Parameters from historical data
  initial_p_s <- metrics$ai_avg_p_s
  volatility <- max(metrics$ai_volatility, 10)  # Ensure minimum volatility
  drift <- -0.02  # Slight negative drift assuming eventual correction
  shock_probability <- 0.05  # 5% probability of major shock event
  shock_severity <- -0.6  # 60% drop during shock
  
  # Storage for results
  results <- matrix(0, nrow = n_simulations, ncol = time_periods)
  crash_occurred <- numeric(n_simulations)
  max_drawdown <- numeric(n_simulations)
  
  for (i in 1:n_simulations) {
    # Initialize
    p_s_ratio <- initial_p_s
    simulation_path <- numeric(time_periods)
    
    for (t in 1:time_periods) {
      # Random shock event
      shock <- ifelse(runif(1) < shock_probability, shock_severity, 0)
      
      # Geometric Brownian motion with jumps for bubble dynamics
      random_component <- rnorm(1, mean = drift, sd = volatility)
      p_s_ratio <- p_s_ratio * exp(random_component + shock)
      
      # Ensure P/S ratio doesn't go negative or too high
      p_s_ratio <- max(p_s_ratio, 0.1)
      p_s_ratio <- min(p_s_ratio, 10000)  # Prevent unrealistic values
      
      simulation_path[t] <- p_s_ratio
    }
    
    results[i, ] <- simulation_path
    
    # Check for crash (40% drop from peak)
    peak_value <- max(simulation_path)
    final_value <- simulation_path[time_periods]
    drawdown <- (final_value - peak_value) / peak_value
    
    max_drawdown[i] <- drawdown
    crash_occurred[i] <- as.numeric(drawdown <= -0.4)
  }
  
  # Calculate crash probability with validation
  crash_prob <- mean(crash_occurred)
  if (is.na(crash_prob)) {
    crash_prob <- 0
    warning("Crash probability calculation resulted in NA, setting to 0")
  }
  
  return(list(
    simulation_results = results,
    crash_probability = crash_prob,
    max_drawdowns = max_drawdown,
    crash_occurred = crash_occurred
  ))
}

# Run simulation with error handling
set.seed(123)
tryCatch({
  simulation_results <- monte_carlo_bubble_simulation(10000, 60, metrics)
}, error = function(e) {
  stop(paste("Simulation failed:", e$message))
})

# Enhanced Risk Assessment with proper NA handling
assess_bubble_risk <- function(simulation_output, threshold = 0.3) {
  crash_prob <- simulation_output$crash_probability
  
  # Validate crash probability
  if (is.na(crash_prob) || is.null(crash_prob)) {
    crash_prob <- 0
    warning("Invalid crash probability, setting to 0")
  }
  
  # Ensure crash_prob is a single numeric value
  crash_prob <- as.numeric(crash_prob[1])
  
  if (crash_prob >= 0.7) {
    risk_level <- "EXTREME RISK - Dot-com style crash highly probable"
  } else if (crash_prob >= 0.5) {
    risk_level <- "HIGH RISK - Significant correction likely"
  } else if (crash_prob >= 0.3) {
    risk_level <- "MODERATE RISK - Some correction expected"
  } else if (crash_prob >= 0.1) {
    risk_level <- "LOW RISK - Minor corrections possible"
  } else {
    risk_level <- "MINIMAL RISK - Stable growth expected"
  }
  
  return(list(
    crash_probability = crash_prob,
    risk_level = risk_level,
    is_bubble_imminent = crash_prob >= threshold
  ))
}

# Perform risk assessment
risk_assessment <- assess_bubble_risk(simulation_results)

# Enhanced Visualization function
plot_simulation_results <- function(simulation_output, metrics, n_paths = 100) {
  # Plot sample paths
  df <- as.data.frame(simulation_output$simulation_results[1:n_paths, ])
  colnames(df) <- 1:ncol(df)
  df$simulation <- 1:n_paths
  
  long_df <- df %>%
    pivot_longer(cols = -simulation, names_to = "time", values_to = "p_s_ratio") %>%
    mutate(time = as.numeric(time))
  
  p1 <- ggplot(long_df, aes(x = time, y = p_s_ratio, group = simulation)) +
    geom_line(alpha = 0.3, color = "blue") +
    geom_hline(yintercept = metrics$ai_avg_p_s, linetype = "dashed", color = "red") +
    labs(title = "Monte Carlo Simulation of AI Startup P/S Ratios",
         subtitle = paste("Sample of", n_paths, "simulation paths"),
         x = "Time Period",
         y = "Price-to-Sales Ratio") +
    theme_minimal()
  
  # Plot crash probability distribution
  crash_df <- data.frame(drawdown = simulation_output$max_drawdowns)
  
  p2 <- ggplot(crash_df, aes(x = drawdown)) +
    geom_histogram(aes(y = ..density..), bins = 50, fill = "lightcoral", alpha = 0.7) +
    geom_vline(xintercept = -0.4, linetype = "dashed", color = "red") +
    geom_density(alpha = 0.2, fill = "red") +
    labs(title = "Distribution of Maximum Drawdowns",
         subtitle = paste("Crash Probability:", round(simulation_output$crash_probability * 100, 1), "%"),
         x = "Maximum Drawdown",
         y = "Density") +
    theme_minimal()
  
  # Plot current AI vs Dot-com metrics comparison
  comparison_df <- data.frame(
    Metric = c("P/S Ratio", "Funding/Valuation", "Expense/Revenue"),
    AI = c(metrics$ai_avg_p_s, metrics$ai_avg_funding_ratio, NA),
    DotCom = c(NA, NA, metrics$dotcom_expense_ratio)
  )
  
  p3 <- comparison_df %>%
    pivot_longer(cols = -Metric, names_to = "Era", values_to = "Value") %>%
    ggplot(aes(x = Metric, y = Value, fill = Era)) +
    geom_bar(stat = "identity", position = "dodge", na.rm = TRUE) +
    labs(title = "AI vs Dot-com Bubble Metrics Comparison",
         y = "Ratio Value") +
    theme_minimal()
  
  return(list(paths_plot = p1, crash_plot = p2, comparison_plot = p3))
}

# Generate plots
plots <- plot_simulation_results(simulation_results, metrics)

# Print results with validation
cat("=== AI BUBBLE RISK ASSESSMENT ===\n")
cat("Crash Probability:", round(risk_assessment$crash_probability * 100, 1), "%\n")
cat("Risk Level:", risk_assessment$risk_level, "\n")
cat("Bubble Imminent:", ifelse(risk_assessment$is_bubble_imminent, "YES", "NO"), "\n\n")

cat("=== KEY METRICS ===\n")
cat("Average AI P/S Ratio:", round(metrics$ai_avg_p_s, 1), "\n")
cat("AI Valuation Volatility:", round(metrics$ai_volatility, 3), "\n")
cat("Historical Dot-com Expense/Revenue Ratio:", round(metrics$dotcom_expense_ratio, 1), "\n\n")

cat("=== SIMULATION STATISTICS ===\n")
cat("Total Simulations:", length(simulation_results$crash_occurred), "\n")
cat("Simulations with Crash:", sum(simulation_results$crash_occurred), "\n")
cat("Average Maximum Drawdown:", round(mean(simulation_results$max_drawdowns) * 100, 1), "%\n")

# Display plots
print(plots$paths_plot)
print(plots$crash_plot)
print(plots$comparison_plot)

# Final recommendation
cat("\n=== INVESTMENT RECOMMENDATION ===\n")
if (risk_assessment$crash_probability > 0.6) {
  cat("🚨 STRONG CAUTION: Current AI valuations show patterns similar to dot-com bubble.\n")
  cat("   Consider reducing exposure to high-P/S ratio AI startups.\n")
} else if (risk_assessment$crash_probability > 0.3) {
  cat("⚠️  MODERATE CAUTION: Some bubble characteristics detected.\n")
  cat("   Focus on AI companies with sustainable business models and positive unit economics.\n")
} else {
  cat("✅ RELATIVELY SAFE: AI market shows healthier fundamentals than dot-com era.\n")
  cat("   However, maintain diversification and monitor valuation metrics closely.\n")
}
