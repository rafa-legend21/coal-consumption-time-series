# import the necessary packages
library(tidyverse)
library(forecast)
library(tseries)
library(vars)

USCoal <- read.csv("C:/Users/wangc/Desktop/math545/Coal.csv", header = T)
Y.ca<-ts(USCoal[,3],start=c(2001,1),frequency=12)
Y.fl<-ts(USCoal[,4],start=c(2001,1),frequency=12)
Y.il<-ts(USCoal[,5],start=c(2001,1),frequency=12)
Y.nc<-ts(USCoal[,6],start=c(2001,1),frequency=12)
Y.pa<-ts(USCoal[,7],start=c(2001,1),frequency=12)

# Aspect 1: Deterministic and Stochastic time series components.
# Create a helper function for STL decomposition, ARIMA fitting, and plotting
analyze_state <- function(ts_data, state_name, file_prefix) {
  # STL decomposition
  stl_decomp <- stl(ts_data, s.window = "periodic")
  trend <- stl_decomp$time.series[,"trend"]
  seasonal <- stl_decomp$time.series[,"seasonal"]
  residuals_stl <- stl_decomp$time.series[,"remainder"]
  
  # Combine into a long-format data frame
  df <- data.frame(
    Time = as.numeric(time(ts_data)),
    Observed = as.numeric(ts_data),
    Trend = as.numeric(trend),
    Seasonal = as.numeric(seasonal),
    Residuals = as.numeric(residuals_stl)
  ) %>% pivot_longer(cols = -Time, names_to = "Component", values_to = "Value")
  
  # Plot STL decomposition using ggplot
  p <- ggplot(df, aes(x = Time, y = Value, color = Component)) +
    geom_line() +
    facet_wrap(~ Component, scales = "free_y", ncol = 1) +
    theme_minimal() +
    labs(title = paste("STL Decomposition of Coal Consumption in", state_name))
  
  ggsave(paste0("C:/Users/wangc/Desktop/math545/A5pic/", file_prefix, "_decomp.png"), 
         plot = p, width = 7, height = 5)

  # Fit ARIMA model
  fit <- auto.arima(ts_data, seasonal = TRUE)
  print(summary(fit))
  
  # Residual diagnostics plot
  png(paste0("C:/Users/wangc/Desktop/math545/A5pic/", file_prefix, "_residuals.png"), 
      width = 800, height = 600)
  tsdisplay(residuals(fit), lag.max = 36, 
            main = paste("Residual Diagnostics -", state_name))
  dev.off()
  
  return(list(fit = fit, stl = stl_decomp)) 
}

# Analyze each state
fit.ca <- analyze_state(Y.ca, "California", "ca")
fit.fl <- analyze_state(Y.fl, "Florida", "fl")
fit.il <- analyze_state(Y.il, "Illinois", "il")
fit.nc <- analyze_state(Y.nc, "North Carolina", "nc")
fit.pa <- analyze_state(Y.pa, "Pennsylvania", "pa")




# Aspect 2: Similarities and/or differences between the states
stl.ca <- fit.ca$stl$time.series
stl.fl <- fit.fl$stl$time.series
stl.il <- fit.il$stl$time.series
stl.nc <- fit.nc$stl$time.series
stl.pa <- fit.pa$stl$time.series

trend_df <- data.frame(
  Time = time(Y.ca),
  California = stl.ca[,"trend"],
  Florida    = stl.fl[,"trend"],
  Illinois   = stl.il[,"trend"],
  NC         = stl.nc[,"trend"],
  PA         = stl.pa[,"trend"]
)

seasonal_df <- data.frame(
  Time = time(Y.ca),
  California = stl.ca[,"seasonal"],
  Florida    = stl.fl[,"seasonal"],
  Illinois   = stl.il[,"seasonal"],
  NC         = stl.nc[,"seasonal"],
  PA         = stl.pa[,"seasonal"]
)

residual_df <- data.frame(
  Time = time(Y.ca),
  California = stl.ca[,"remainder"],
  Florida    = stl.fl[,"remainder"],
  Illinois   = stl.il[,"remainder"],
  NC         = stl.nc[,"remainder"],
  PA         = stl.pa[,"remainder"]
)

trend_long <- pivot_longer(trend_df, -Time, names_to = "State", values_to = "Trend")
seasonal_long <- pivot_longer(seasonal_df, -Time, names_to = "State", values_to = "Seasonal")
residual_long <- pivot_longer(residual_df, -Time, names_to = "State", values_to = "Residual")

#Plot 1: Trend Comparison
ggplot(trend_long, aes(x = Time, y = Trend)) +
  geom_line(color = "Darkgreen", size = 1.2) +  # thicker line
  facet_wrap(~ State, scales = "free_y", ncol = 1) +
  labs(
    title = "Trend Components by State (STL Decomposition)",
    x = "Year",
    y = "Trend"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    strip.text = element_text(face = "bold", size = 13),
    plot.title = element_text(hjust = 0.5, size = 16),
    panel.grid.major.y = element_line(color = "grey80"),
    panel.grid.minor = element_blank()
  )
ggsave("C:/Users/wangc/Desktop/math545/A5pic/trend_comparison_clean.png",
       width = 8, height = 10, bg = "white")

# Plot 2: Seasonal Comparison
ggplot(seasonal_long, aes(x = Time, y = Seasonal)) +
  geom_line(color = "red", size = 1.1) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  facet_wrap(~ State, scales = "free_y", ncol = 1) +
  labs(
    title = "Seasonal Components by State (STL Decomposition)",
    x = "Year",
    y = "Seasonal Effect"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    strip.text = element_text(size = 13, face = "bold"),
    plot.title = element_text(size = 16, hjust = 0.5),
    axis.title.y = element_text(size = 12),
    axis.title.x = element_text(size = 12),
    panel.grid.major.y = element_line(color = "grey85"),
    panel.grid.minor = element_blank(),
    panel.spacing = unit(1, "lines")
  )
ggsave("C:/Users/wangc/Desktop/math545/A5pic/seasonal_improved.png",
       width = 8, height = 10, bg = "white")

# Plot 3: Residuals Comparison
ggplot(residual_long, aes(x = Time, y = Residual)) +
  geom_line(color = "darkblue", size = 1.1) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  facet_wrap(~ State, scales = "free_y", ncol = 1) +
  labs(
    title = "Residual (Stochastic) Components by State (STL Decomposition)",
    x = "Year",
    y = "Residuals"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    strip.text = element_text(size = 13, face = "bold"),
    plot.title = element_text(size = 16, hjust = 0.5),
    axis.title.y = element_text(size = 12),
    axis.title.x = element_text(size = 12),
    panel.grid.major.y = element_line(color = "grey85"),
    panel.grid.minor = element_blank(),
    panel.spacing = unit(1, "lines")
  )
ggsave("C:/Users/wangc/Desktop/math545/A5pic/residuals_improved.png",
       width = 8, height = 10, bg = "white")


# Aspect 3: forecast monthly for year 2017
forecast_ca_2017 <- forecast(fit.ca$fit,h=12)
png("C:/Users/wangc/Desktop/math545/A5pic/forecast_ca2017.png",
    width = 800, height = 600)
# Plot the forecast object
plot(forecast_ca_2017,
     main = "Forecast for California (2017)",
     xlab = "Year", ylab = "Coal Consumption")

# Close the PNG device
dev.off()

forecast_fl_2017 <- forecast(fit.fl$fit,h=12)
png("C:/Users/wangc/Desktop/math545/A5pic/forecast_fl2017.png",
    width = 800, height = 600)
# Plot the forecast object
plot(forecast_fl_2017,
     main = "Forecast for Florida (2017)",
     xlab = "Year", ylab = "Coal Consumption")

# Close the PNG device
dev.off()


forecast_il_2017 <- forecast(fit.il$fit,h=12)
png("C:/Users/wangc/Desktop/math545/A5pic/forecast_il2017.png",
    width = 800, height = 600)
# Plot the forecast object
plot(forecast_il_2017,
     main = "Forecast for Illnois (2017)",
     xlab = "Year", ylab = "Coal Consumption")

# Close the PNG device
dev.off()

forecast_nc_2017 <- forecast(fit.nc$fit,h=12)
png("C:/Users/wangc/Desktop/math545/A5pic/forecast_nc2017.png",
    width = 800, height = 600)
# Plot the forecast object
plot(forecast_nc_2017,
     main = "Forecast for North Carolina (2017)",
     xlab = "Year", ylab = "Coal Consumption")

# Close the PNG device
dev.off()


forecast_pa_2017 <- forecast(fit.pa$fit,h=12)
png("C:/Users/wangc/Desktop/math545/A5pic/forecast_pa2017.png",
    width = 800, height = 600)
# Plot the forecast object
plot(forecast_pa_2017,
     main = "Forecast for Pennsylvania (2017)",
     xlab = "Year", ylab = "Coal Consumption")

# Close the PNG device
dev.off()

# Aspect 4: Granger Causality Tesing

# First pair: CA and FL
# Step1: First difference to make them stationary
d.ca <- diff(Y.ca);d.fl <-diff(Y.fl)

# Step2: Combine into multivariate time series
coal.df <- cbind(CA = d.ca, FL = d.fl)

# Step3: Check for stationarity
adf.test(d.ca) # p-value = 0.01 < 0.05
adf.test(d.fl) # p-value = 0.01 < 0.05
# This confirm that the differenced time series are all stationary.

# Step4: Select Optimal Lag Length
VARselect(coal.df, lag.max = 12, type = "const")$selection
# choose lag = 12 for Granger causality and VAR model building.

# Step5: Fit the VAR Model
var.model <- VAR(coal.df, p = 12, type = "const")

# Step6: Perform Granger Causality Tests
causes_fl <- causality(var.model,cause = "CA")
print(causes_fl$Granger)

# The Granger test for CA -> FL yields a p-value of 0.9209, suggesting that past 
# values of California's coal consumption does not provide statistically 
# significant information in forecasting Florida’s consumption.

causes_ca <- causality(var.model, cause = 'FL')
print(causes_ca$Granger)

# The Granger test for FL -> CA yields a p-value of 0.021, suggesting that past 
# values of California's coal consumption provide statistically significant 
# information in forecasting Florida’s consumption.

# Second pair: IL and PA
# Step1: First difference to make them stationary
d.il <- diff(Y.il); d.pa <- diff(Y.pa)

# Step2: Combine into multivariate time series
coal.df2 <- cbind(IL = d.il, PA = d.pa)

# Step3: Check for stationarity
adf.test(d.il) # p-value = 0.01 < 0.05
adf.test(d.pa) # p-value = 0.01 < 0.05
# This confirm that the differenced time series are all stationary.

# Step4: Select Optimal Lag Length
VARselect(coal.df2, lag.max = 12, type = "const")$selection
# choose lag = 12 for Granger causality and VAR model building.

# Step5: Fit the VAR Model
var.model2 <- VAR(coal.df2, p = 12, type = "const")

# Step6: Perform Granger Causality Tests
causes_il <- causality(var.model2,cause = "IL")
print(causes_il$Granger)

# The Granger test for IL -> PA yields a p-value of 0.01218, suggesting that past 
# values of California's coal consumption provide statistically significant 
# information in forecasting Florida’s consumption.

causes_pa <- causality(var.model2, cause = 'PA')
print(causes_pa$Granger)

# The Granger test for PA -> IL yields a p-value of 0.01218, suggesting that past 
# values of California's coal consumption provide statistically significant 
# information in forecasting Florida’s consumption.

# Third pair: NC and PA
# Step1: First difference to make them stationary
d.nc<- diff(Y.nc); d.pa <- diff(Y.pa)

# Step2: Combine into multivariate time series
coal.df3 <- cbind(NC = d.nc, PA = d.pa)

# Step3: Check for stationarity
adf.test(d.nc) # p-value = 0.01 < 0.05
adf.test(d.pa) # p-value = 0.01 < 0.05
# This confirm that the differenced time series are all stationary.

# Step4: Select Optimal Lag Length
VARselect(coal.df3, lag.max = 12, type = "const")$selection
# choose lag = 12 for Granger causality and VAR model building.

# Step5: Fit the VAR Model
var.model3 <- VAR(coal.df3, p = 12, type = "const")

# Step6: Perform Granger Causality Tests
causes_nc <- causality(var.model3,cause = "NC")
print(causes_nc$Granger)

# The Granger test for NC -> PA yields a p-value of 0.00428, suggesting that past 
# values of California's coal consumption provide statistically significant 
# information in forecasting Florida’s consumption.

causes_pa <- causality(var.model3, cause = 'PA')
print(causes_pa$Granger)

# The Granger test for PA -> IL yields a p-value of 0.3281, suggesting that past 
# values of California's coal consumption does not provide statistically 
# significant information in forecasting Florida’s consumption.