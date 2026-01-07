# Time Series Analysis of U.S. Coal Consumption

This project applies time series modeling techniques to analyze and forecast
monthly coal consumption across five U.S. states using historical energy data.

## Overview
The analysis focuses on identifying long-term trends, seasonal patterns, and
state-specific stochastic dynamics. Forecasting models are evaluated using
diagnostic checks and prediction intervals to quantify uncertainty.

## Methods
- STL decomposition to separate trend, seasonality, and residual components
- Seasonal ARIMA (SARIMA) model selection and estimation
- Residual diagnostics using ACF/PACF and variance assessment
- 12-month forecasting with confidence intervals
- Granger causality tests and VAR modeling to examine inter-state dependence

## Key Findings
- Coal consumption exhibits strong seasonality and long-term declining trends
  across all states
- Volatility and model complexity vary substantially by state
- States with higher residual variance produce wider forecast uncertainty
- Inter-state dependencies suggest correlated consumption dynamics

## Tools
- R
- forecast
- tseries
- ggplot2

## Relevance
This project demonstrates applied time series modeling, forecasting under
uncertainty, and longitudinal data analysis—skills directly relevant to
actuarial applications such as experience studies, trend modeling, and
risk forecasting.
