Forecasting Share Price Index in the Health Sector using ARIMA (R)

📌 Project Overview

This research project focuses on forecasting health sector share price indices using ARIMA time-series modeling in R. The study was conducted using historical monthly index data from the Colombo Stock Exchange to support data-driven investment decision-making in a relatively stable market sector.

The objective was to identify and validate the most suitable ARIMA model for accurate forecasting through statistical testing, model diagnostics, and out-of-sample performance evaluation.

🎯 Objectives

Analyze time-series behavior of health sector share price indices

Test stationarity and model assumptions using statistical tests

Develop and compare multiple ARIMA models

Select the best forecasting model using accuracy and information criteria

Generate short-term forecasts for investment insight

🗂 Dataset

Source: Colombo Stock Exchange

Frequency: Monthly

Period Covered: March 2002 – March 2020

In-sample data: March 2002 – September 2019

Out-of-sample data: October 2019 – March 2020

🧪 Methods & Statistical Tests

The following statistical techniques were applied:

ARIMA time-series modeling

KPSS test for stationarity

Ljung–Box (Box–Pierce) test for white noise checking

Maximum Likelihood Estimation (MLE) for parameter estimation
📊 Model Evaluation Metrics

Models were compared using:

RMSE — Root Mean Square Error

MAE — Mean Absolute Error

MAPE — Mean Absolute Percentage Error

AIC — Akaike Information Criterion

BIC — Bayesian Information Criterion

🏆 Best Model Selected

After comparing candidate models, the best-performing model was:

ARIMA (0,2,1)(1,0,0)[12]

This model showed:

Lowest out-of-sample RMSE, MAE, and MAPE

Strong diagnostic test performance

Reliable short-term forecasting behavior
🔮 Forecast Insight

Forecast results indicate:

Moderate short-term fluctuations

Overall gradual upward movement in health sector indices

Potential investment opportunities in the sector

🛠 Tools & Technologies

R Programming

Time-series forecasting packages (forecast, tseries, etc.)

Statistical diagnostics and model validation techniques
