#Load Packages
library(readr)
library(tidyverse)
library(tidyr)
library(dplyr)
library(ggplot2)
library(tseries)
library(FinTS)
library(moments)
library(forecast)
library(patchwork)
library(nortest)
library(urca)
library(forecast)


#Load data
df_data<-read.csv("C:\\Users\\HP\\OneDrive\\Desktop\\Master Class\\Financial time series\\FTS CAT1\\NSE Daily Prices 2020-2025 (SCOM, EQTY, KEGN, NASI).csv")

#Data Cleaning
df_SEK<-df_data%>%
  select("Date","SCOM","EQTY","KEGN")%>%
  arrange(Date)%>%
  filter(complete.cases(.))%>%
  distinct(Date,.keep_all = TRUE)

view(df_SEK) 

# Check number of observations
nrow(df_SEK)

# Daily arithmetic and continuously compounded returns for each asset.

# Arrange data chronologically and calculate returns
df_returns <- df_SEK %>%
  arrange(Date) %>%
  mutate(
    # Safaricom PLC
    SCOM_AR = (SCOM - lag(SCOM)) / lag(SCOM),
    SCOM_LR = log(SCOM / lag(SCOM)),
    
    # Equity Group Holdings PLC
    EQTY_AR = (EQTY - lag(EQTY)) / lag(EQTY),
    EQTY_LR = log(EQTY / lag(EQTY)),
    
    # KenGen PLC
    KEGN_AR = (KEGN - lag(KEGN)) / lag(KEGN),
    KEGN_LR = log(KEGN / lag(KEGN)),
    
  )

# Remove the first observation with missing returns
df_returns <- df_returns %>%
  drop_na(
    SCOM_AR, SCOM_LR,
    EQTY_AR, EQTY_LR,
    KEGN_AR, KEGN_LR,
  )

# View calculated returns
View(df_returns)

# Display first six observations
head(df_returns)


# Time series Plots

# Convert price data into long format
price_data <- df_returns %>%
  select(Date, SCOM, EQTY, KEGN) %>%
  pivot_longer(
    cols = c(SCOM, EQTY, KEGN),
    names_to = "Asset",
    values_to = "Price"
  )

# Convert log returns into long format
return_data <- df_returns %>%
  select(Date, SCOM_LR, EQTY_LR, KEGN_LR) %>%
  pivot_longer(
    cols = c(SCOM_LR, EQTY_LR, KEGN_LR),
    names_to = "Asset",
    values_to = "Log_Return"
  ) %>%
  mutate(
    Asset = recode(Asset,
                   SCOM_LR = "Safaricom",
                   EQTY_LR = "Equity Group",
                   KEGN_LR = "KenGen")
  )

# Absolute returns
absolute_data <- return_data %>%
  mutate(Absolute_Return = abs(Log_Return))

# Squared returns
squared_data <- return_data %>%
  mutate(Squared_Return = Log_Return^2)


#Daily stock prices Plots
ggplot(price_data, aes(x = Date, y = Price,group = Asset)) +
  geom_line() +
  facet_wrap(~Asset, scales = "free_y", ncol = 1) +
  labs(
    title = "Daily Stock Prices",
    x = "Date",
    y = "Stock Price (KES)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold")
  )


#Daily Log Return Plots

ggplot(return_data, aes(x = Date, y = Log_Return,group = Asset)) +
  geom_line() +
  facet_wrap(~Asset, scales = "free_y", ncol = 1) +
  labs(
    title = "Daily Log Returns",
    x = "Date",
    y = "Log Return"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold")
  )


#Absolute Return plots

ggplot(absolute_data, aes(x = Date, y = Absolute_Return,group = Asset)) +
  geom_line() +
  facet_wrap(~Asset, scales = "free_y", ncol = 1) +
  labs(
    title = "Absolute Daily Returns",
    x = "Date",
    y = "Absolute Log Return"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold")
  )

#Squared Return Plots

ggplot(squared_data, aes(x = Date, y = Squared_Return,group = Asset)) +
  geom_line() +
  facet_wrap(~Asset, scales = "free_y", ncol = 1) +
  labs(
    title = "Squared Daily Returns",
    x = "Date",
    y = "Squared Log Return"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold")
  )

# Descriptive statistics for each Asset

# Convert log returns into long format
returns_long <- df_returns %>%
  select(Date, SCOM_LR, EQTY_LR, KEGN_LR) %>%
  pivot_longer(
    cols = -Date,
    names_to = "Asset",
    values_to = "Return"
  ) %>%
  mutate(
    Asset = recode(
      Asset,
      SCOM_LR = "Safaricom",
      EQTY_LR = "Equity Group",
      KEGN_LR = "KenGen",
    )
  ) %>%
  filter(is.finite(Return))

# Skewness and kurtosis
calculate_skewness <- function(x) {
  mean((x - mean(x))^3) / sd(x)^3 *
    ((length(x) - 1)^1.5 / length(x)^1.5)
}

calculate_kurtosis <- function(x) {
  mean((x - mean(x))^4) / mean((x - mean(x))^2)^2 - 3
}

# Descriptive statistics
descriptive_stats <- returns_long %>%
  group_by(Asset) %>%
  summarise(
    Observations = n(),
    Mean = mean(Return),
    Standard_Deviation = sd(Return),
    Minimum = min(Return),
    Maximum = max(Return),
    Skewness = calculate_skewness(Return),
    Excess_Kurtosis = calculate_kurtosis(Return),
    .groups = "drop"
  )

# Results
print(descriptive_stats)

# Annualized return and volatility


# Annualized return and volatility
annualized_stats <- returns_long %>%
  group_by(Asset) %>%
  summarise(
    Daily_Mean = mean(Return),
    Daily_SD = sd(Return),
    
    Annualized_Log_Return = 252 * Daily_Mean,
    
    Annualized_Return_Percent =
      (exp(252 * Daily_Mean) - 1) * 100,
    
    Annualized_Volatility_Percent =
      Daily_SD * sqrt(252) * 100,
    
    .groups = "drop"
  )

# Annualized results
print(annualized_stats,n=Inf,width = Inf)


# Distribution of Returns and statistical Techniques

# Normal density curves  for each asset
normal_curves <- returns_long %>%
  group_by(Asset) %>%
  summarise(
    mu = mean(Return),
    sigma = sd(Return),
    lower = min(Return),
    upper = max(Return),
    .groups = "drop"
  ) %>%
  rowwise() %>%
  do(data.frame(
    Asset = .$Asset,
    Return = seq(.$lower, .$upper, length.out = 300),
    Normal_Density = dnorm(
      seq(.$lower, .$upper, length.out = 300),
      mean = .$mu,
      sd = .$sigma
    )
  )) %>%
  ungroup()

# Histogram with individual normal curves
ggplot(returns_long, aes(x = Return)) +
  geom_histogram(
    aes(y = after_stat(density)),
    bins = 40,
    fill = "skyblue",
    color = "black"
  ) +
  geom_line(
    data = normal_curves,
    aes(x = Return, y = Normal_Density),
    color = "red",
    linewidth = 1
  ) +
  facet_wrap(~Asset, scales = "free", ncol = 1) +
  labs(
    title = "Daily Log Returns with Normal Distribution Curves",
    x = "Log Returns",
    y = "Density"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),panel.grid = element_blank())

# Organise return series
returns <- list(
  "Equity Group" = na.omit(df_returns$EQTY_LR),
  "KenGen" = na.omit(df_returns$KEGN_LR),
  "Safaricom" = na.omit(df_returns$SCOM_LR)
)
# Organize stock prices
prices <- list(
  "Safaricom" = na.omit(df_SEK$SCOM),
  "Equity Group" = na.omit(df_SEK$EQTY),
  "KenGen" = na.omit(df_SEK$KEGN)
)


# Jarque-Bera test
jb_results <- lapply(returns, jarque.bera.test)

# Anderson-Darling test
ad_results <- lapply(returns, ad.test)

# Extract results
normality_results <- data.frame(
  Asset = names(returns),
  JB_Statistic = sapply(jb_results, function(x) as.numeric(x$statistic)),
  JB_P_Value = sapply(jb_results, function(x) x$p.value),
  AD_Statistic = sapply(ad_results, function(x) as.numeric(x$statistic)),
  AD_P_Value = sapply(ad_results, function(x) x$p.value)
)

print(normality_results)

# Stylized facts and stochastic properties of financial time series

# ADF tests on stock prices
adf_price <- lapply(prices, adf.test)

# Extract results
price_results <- data.frame(
  Asset = names(prices),
  ADF_Statistic = sapply(adf_price, function(x)
    as.numeric(x$statistic)),
  P_Value = sapply(adf_price, function(x)
    x$p.value)
)

price_results <- price_results %>%
  mutate(Decision = ifelse(
    P_Value < 0.05,
    "Reject H0",
    "Fail to reject H0"
  ))

print(price_results, row.names = FALSE)

# ADF tests on financial returns
adf_return <- lapply(returns, adf.test)

# Extract results
return_results <- data.frame(
  Asset = names(returns),
  ADF_Statistic = sapply(adf_return, function(x)
    as.numeric(x$statistic)),
  P_Value = sapply(adf_return, function(x)
    x$p.value)
)

return_results <- return_results %>%
  mutate(Decision = ifelse(
    P_Value < 0.05,
    "Reject H0",
    "Fail to reject H0"
  ))

print(return_results, row.names = FALSE)
# ACF plots of financial returns
par(mfrow = c(3, 1))

for (asset in names(returns)) {
  acf(returns[[asset]],
      main = paste("ACF of", asset, "Returns"))
}

par(mfrow = c(1, 1))
# Ljung-Box tests on returns
lb_returns <- lapply(returns, function(x)
  Box.test(x, lag = 20, type = "Ljung-Box"))

# Extract results
lb_return_results <- data.frame(
  Asset = names(returns),
  LB_Statistic = sapply(lb_returns, function(x)
    as.numeric(x$statistic)),
  P_Value = sapply(lb_returns, function(x)
    x$p.value)
)

lb_return_results <- lb_return_results %>%
  mutate(Decision = ifelse(
    P_Value < 0.05,
    "Reject H0",
    "Fail to reject H0"
  ))

print(lb_return_results, row.names = FALSE)
# ACF plots of squared returns
par(mfrow = c(3, 1))

for (asset in names(returns)) {
  acf(returns[[asset]]^2,
      main = paste("ACF of Squared", asset, "Returns"))
}

par(mfrow = c(1, 1))
# Ljung-Box tests on squared returns
lb_squared <- lapply(returns, function(x)
  Box.test(x^2, lag = 20, type = "Ljung-Box"))

# Extract results
lb_squared_results <- data.frame(
  Asset = names(returns),
  LB_Statistic = sapply(lb_squared, function(x)
    as.numeric(x$statistic)),
  P_Value = sapply(lb_squared, function(x)
    x$p.value)
)

lb_squared_results <- lb_squared_results %>%
  mutate(Decision = ifelse(
    P_Value < 0.05,
    "Reject H0",
    "Fail to reject H0"
  ))

print(lb_squared_results, row.names = FALSE)
# ARCH-LM tests
arch_results <- lapply(returns, function(x)
  ArchTest(x, lags = 12))

# Extract results
arch_table <- data.frame(
  Asset = names(returns),
  ARCH_Statistic = sapply(arch_results, function(x)
    as.numeric(x$statistic)),
  P_Value = sapply(arch_results, function(x)
    x$p.value)
)

arch_table <- arch_table %>%
  mutate(Decision = ifelse(
    P_Value < 0.05,
    "Reject H0",
    "Fail to reject H0"
  ))

print(arch_table, row.names = FALSE)
# Jarque-Bera tests
jb_results <- lapply(returns, jarque.bera.test)

# Extract results
jb_table <- data.frame(
  Asset = names(returns),
  
  JB_Statistic = sapply(jb_results, function(x)
    as.numeric(x$statistic)),
  
  JB_P_Value = sapply(jb_results, function(x)
    x$p.value),
  
  Skewness = sapply(returns, skewness),
  
  Excess_Kurtosis = sapply(returns, kurtosis) - 3
)

jb_table <- jb_table %>%
  mutate(
    Normality_Decision = ifelse(
      JB_P_Value < 0.05,
      "Reject Normality",
      "Fail to reject Normality"
    ),
    Tail_Interpretation = ifelse(
      Excess_Kurtosis > 0,
      "Heavy-tailed",
      ifelse(
        Excess_Kurtosis < 0,
        "Light-tailed",
        "Normal-like kurtosis"
      )
    )
  )

print(jb_table, digits = 6, row.names = FALSE)

# Examine whether the log prices of the selected assets are consistent with a random walk with or without drift.

# Extract stock prices and calculate log prices

log_prices <- data.frame(
  Safaricom = log(df_SEK$SCOM),
  Equity_Group = log(df_SEK$EQTY),
  KenGen = log(df_SEK$KEGN)
)

# Remove incomplete observations
log_prices <- na.omit(log_prices)
# Calculate first differences of log prices

log_returns <- data.frame(
  Safaricom = diff(log_prices$Safaricom),
  Equity_Group = diff(log_prices$Equity_Group),
  KenGen = diff(log_prices$KenGen)
)
# Estimate random walk with drift

rw_drift <- lapply(log_returns, function(x) {
  lm(x ~ 1)
})

# Display model summaries
summary(rw_drift$Safaricom)
summary(rw_drift$Equity_Group)
summary(rw_drift$KenGen)
# Estimate random walk without drift

rw_no_drift <- lapply(log_returns, function(x) {
  lm(x ~ 0)
})

# Display model summaries
summary(rw_no_drift$Safaricom)
summary(rw_no_drift$Equity_Group)
summary(rw_no_drift$KenGen)
# Function to extract random walk parameters

extract_rw <- function(model, asset) {
  
  model_summary <- summary(model)
  coefficients <- model_summary$coefficients
  
  mu <- coefficients[1, 1]
  drift_se <- coefficients[1, 2]
  t_stat <- coefficients[1, 3]
  p_value <- coefficients[1, 4]
  
  sigma <- sigma(model)
  
  data.frame(
    Asset = asset,
    Daily_Drift = mu,
    Daily_SD = sigma,
    T_Statistic = t_stat,
    P_Value = p_value,
    Annualized_Drift = 252 * mu,
    Annualized_Growth_Percent =
      100 * (exp(252 * mu) - 1),
    Annualized_Volatility =
      sigma * sqrt(252)
  )
}

# Compile results for all assets

rw_results <- bind_rows(
  extract_rw(rw_drift$Safaricom, "Safaricom"),
  extract_rw(rw_drift$Equity_Group, "Equity Group"),
  extract_rw(rw_drift$KenGen, "KenGen")
)

# Display results
print(rw_results, digits = 6, row.names = FALSE)
# Statistical decisions

rw_results <- rw_results %>%
  mutate(
    Drift_Decision = ifelse(
      P_Value < 0.05,
      "Significant Drift",
      "No Significant Drift"
    ),
    Random_Walk_Model = ifelse(
      P_Value < 0.05,
      "Random Walk With Drift",
      "Random Walk Without Drift"
    )
  )

# Display results
print(rw_results, digits = 6, row.names = FALSE)
# ADF test with drift
adf_with_drift <- lapply(log_prices, function(x) {
  ur.df(x, type = "drift",
        lags = 10,
        selectlags = "AIC")
})

# ADF test without drift
adf_without_drift <- lapply(log_prices, function(x) {
  ur.df(x, type = "none",
        lags = 10,
        selectlags = "AIC")
})

# Display results
summary(adf_with_drift$Safaricom)
summary(adf_with_drift$Equity_Group)
summary(adf_with_drift$KenGen)

summary(adf_without_drift$Safaricom)
summary(adf_without_drift$Equity_Group)
summary(adf_without_drift$KenGen)
# Compare model AIC

model_comparison <- data.frame(
  Asset = names(log_returns),
  
  AIC_With_Drift = sapply(
    rw_drift, AIC
  ),
  
  AIC_Without_Drift = sapply(
    rw_no_drift, AIC
  )
)

model_comparison <- model_comparison %>%
  mutate(
    Preferred_Model = ifelse(
      AIC_With_Drift < AIC_Without_Drift,
      "With Drift",
      "Without Drift"
    )
  )

print(model_comparison, digits = 6, row.names = FALSE)


# ARMA Models for 3 Companies

# Select ARMA models for Safaricom and Equity Group
model_SCOM <- auto.arima(
  df_returns$SCOM_LR,
  d = 0,
  stationary = TRUE,
  seasonal = FALSE,
  ic = "aic",
  stepwise = FALSE,
  approximation = FALSE
)

model_EQTY <- auto.arima(
  df_returns$EQTY_LR,
  d = 0,
  stationary = TRUE,
  seasonal = FALSE,
  ic = "aic",
  stepwise = FALSE,
  approximation = FALSE
)

# KenGen: ARMA(0,0), constant mean
model_KEGN <- Arima(
  df_returns$KEGN_LR,
  order = c(0, 0, 0),
  include.mean = TRUE
)

# Display estimated models
summary(model_SCOM)
summary(model_EQTY)
summary(model_KEGN)
# Residual diagnostic tests
checkresiduals(model_SCOM)
checkresiduals(model_EQTY)
checkresiduals(model_KEGN)

# Results of Residual

# Extract residuals
resid_SCOM <- residuals(model_SCOM)
resid_EQTY <- residuals(model_EQTY)
resid_KEGN <- residuals(model_KEGN)

# Combine residuals
residuals_data <- data.frame(
  Safaricom = as.numeric(resid_SCOM),
  Equity_Group = as.numeric(resid_EQTY),
  KenGen = as.numeric(resid_KEGN)
)

# Remove missing or non-finite observations
residuals_data <- na.omit(residuals_data)
# Calculate squared residuals
squared_residuals <- residuals_data^2

# Plot ACF of squared residuals
par(mfrow = c(3, 1))

acf(squared_residuals$Safaricom,
    main = "ACF of Squared Residuals - Safaricom")

acf(squared_residuals$Equity_Group,
    main = "ACF of Squared Residuals - Equity Group")

acf(squared_residuals$KenGen,
    main = "ACF of Squared Residuals - KenGen")

par(mfrow = c(1, 1))
# Ljung-Box tests on squared residuals
lb_SCOM <- Box.test(
  resid_SCOM^2,
  lag = 10,
  type = "Ljung-Box"
)

lb_EQTY <- Box.test(
  resid_EQTY^2,
  lag = 10,
  type = "Ljung-Box"
)

lb_KEGN <- Box.test(
  resid_KEGN^2,
  lag = 10,
  type = "Ljung-Box"
)

# Display results
lb_SCOM
lb_EQTY
lb_KEGN
# Engle's ARCH-LM tests
arch_SCOM <- ArchTest(resid_SCOM, lags = 10)
arch_EQTY <- ArchTest(resid_EQTY, lags = 10)
arch_KEGN <- ArchTest(resid_KEGN, lags = 10)

# Display results
arch_SCOM
arch_EQTY
arch_KEGN
# Store residuals in a list
residual_list <- list(
  Safaricom = na.omit(as.numeric(resid_SCOM)),
  Equity_Group = na.omit(as.numeric(resid_EQTY)),
  KenGen = na.omit(as.numeric(resid_KEGN))
)

# Run both tests for each asset
diagnostic_results <- bind_rows(
  lapply(names(residual_list), function(asset) {
    
    e <- residual_list[[asset]]
    
    lb <- Box.test(e^2, lag = 10, type = "Ljung-Box")
    arch <- FinTS::ArchTest(e, lags = 10)
    
    data.frame(
      Asset = asset,
      LB_Statistic = as.numeric(lb$statistic),
      LB_P_Value = lb$p.value,
      LB_Decision = ifelse(
        lb$p.value < 0.05,
        "Reject H0",
        "Fail to reject H0"
      ),
      ARCH_Statistic = as.numeric(arch$statistic),
      ARCH_P_Value = arch$p.value,
      ARCH_Decision = ifelse(
        arch$p.value < 0.05,
        "Reject H0",
        "Fail to reject H0"
      )
    )
  })
)

# Display results
print(diagnostic_results, digits = 6)

# Residuals

# Select Safaricom residuals
e <- as.numeric(residuals(model_SCOM))
e <- e[is.finite(e)]

# Square the residuals
e_squared <- e^2

# Construct current and 10 lagged squared residuals
aux_data <- as.data.frame(embed(e_squared, 11))

# Rename variables
names(aux_data) <- c(
  "Current",
  paste0("Lag", 1:10)
)

# Estimate auxiliary regression
aux_model <- lm(Current ~ ., data = aux_data)

# Obtain R-squared and sample size
R_squared <- summary(aux_model)$r.squared
n <- nrow(aux_data)

# Calculate ARCH-LM statistic
LM_statistic <- n * R_squared

# Degrees of freedom
df <- 10

# Calculate p-value
p_value <- pchisq(
  LM_statistic,
  df = df,
  lower.tail = FALSE
)

# Display results
cat("Number of observations:", n, "\n")
cat("R-squared:", R_squared, "\n")
cat("LM statistic:", LM_statistic, "\n")
cat("Degrees of freedom:", df, "\n")
cat("P-value:", p_value, "\n")
# Built-in ARCH-LM test

builtin_arch <- ArchTest(
  e,
  lags = 10,
  demean = FALSE
)

# Display built-in results
builtin_arch
comparison <- data.frame(
  Method = c("Manual ARCH-LM", "Built-in ARCH-LM"),
  LM_Statistic = c(
    LM_statistic,
    as.numeric(builtin_arch$statistic)
  ),
  Degrees_of_Freedom = c(
    df,
    as.numeric(builtin_arch$parameter)
  ),
  P_Value = c(
    p_value,
    builtin_arch$p.value
  )
)

print(comparison, digits = 6)


