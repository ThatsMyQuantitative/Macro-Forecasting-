setwd("C:\\Users\\Maxci\\Desktop\\Econometrics1\\MacroeconomicForecasting")
getwd()
library(ggplot2)
data = read.csv("macrodata.csv")
data$date <- as.Date(data$date, format = "%d/%m/%Y")

#quarterly cash rate

plot(data$date, data$quart_cashrate_percent, type = "l",      # line plot
     col = "blue",
     lwd = 2,
     xlab = "Date",
     ylab = "cash rate percentage (%)",
     main = "Cash Rate (2000 - 2024)")

#quarterly inflation rate percentage

plot(data$date, data$quart_inflation_percent, type = "l",      # line plot
     col = "red",
     lwd = 2,
     xlab = "Date",
     ylab = "Quarterly Inflation rate (%)",
     main = "Inflation rate - Australia (2000 - 2024)")

#quarterly unemployment rate

plot(data$date, data$quart_unemployment_percent, type = "l",      # line plot
     col = "orange",
     lwd = 2,
     xlab = "Date",
     ylab = "Quarterly Unemployment rate (%)",
     main = "Unemployment rate - Australia (2000 - 2024)")

#quarterly real gdp growth rate

plot(data$date, data$quart_realgdp_growth_percent, type = "l",      # line plot
     col = "green",
     lwd = 2,
     xlab = "Date",
     ylab = "Quarterly Real GDP growth rate (%)",
     main = "Real GDP growth - Australia (2000 - 2024)")

#quarterly change in trade weighted index

plot(data$date, data$quart_twi_change_percentage, type = "l",      # line plot
     col = "coral",
     lwd = 2,
     xlab = "Date",
     ylab = "Quarterly Trade-Weighted-Index growth rate (%)",
     main = "TWI growth - Australia (2000 - 2024)")

#quarterly change in commodities price index 

plot(data$date, data$quart_commodities_price_index_change_percentage, type = "l",      # line plot
     col = "purple",
     lwd = 2,
     xlab = "Date",
     ylab = "Commodities Price Index growth rate (%)",
     main = "Commodities Price Index (2000 - 2024)")
#---------------------------------------------------------------Time series for quarterly inflation

acf(data$quart_inflation_percent) # lag zero is the only statistically significant autocorrelation
pacf(data$quart_inflation_percent) #no lags are statistically significant from zero

acf(diff(data$quart_inflation_percent)) #lags zero and one are statistically significant
pacf(diff(data$quart_inflation_percent)) # up to four lags are statistically significant

model <- arima(data$quart_inflation_percent, order = c(0,0,0)) # maybe do more research on this 
summary(model) # do more research


#-----------------------------------------------------------------Time series for cash rate
acf(diff(data$quart_cashrate_percent)) #three lags are statistically significant
pacf(diff(data$quart_cashrate_percent)) #two lags are statistically significant

#smallest AIC value with three lag model

simple_ar_model <- arima(data$quart_cashrate_percent, order = c(3, 1, 0))
summary(model_ar3)
fitted_vals <- fitted(simple_ar_model)

plot(data$date, data$quart_cashrate_percent, type = "l",
     col = "black", lwd = 2,
     xlab = "Date", ylab = "Cash Rate (%)",
     main = "Actual vs AR(3) Cash Rate Model")
lines(data$date, fitted_vals, col = "blue", lwd = 2)
plot(forecast$pred, type = "l", col = "blue", lwd = 2,
     main = "AR(3) Forecast of Cash Rate", ylab = "Cash Rate (%)")
forecast <- predict(simple_ar_model, n.ahead = 4)   # 8 quarters ahead
lines(forecast$pred + 2*forecast$se, lty = 2, col = "green")
lines(forecast$pred - 2*forecast$se, lty = 2, col = "red")

# ie for the next eight quarters, the target cash rate is going to fall



ar_model_cashrate1 = arima(
  data$quart_cashrate_percent,
  order = c(3, 1, 0),
  xreg = cbind(data$quart_inflation_percent)   # add quarterly inflation
)


ar_model_cashrate2 = arima(
  data$quart_cashrate_percent,
  order = c(3, 1, 0),
  xreg = cbind(data$quart_inflation_percent,data$quart_unemployment_percent)   # add quarterly inflation and quarterly unemployment data
)

ar_model_cashrate3 = arima(
  data$quart_cashrate_percent,
  order = c(3, 1, 0),
  xreg = cbind(data$quart_inflation_percent,data$quart_unemployment_percent,data$quart_realgdp_growth_percent)   # add quarterly inflation, quarterly unemployment and quarterly real gdp growth
)

ar_model_cashrate4 = arima(
  data$quart_cashrate_percent,
  order = c(3, 1, 0),
  xreg = cbind(data$quart_inflation_percent,data$quart_unemployment_percent,data$quart_realgdp_growth_percent, data$quart_commodities_price_index_change_percentage)   # add quarterly inflation, quarterly unemployment, quarterly real gdp growth and quarterly change in commodities price index
)

AIC(ar_model_cashrate1)
AIC(ar_model_cashrate2)
AIC(ar_model_cashrate3)
AIC(ar_model_cashrate4)

#min AIC value with model one therefore try and forecast with model one 

#Forecast all the future regressors' values individually to then feaed into the model where cash rate is forecast
fit_inf <- auto.arima(data$quart_inflation_percent)
f_inf <- forecast(fit_inf, h=8)$mean

fit_unemp <- auto.arima(data$quart_unemployment_percent)
f_unemp <- forecast(fit_unemp, h=8)$mean

fit_gdp <- auto.arima(data$quart_realgdp_growth_percent)
f_gdp <- forecast(fit_gdp, h=8)$mean

fit_comm <- auto.arima(data$quart_commodities_price_index_change_percentage)
f_comm <- forecast(fit_comm, h=8)$mean

future_x <- cbind(
  f_inf,
  f_unemp,
  f_gdp,
  f_comm
)#put all the forecast values into a set where they can be accessed to forecast the cash rate

#generate arima model to forecast cash rate with unemployment, inflation, real gdp growth, commodities price index 
y = ts(data$quart_cashrate_percent)
x = cbind(data$quart_inflation_percent,data$quart_unemployment_percent,data$quart_realgdp_growth_percent,data$quart_commodities_price_index_change_percentage)
complex_arima = auto.arima(y,xreg = x, seasonal = FALSE)
summary(complex_arima)

#feed the 
fc <- forecast(complex_arima, xreg = future_x)
autoplot(fc)


#produce a table of the upper and lower bounds of confidence interval for the forecasted RAW data
forecast_table <- tibble(
  quarter = time(fc$mean),               # Extract time index (decimal year format)
  forecast = as.numeric(fc$mean),        # Point forecast
  lower_80 = as.numeric(fc$lower[,1]),   # 80% CI lower
  upper_80 = as.numeric(fc$upper[,1]),   # 80% CI upper
  lower_95 = as.numeric(fc$lower[,2]),   # 95% CI lower
  upper_95 = as.numeric(fc$upper[,2])    # 95% CI upper
)
#print the table of forecasted values
forecast_table
#-----------------------------------------------------------In 25 basis point changes
#hard code into the model the 25 basis point change or the +-0.25% changes to reflect how the cash rate is adjusted by the RBA
#forecast regressors again
fit_inf <- auto.arima(
  data$quart_inflation_percent,
  seasonal = TRUE,
  stepwise = FALSE,
  approximation = FALSE,
  allowdrift = TRUE
)

f_inf <- forecast(fit_inf, h=8)$mean

fit_unemp <- auto.arima(data$quart_unemployment_percent)
f_unemp <- forecast(fit_unemp, h=8)$mean

fit_gdp <- auto.arima(data$quart_realgdp_growth_percent)
f_gdp <- forecast(fit_gdp, h=8)$mean

fit_comm <- auto.arima(data$quart_commodities_price_index_change_percentage)
f_comm <- forecast(fit_comm, h=8)$mean

future_x <- cbind(
  f_inf,
  f_unemp,
  f_gdp,
  f_comm
)

#arima model from above
y = ts(data$quart_cashrate_percent)
x = cbind(data$quart_inflation_percent,data$quart_unemployment_percent,data$quart_realgdp_growth_percent,data$quart_commodities_price_index_change_percentage)
complex_arima = auto.arima(y,xreg = x, seasonal = FALSE)


#feed the 
fc <- forecast(complex_arima, xreg = future_x)

step_to_025 <- function(x, step = 0.25) {
  round(x / step) * step
}
last_actual <- tail(data$quart_cashrate_percent, 1)
raw_forecasts <- as.numeric(fc$mean)

# compute raw changes
raw_changes <- c(
  raw_forecasts[1] - last_actual, 
  diff(raw_forecasts)
)

# round each change to nearest 25bp
step_changes <- step_to_025(raw_changes, step = 0.25)

# rebuild stepped cash-rate path
stepped_forecasts <- last_actual + cumsum(step_changes)
forecast_table <- tibble(
  quarter      = time(fc$mean),
  raw_forecast = as.numeric(fc$mean),
  lower_80     = as.numeric(fc$lower[,1]),
  upper_80     = as.numeric(fc$upper[,1]),
  lower_95     = as.numeric(fc$lower[,2]),
  upper_95     = as.numeric(fc$upper[,2]),
  raw_change      = raw_changes,
  step_change_025 = step_changes,
  forecast_025    = round(stepped_forecasts, 2)   # levels constrained to 0.25 increments
)

plot_data <- forecast_table %>%
  select(quarter, raw = raw_forecast, stepped = forecast_025) %>%
  tidyr::pivot_longer(-quarter, names_to = "series", values_to = "value")

ggplot(plot_data, aes(x = quarter, y = value, linetype = series)) +
  geom_line(size = 1.1) +
  labs(
    title = "Cash Rate Forecast: Raw vs. 25bp-Stepped Path",
    y = "Cash Rate (%)",
    x = "Quarter",
    linetype = "Series"
  ) +
  theme_minimal()


#----------------------------------------------MACHINE LEARNING FORECASTING_____________________________________________
library(randomForest)

# lag the variables
lags <- data %>%
  mutate(
    cash_l1  = lag(quart_cashrate_percent, 1),
    inf_l1   = lag(quart_inflation_percent, 1),
    un_l1    = lag(quart_unemployment_percent, 1),
    gdp_l1   = lag(quart_realgdp_growth_percent, 1),
    comm_l1  = lag(quart_commodities_price_index_change_percentage, 1)
  ) %>% 
  na.omit()

rf_cash <- randomForest(
  quart_cashrate_percent ~ cash_l1 + inf_l1 + un_l1 + gdp_l1 + comm_l1,
  data = lags
)

last_row <- tail(lags, 1)
h <- 60
rf_cash_forecast <- numeric(h)

current <- last_row

for (i in 1:h) {
  next_cash <- predict(rf_cash, newdata = current)
  rf_cash_forecast[i] <- next_cash
  
  current$cash_l1 <- as.numeric(next_cash)
  current$inf_l1  <- current$inf_l1
  current$un_l1   <- current$un_l1
  current$gdp_l1  <- current$gdp_l1
  current$comm_l1 <- current$comm_l1
}

cash_ts <- ts(data$quart_cashrate_percent, frequency = 4)

last_t <- time(cash_ts)[length(cash_ts)]
future_t <- last_t + (1:length(rf_cash_forecast)) / 4

hist_table <- tibble(
  quarter = time(cash_ts),
  cashrate = as.numeric(cash_ts),
  type = "Historical"
)

forecast_table <- tibble(
  quarter = future_t,
  cashrate = rf_cash_forecast,
  type = "Forecast"
)

plot_data <- bind_rows(hist_table, forecast_table)

ggplot(plot_data, aes(x = quarter, y = cashrate, color = type)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  scale_color_manual(values = c("Historical" = "purple", "Forecast" = "blue")) +
  labs(
    title = "Historical vs Forecasted Quarterly Cash Rate",
    x = "Quarter",
    y = "Cash Rate (%)",
    color = ""
  ) +
  theme_minimal()







#MULTIVARIATE MODELS USING RANDOM FORESTS







#----------------------------------------------------------------MULTIVARIATE MODEL CASH RATE FORECASTING---------------------------------------------------------------
library(randomForest)
library(dplyr)
library(tibble)
library(ggplot2)

# -------------------------------------------------------------
# 1. PREPARE LAGGED DATA (KEEP TRACK OF VALID ROWS)
# -------------------------------------------------------------
lags <- data %>%
  mutate(
    # Cash rate: lags 1, 2
    cash_l1 = lag(quart_cashrate_percent, 1),
    cash_l2 = lag(quart_cashrate_percent, 2),
    
    # Unemployment: lags 1, 4, 5, 9
    un_l1 = lag(quart_unemployment_percent, 1),
    un_l4 = lag(quart_unemployment_percent, 4),
    un_l5 = lag(quart_unemployment_percent, 5),
    un_l9 = lag(quart_unemployment_percent, 9),
    
    # Real GDP: only lag 1
    gdp_l1 = lag(quart_realgdp_growth_percent, 1),
    
    # TWI change 
    twi_l1 = lag(quart_twi_change_percentage, 1),
    twi_l2 = lag(quart_twi_change_percentage, 2),
    twi_l18 = lag(quart_twi_change_percentage, 18),
    
    # Inflation: only lag 1
    inf_l1 = lag(quart_inflation_percent, 1),
    
    # Commodities price index: lags 1, 2, 19
    comm_l1 = lag(quart_commodities_price_index_change_percentage, 1),
    comm_l2 = lag(quart_commodities_price_index_change_percentage, 2),
    comm_l19 = lag(quart_commodities_price_index_change_percentage, 19),
    
    # Keep track of row alignment
    row_id = row_number()
  ) %>%
  na.omit()


# -------------------------------------------------------------
# 2. FIT MODELS (UNCHANGED)
# -------------------------------------------------------------
rf_inf <- randomForest(
  quart_inflation_percent ~ 
    inf_l1 +
    un_l1 + un_l4 + un_l5 + un_l9 +
    gdp_l1 +
    twi_l1 + twi_l2 + twi_l18 +
    comm_l1 + comm_l2 + comm_l19 +
    cash_l1 + cash_l2,
  data = lags
)

rf_un <- randomForest(
  quart_unemployment_percent ~ 
    un_l1 + un_l4 + un_l5 + un_l9 +
    inf_l1 +
    gdp_l1 +
    twi_l1 + twi_l2 + twi_l18 +
    comm_l1 + comm_l2 + comm_l19 +
    cash_l1 + cash_l2,
  data = lags
)

rf_gdp <- randomForest(
  quart_realgdp_growth_percent ~ 
    gdp_l1 +
    inf_l1 +
    un_l1 + un_l4 + un_l5 + un_l9 +
    twi_l1 + twi_l2 + twi_l18 +
    comm_l1 + comm_l2 + comm_l19 +
    cash_l1 + cash_l2,
  data = lags
)

rf_comm <- randomForest(
  quart_commodities_price_index_change_percentage ~
    comm_l1 + comm_l2 + comm_l19 +
    inf_l1 +
    un_l1 + un_l4 + un_l5 + un_l9 +
    gdp_l1 +
    twi_l1 + twi_l2 + twi_l18 +
    cash_l1 + cash_l2,
  data = lags
)

rf_twi <- randomForest(
  quart_twi_change_percentage ~
    twi_l1 + twi_l2 + twi_l18 +
    inf_l1 +
    un_l1 + un_l4 + un_l5 + un_l9 +
    gdp_l1 +
    comm_l1 + comm_l2 + comm_l19 +
    cash_l1 + cash_l2,
  data = lags
)

rf_cash <- randomForest(
  quart_cashrate_percent ~
    cash_l1 + cash_l2 +
    inf_l1 +
    un_l1 + un_l4 + un_l5 + un_l9 +
    gdp_l1 +
    twi_l1 + twi_l2 + twi_l18 +
    comm_l1 + comm_l2 + comm_l19,
  data = lags
)


# -------------------------------------------------------------
# 3. IN-SAMPLE FITTED VALUES (CORRECTLY ALIGNED)
# -------------------------------------------------------------
fitted_cash <- predict(rf_cash, newdata = lags)

fitted_table <- tibble(
  quarter  = lags$row_id,
  cashrate = fitted_cash,
  type     = "Fitted"
)

# -------------------------------------------------------------
# 4. MULTIVARIATE FORECAST (4 QUARTERS AHEAD)
# -------------------------------------------------------------

h <- 4
fc_cash <- numeric(h)

# --- ADD CI STORAGE ---
fc_cash_lower <- numeric(h)
fc_cash_upper <- numeric(h)

# residuals + sd for CI
actual_cash <- lags$quart_cashrate_percent
pred_cash   <- fitted_cash
res_cash <- actual_cash - pred_cash
sigma_cash <- sd(res_cash, na.rm = TRUE)

current <- tail(lags, 1)

for (i in 1:h) {
  
  # 1. Forecast each macro series for the next period
  next_cash <- predict(rf_cash, newdata = current)
  next_inf  <- predict(rf_inf,  newdata = current)
  next_un   <- predict(rf_un,   newdata = current)
  next_gdp  <- predict(rf_gdp,  newdata = current)
  next_comm <- predict(rf_comm, newdata = current)
  next_twi  <- predict(rf_twi,  newdata = current)
  
  # store cash forecast
  fc_cash[i] <- next_cash
  
  # --- ADD BOOTSTRAP 95% CI ---
  B <- 500
  sim_vals <- next_cash + rnorm(B, mean = 0, sd = sigma_cash)
  fc_cash_lower[i] <- quantile(sim_vals, 0.025)
  fc_cash_upper[i] <- quantile(sim_vals, 0.975)
  
  # ---------------------------------------------------------
  # 2. UPDATE LAGS
  # ---------------------------------------------------------
  current$cash_l2 <- current$cash_l1
  current$cash_l1 <- next_cash
  
  current$inf_l1 <- next_inf
  
  current$un_l9 <- current$un_l5
  current$un_l5 <- current$un_l4
  current$un_l4 <- current$un_l1
  current$un_l1 <- next_un
  
  current$gdp_l1 <- next_gdp
  
  current$comm_l19 <- current$comm_l2
  current$comm_l2  <- current$comm_l1
  current$comm_l1  <- next_comm
  
  current$twi_l18 <- current$twi_l2
  current$twi_l2  <- current$twi_l1
  current$twi_l1  <- next_twi
}

# -------------------------------------------------------------
# 5. BUILD HISTORICAL & FORECAST TABLES
# -------------------------------------------------------------
hist_table_cashrate <- tibble(
  quarter  = 1:nrow(data),
  cashrate = data$quart_cashrate_percent,
  type     = "Historical"
)

forecast_table_cashrate <- tibble(
  quarter  = (nrow(data) + 1):(nrow(data) + h),
  cashrate = fc_cash,
  lower_95 = fc_cash_lower,
  upper_95 = fc_cash_upper,
  type     = "Forecast"
)

# -------------------------------------------------------------
# 6. COMBINE & PLOT (WITH 95% CI)
# -------------------------------------------------------------
plot_data <- bind_rows(hist_table_cashrate, fitted_table, forecast_table_cashrate)

ggplot(plot_data, aes(x = quarter, y = cashrate, color = type)) +
  
  # ---- CI RIBBON ADDED HERE ----
geom_ribbon(
  data = forecast_table_cashrate,
  aes(x = quarter, ymin = lower_95, ymax = upper_95),
  inherit.aes = FALSE,
  fill = "blue",
  alpha = 0.25
) +
  
  geom_line(size = 1.2) +
  geom_point(size = 1.5) +
  scale_color_manual(values = c(
    "Historical" = "purple",
    "Fitted"     = "orange",
    "Forecast"   = "blue"
  )) +
  labs(
    title = "Cash Rate: Full Historical Series + Fitted + 4-Quarter Forecast + 95% CI",
    x = "Quarter Index",
    y = "Cash Rate (%)",
    color = ""
  ) +
  theme_minimal() +
  theme(
    plot.background  = element_rect(fill = "black", color = NA),
    panel.background = element_rect(fill = "black", color = NA),
    legend.background = element_rect(fill = "black", color = NA),
    legend.key = element_rect(fill = "black", color = NA),
    text = element_text(color = "white"),
    axis.text = element_text(color = "white"),
    axis.title = element_text(color = "white"),
    legend.text = element_text(color = "white"),
    legend.title = element_text(color = "white"),
    plot.title = element_text(color = "white")
  )

View(hist_table_cashrate)
View(forecast_table_cashrate)

# -------------------------------------------------------------
# 7. R-SQUARED (IN-SAMPLE) FOR CASH RATE MODEL
# -------------------------------------------------------------

#new features to add to the tool
#adding confidence 95% confidence intervals to the forecasts

#creating the other ML models that will forecast unemployment, real GDP growth and inflation






#------------------------------------------------FORECASTING INFLATION with Multivavriate model----------------------------------------------------------------------------------------
# -------------------------------------------------------------
# 1. IN-SAMPLE FITTED VALUES (INFLATION)
# -------------------------------------------------------------
fitted_inf <- predict(rf_inf, newdata = lags)

fitted_inf_table <- tibble(
  quarter    = lags$row_id,
  inflation  = fitted_inf,
  type       = "Fitted"
)

# -------------------------------------------------------------
# 2. MULTIVARIATE FORECAST (4 QUARTERS AHEAD)
# -------------------------------------------------------------

h <- 4
fc_inf <- numeric(h)

# --- ADD CI STORAGE VECTORS ---
fc_inf_lower <- numeric(h)
fc_inf_upper <- numeric(h)

current <- tail(lags, 1)

# residuals + SD must be computed BEFORE loop
actual_inf <- lags$quart_inflation_percent
pred_inf   <- fitted_inf
res_inf <- actual_inf - pred_inf
sigma_inf <- sd(res_inf, na.rm = TRUE)

for (i in 1:h) {
  
  # 1. Forecast each macro series for the next period
  next_inf  <- predict(rf_inf,  newdata = current)
  next_un   <- predict(rf_un,   newdata = current)
  next_gdp  <- predict(rf_gdp,  newdata = current)
  next_comm <- predict(rf_comm, newdata = current)
  next_twi  <- predict(rf_twi,  newdata = current)
  next_cash <- predict(rf_cash, newdata = current)
  
  # ---------------------------------------------------------
  # POINT FORECAST + 95% CI (bootstrap)
  # ---------------------------------------------------------
  
  fc_inf[i] <- next_inf
  
  B <- 500
  sim_vals <- next_inf + rnorm(B, mean = 0, sd = sigma_inf)
  
  fc_inf_lower[i] <- quantile(sim_vals, 0.025)
  fc_inf_upper[i] <- quantile(sim_vals, 0.975)
  
  # ---------------------------------------------------------
  # 2. UPDATE LAGS
  # ---------------------------------------------------------
  
  # --- Inflation: lag 1 ---
  current$inf_l1 <- next_inf
  
  # --- Unemployment ---
  current$un_l9 <- current$un_l5
  current$un_l5 <- current$un_l4
  current$un_l4 <- current$un_l1
  current$un_l1 <- next_un
  
  # --- GDP ---
  current$gdp_l1 <- next_gdp
  
  # --- Commodities ---
  current$comm_l19 <- current$comm_l2
  current$comm_l2  <- current$comm_l1
  current$comm_l1  <- next_comm
  
  # --- TWI ---
  current$twi_l18 <- current$twi_l2
  current$twi_l2  <- current$twi_l1
  current$twi_l1  <- next_twi
  
  # --- Cash Rate ---
  current$cash_l2 <- current$cash_l1
  current$cash_l1 <- next_cash
}

# -------------------------------------------------------------
# 3. BUILD HISTORICAL & FORECAST TABLES (INFLATION)
# -------------------------------------------------------------

hist_inf_table <- tibble(
  quarter    = 1:nrow(data),
  inflation  = data$quart_inflation_percent,
  type       = "Historical"
)

# ---- ADD CI COLUMNS TO FORECAST TABLE ----
forecast_inf_table <- tibble(
  quarter    = (nrow(data) + 1):(nrow(data) + h),
  inflation  = fc_inf,
  lower_95   = fc_inf_lower,
  upper_95   = fc_inf_upper,
  type       = "Forecast"
)

# -------------------------------------------------------------
# 4. COMBINE & PLOT (MATCHES YOUR CASH RATE PLOT STYLE)
# -------------------------------------------------------------

plot_inf <- bind_rows(hist_inf_table, fitted_inf_table, forecast_inf_table)

ggplot(plot_inf, aes(x = quarter, y = inflation, color = type)) +
  
  # ---- ADD CI RIBBON ----
geom_ribbon(
  data = forecast_inf_table,
  aes(x = quarter, ymin = lower_95, ymax = upper_95),
  inherit.aes = FALSE,
  fill = "yellow",
  alpha = 0.25
) +
  
  geom_line(size = 1.2) +
  geom_point(size = 1.5) +
  scale_color_manual(values = c(
    "Historical" = "forestgreen",
    "Fitted"     = "darkred",
    "Forecast"   = "yellow"
  )) +
  labs(
    title = "Inflation: Full Historical Series + Fitted + 4-Quarter Forecast + 95% CI",
    x = "Quarter Index",
    y = "Inflation (%)",
    color = ""
  ) +
  theme_minimal() +
  theme(
    plot.background  = element_rect(fill = "black", color = NA),
    panel.background = element_rect(fill = "black", color = NA),
    legend.background = element_rect(fill = "black", color = NA),
    legend.key = element_rect(fill = "black", color = NA),
    text = element_text(color = "white"),
    axis.text = element_text(color = "white"),
    axis.title = element_text(color = "white"),
    legend.text = element_text(color = "white"),
    legend.title = element_text(color = "white"),
    plot.title = element_text(color = "white")
  )

# -------------------------------------------------------------
# 5. R-SQUARED (IN-SAMPLE) FOR INFLATION MODEL
# -------------------------------------------------------------

rsq_inf <- 1 - sum((actual_inf - pred_inf)^2) / sum((actual_inf - mean(actual_inf))^2)

View(hist_inf_table)
View(forecast_inf_table)
rsq_inf





#------------------------------------------------------------------------------------MULTIVARIATE MODEL REAL GDP GROWTH FORECAST---------------------------------------------------------\
# -------------------------------------------------------------
# 1. IN-SAMPLE FITTED VALUES (GDP)
# -------------------------------------------------------------

fitted_gdp <- predict(rf_gdp, newdata = lags)

fitted_gdp_table <- tibble(
  quarter = lags$row_id,
  gdp     = fitted_gdp,
  type    = "Fitted"
)

# -------------------------------------------------------------
# 2. MULTIVARIATE FORECAST (4 QUARTERS AHEAD)
# -------------------------------------------------------------

h <- 4
fc_gdp <- numeric(h)

# --- ADD CI STORAGE VECTORS ---
fc_gdp_lower <- numeric(h)
fc_gdp_upper <- numeric(h)

current <- tail(lags, 1)

# Residuals + SD before loop
actual_gdp <- lags$quart_realgdp_growth_percent
pred_gdp   <- fitted_gdp
res_gdp <- actual_gdp - pred_gdp
sigma_gdp <- sd(res_gdp, na.rm = TRUE)

for (i in 1:h) {
  
  # --- 1. Forecast all macro series ---
  next_gdp  <- predict(rf_gdp,  newdata = current)
  next_inf  <- predict(rf_inf,  newdata = current)
  next_un   <- predict(rf_un,   newdata = current)
  next_comm <- predict(rf_comm, newdata = current)
  next_twi  <- predict(rf_twi,  newdata = current)
  next_cash <- predict(rf_cash, newdata = current)
  
  # ---------------------------------------------------------
  # POINT FORECAST + 95% CONFIDENCE INTERVAL
  # ---------------------------------------------------------
  
  fc_gdp[i] <- next_gdp
  
  B <- 500
  sim_vals <- next_gdp + rnorm(B, mean = 0, sd = sigma_gdp)
  
  fc_gdp_lower[i] <- quantile(sim_vals, 0.025)
  fc_gdp_upper[i] <- quantile(sim_vals, 0.975)
  
  # ---------------------------------------------------------
  # 2. UPDATE LAGS FOR NEXT ITERATION
  # ---------------------------------------------------------
  
  # GDP (lag 1)
  current$gdp_l1 <- next_gdp
  
  # Inflation
  current$inf_l1 <- next_inf
  
  # Unemployment (lags 1,4,5,9)
  current$un_l9 <- current$un_l5
  current$un_l5 <- current$un_l4
  current$un_l4 <- current$un_l1
  current$un_l1 <- next_un
  
  # Commodities (1,2,19)
  current$comm_l19 <- current$comm_l2
  current$comm_l2  <- current$comm_l1
  current$comm_l1  <- next_comm
  
  # TWI (1,2,18)
  current$twi_l18 <- current$twi_l2
  current$twi_l2  <- current$twi_l1
  current$twi_l1  <- next_twi
  
  # Cash Rate (1,2)
  current$cash_l2 <- current$cash_l1
  current$cash_l1 <- next_cash
}

# -------------------------------------------------------------
# 3. HISTORICAL & FORECAST TABLES
# -------------------------------------------------------------

hist_gdp_table <- tibble(
  quarter = 1:nrow(data),
  gdp     = data$quart_realgdp_growth_percent,
  type    = "Historical"
)

forecast_gdp_table <- tibble(
  quarter = (nrow(data) + 1):(nrow(data) + h),
  gdp     = fc_gdp,
  lower_95 = fc_gdp_lower,
  upper_95 = fc_gdp_upper,
  type    = "Forecast"
)

# -------------------------------------------------------------
# 4. COMBINE & PLOT (with 95% CI)
# -------------------------------------------------------------

plot_gdp <- bind_rows(hist_gdp_table, fitted_gdp_table, forecast_gdp_table)

ggplot(plot_gdp, aes(x = quarter, y = gdp, color = type)) +
  
  # CI band
  geom_ribbon(
    data = forecast_gdp_table,
    aes(x = quarter, ymin = lower_95, ymax = upper_95),
    inherit.aes = FALSE,
    fill = "cyan",
    alpha = 0.25
  ) +
  
  geom_line(size = 1.2) +
  geom_point(size = 1.5) +
  scale_color_manual(values = c(
    "Historical" = "darkolivegreen",
    "Fitted"     = "deeppink",
    "Forecast"   = "cyan"
  )) +
  labs(
    title = "Real GDP Growth: Historical + Fitted + 4-Quarter Forecast + 95% CI",
    x = "Quarter Index",
    y = "Real GDP Growth (%)",
    color = ""
  ) +
  theme_minimal() +
  theme(
    plot.background  = element_rect(fill = "black", color = NA),
    panel.background = element_rect(fill = "black", color = NA),
    legend.background = element_rect(fill = "black", color = NA),
    legend.key        = element_rect(fill = "black", color = NA),
    text              = element_text(color = "white"),
    axis.text         = element_text(color = "white"),
    axis.title        = element_text(color = "white"),
    legend.text       = element_text(color = "white"),
    legend.title      = element_text(color = "white"),
    plot.title        = element_text(color = "white")
  )

View(hist_gdp_table)
View(forecast_gdp_table)

# -------------------------------------------------------------
# 5. R-SQUARED (IN-SAMPLE) FOR GDP MODEL
# -------------------------------------------------------------

rsq_gdp <- 1 - sum((actual_gdp - pred_gdp)^2) / sum((actual_gdp - mean(actual_gdp))^2)
rsq_gdp


#-----------------------------------------------------------------------------------MULTIVARIATE MODEL FORECAST UNEMPLOYMENT------------------------------
# -------------------------------------------------------------
# 1. IN-SAMPLE FITTED VALUES (UNEMPLOYMENT)
# -------------------------------------------------------------

fitted_un <- predict(rf_un, newdata = lags)

fitted_un_table <- tibble(
  quarter = lags$row_id,
  unemp   = fitted_un,
  type    = "Fitted"
)

# -------------------------------------------------------------
# 2. MULTIVARIATE FORECAST (4 QUARTERS AHEAD)
# -------------------------------------------------------------

h <- 4
fc_un <- numeric(h)

# --- ADD CI STORAGE VECTORS ---
fc_un_lower <- numeric(h)
fc_un_upper <- numeric(h)

current <- tail(lags, 1)

# Residuals + SD before loop
actual_un <- lags$quart_unemployment_percent
pred_un   <- fitted_un
res_un <- actual_un - pred_un
sigma_un <- sd(res_un, na.rm = TRUE)

for (i in 1:h) {
  
  # --- 1. Forecast all macro series ---
  next_un   <- predict(rf_un,   newdata = current)
  next_inf  <- predict(rf_inf,  newdata = current)
  next_gdp  <- predict(rf_gdp,  newdata = current)
  next_comm <- predict(rf_comm, newdata = current)
  next_twi  <- predict(rf_twi,  newdata = current)
  next_cash <- predict(rf_cash, newdata = current)
  
  # ---------------------------------------------------------
  # POINT FORECAST + 95% CONFIDENCE INTERVAL
  # ---------------------------------------------------------
  
  fc_un[i] <- next_un
  
  B <- 500
  sim_vals <- next_un + rnorm(B, mean = 0, sd = sigma_un)
  
  fc_un_lower[i] <- quantile(sim_vals, 0.025)
  fc_un_upper[i] <- quantile(sim_vals, 0.975)
  
  # ---------------------------------------------------------
  # 2. UPDATE LAGS FOR NEXT ITERATION
  # ---------------------------------------------------------
  
  # --- Unemployment: lags 1,4,5,9 ---
  current$un_l9 <- current$un_l5
  current$un_l5 <- current$un_l4
  current$un_l4 <- current$un_l1
  current$un_l1 <- next_un
  
  # Inflation
  current$inf_l1 <- next_inf
  
  # GDP
  current$gdp_l1 <- next_gdp
  
  # Commodities (1,2,19)
  current$comm_l19 <- current$comm_l2
  current$comm_l2  <- current$comm_l1
  current$comm_l1  <- next_comm
  
  # TWI (1,2,18)
  current$twi_l18 <- current$twi_l2
  current$twi_l2  <- current$twi_l1
  current$twi_l1  <- next_twi
  
  # Cash Rate (1,2)
  current$cash_l2 <- current$cash_l1
  current$cash_l1 <- next_cash
}

# -------------------------------------------------------------
# 3. HISTORICAL & FORECAST TABLES
# -------------------------------------------------------------

hist_un_table <- tibble(
  quarter = 1:nrow(data),
  unemp   = data$quart_unemployment_percent,
  type    = "Historical"
)

forecast_un_table <- tibble(
  quarter  = (nrow(data) + 1):(nrow(data) + h),
  unemp    = fc_un,
  lower_95 = fc_un_lower,
  upper_95 = fc_un_upper,
  type     = "Forecast"
)

# -------------------------------------------------------------
# 4. COMBINE & PLOT (with 95% CI)
# -------------------------------------------------------------

plot_un <- bind_rows(hist_un_table, fitted_un_table, forecast_un_table)

ggplot(plot_un, aes(x = quarter, y = unemp, color = type)) +
  
  # CI band
  geom_ribbon(
    data = forecast_un_table,
    aes(x = quarter, ymin = lower_95, ymax = upper_95),
    inherit.aes = FALSE,
    fill = "palegreen",
    alpha = 0.25
  ) +
  
  geom_line(size = 1.2) +
  geom_point(size = 1.5) +
  scale_color_manual(values = c(
    "Historical" = "cornflowerblue",
    "Fitted"     = "darkorchid1",
    "Forecast"   = "palegreen"
  )) +
  labs(
    title = "Unemployment: Historical + Fitted + 4-Quarter Forecast + 95% CI",
    x = "Quarter Index",
    y = "Unemployment (%)",
    color = ""
  ) +
  theme_minimal() +
  theme(
    plot.background  = element_rect(fill = "black", color = NA),
    panel.background = element_rect(fill = "black", color = NA),
    legend.background = element_rect(fill = "black", color = NA),
    legend.key        = element_rect(fill = "black", color = NA),
    text              = element_text(color = "white"),
    axis.text         = element_text(color = "white"),
    axis.title        = element_text(color = "white"),
    legend.text       = element_text(color = "white"),
    legend.title      = element_text(color = "white"),
    plot.title        = element_text(color = "white")
  )

View(hist_un_table)
View(forecast_un_table)

# -------------------------------------------------------------
# 5. R-SQUARED (IN-SAMPLE) FOR UNEMPLOYMENT MODEL
# -------------------------------------------------------------

rsq_un <- 1 - sum((actual_un - pred_un)^2) / sum((actual_un - mean(actual_un))^2)
rsq_un





