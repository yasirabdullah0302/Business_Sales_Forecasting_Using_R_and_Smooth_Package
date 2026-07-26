
#  STARTER SCRIPT — Sales Forecasting using smooth Package


# STEP 1: INSTALL PACKAGES 


install.packages("smooth")
install.packages("greybox")
install.packages("dplyr")
install.packages("ggplot2")
install.packages("lubridate")
install.packages("scales")
install.packages("knitr")


library(smooth)      # main forecasting package
library(greybox)     # forecast() aur accuracy() ke liye
library(dplyr)       # data wrangling
library(ggplot2)     # graphs
library(lubridate)   # date parsing
library(scales)      # dollar/comma formatting
library(knitr)       # tables

cat("Libraries loaded!\n")


# ----------------------------------------------------------------
# STEP 3: DATA LOAD 

df <- read.csv("C:\\Users\\PC\\OneDrive\\Desktop\\DAR Folder\\Sale.csv",
               stringsAsFactors = FALSE)


df$Order.Date <- lubridate::dmy(df$Order.Date)
df$Ship.Date  <- lubridate::dmy(df$Ship.Date)

# Check Dataset 
cat("Total rows:", nrow(df), "\n")
cat("Columns:", ncol(df), "\n")
cat("Date range:", format(min(df$Order.Date), "%b %Y"),
    "to", format(max(df$Order.Date), "%b %Y"), "\n")
head(df)

# Quick summary
cat("\nTop Category by Sales:\n")
df %>%
  group_by(Category) %>%
  summarise(Total = sum(Sales), .groups = "drop") %>%
  arrange(desc(Total))


# ----------------------------------------------------------------
# STEP 4: TIME SERIES BANANA
# Do Monthly sales aggregate then ts() that make time series
# ----------------------------------------------------------------

# dplyr:  total sales for each month
monthly_sales <- df %>%
  mutate(YearMonth = format(Order.Date, "%Y-%m")) %>%
  group_by(YearMonth) %>%
  summarise(Total_Sales = sum(Sales, na.rm = TRUE), .groups = "drop") %>%
  arrange(YearMonth)

cat("\nMonthly Sales (first 6 months):\n")
print(head(monthly_sales))
cat("Total months:", nrow(monthly_sales), "\n")

# ts() make object for time series
# frequency = 12 mean monthly data
# start = c(2015, 1) mean January 2015
sales_ts <- ts(monthly_sales$Total_Sales,
               start     = c(2015, 1),
               frequency = 12)
sales_ts
# Time series plot 
plot(sales_ts,
     main = "Monthly Sales 2015-2018",
     ylab = "Sales (USD)",
     xlab = "Year",
     col  = "#1565C0",
     lwd  = 2)


#  EXERCISE 1 
#  Below fill frequency in given space [???] :
#  For Quarterly data frequency = ???
#  For Weekly data ke liye frequency  = ???
# ================================================================

#quarterly_ts <- ts(monthly_sales$Total_Sales, start=c(2015,1), frequency=[])

# weekly_ts    <- ts(monthly_sales$Total_Sales, start=c(2015,1), frequency=[???])


# ----------------------------------------------------------------
# STEP 5: smoothCombine() — ENSEMBLE FORECAST
# This library combine all model
# ETS + CES + ADAM weighted average
# ----------------------------------------------------------------
cat("\n--- smoothCombine() running ---\n")

mes_model <- smoothCombine(
  y       = sales_ts,  # time series input
  h       = 12,        # 12 months ahead forecast
  holdout = TRUE,      # last 12 months test ke liye rakhta hai
  loss    = "MSE",     # Mean Squared Error minimize karo
  ic      = "AICc",    # model selection criterion
  silent  = FALSE      # progress dikhao
)

# Model summary
print(mes_model)

# Forecast values print karo
cat("\nForecasted Sales for 2019:\n")
print(round(as.numeric(mes_model$forecast), 0))

# Simple graph
fc_labels <- format(seq(as.Date("2019-01-01"), by="month", length.out=12), "%b %Y")
fc_df <- data.frame(
  Month = factor(fc_labels, levels = fc_labels),
  Sales = as.numeric(mes_model$forecast)
)

ggplot(fc_df, aes(x = Month, y = Sales, group = 1)) +
  geom_line(color = "#1565C0", linewidth = 1.5) +
  geom_point(size = 3, color = "#1565C0") +
  geom_text(aes(label = scales::dollar(round(Sales, 0))),
            vjust = -1.3, size = 3) +
  scale_y_continuous(labels = scales::dollar,
                     expand = expansion(mult = c(0.05, 0.25))) +
  labs(title    = "My First Forecast — 2019 Sales",
       subtitle = "smoothCombine ensemble model",
       x = "Month", y = "Sales (USD)") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 35, hjust = 1))


# ================================================================
#  EXERCISE 2 — KHUD KARO (3 minutes)
#  Below change the the h value for 6 months forecast
# ================================================================
# my_forecast <- smoothCombine(
#   y       = sales_ts,
#   h       = [???],      
#   holdout = TRUE,
#   silent  = TRUE
# )
# print(round(as.numeric(my_forecast$forecast), 0))
#      
        #   Region Yearly Sales : 
#
# selected_region <- "???"
# 
# region_sales <- df %>%
#   filter(Region == selected_region) %>%
#   mutate(Month = format(Order.Date,"%Y-%m")) %>%
#   group_by(Month) %>%
#   summarise(Total_Sales = sum(Sales),
#             .groups = "drop")
# 
# region_ts <- ts(
#   region_sales$Total_Sales,
#   start = c(2015,1),
#   frequency = ???
# )
# 
# plot(region_ts,
#      main = paste("Monthly Sales -", selected_region, "???"),
#      ylab = "Sales (USD)",
#      xlab = "Year",
#      col = "darkgreen",
#      lwd = 2)

# ----------------------------------------------------------------
# STEP 6: smooth::adam() — ADVANCED MODEL
# ADAM = Augmented Dynamic Adaptive Model
# ETS + ARIMA both together
# model = "ZZZ" mean auto-select best combination
# ----------------------------------------------------------------
cat("\n--- smooth::adam() running ---\n")

adam_model <- smooth::adam(
  data    = sales_ts,
  model   = "ZZZ",    # auto: best Error+Trend+Season combination
  h       = 12,
  holdout = TRUE,
  silent  = FALSE
)

print(adam_model)

# Extract Forecast
adam_fc <- as.numeric(adam_model$forecast)
cat("\nADAM 2019 Forecast:\n")
print(round(adam_fc, 0))

# History + Forecast graph
adam_time <- as.numeric(time(sales_ts))
adam_act  <- as.numeric(sales_ts)
adam_fit  <- as.numeric(fitted(adam_model))
adam_ft   <- tail(adam_time, length(adam_fit))
adam_fct  <- seq(max(adam_time) + 1/12, by = 1/12, length.out = 12)

adam_df <- rbind(
  data.frame(Time = adam_time, Value = adam_act, Type = "Actual"),
  data.frame(Time = adam_ft,   Value = adam_fit, Type = "Fitted"),
  data.frame(Time = adam_fct,  Value = adam_fc,  Type = "Forecast")
)

ggplot(adam_df, aes(x = Time, y = Value, color = Type, linewidth = Type)) +
  geom_line() +
  scale_color_manual(values = c("Actual"   = "#aaaaaa",
                                "Fitted"   = "#ef9a9a",
                                "Forecast" = "#b71c1c")) +
  scale_linewidth_manual(values = c("Actual"=0.8, "Fitted"=1.2, "Forecast"=2.2)) +
  scale_y_continuous(labels = scales::dollar,
                     limits = c(0, max(adam_df$Value, na.rm=TRUE) * 1.15)) +
  scale_x_continuous(breaks = 2015:2020) +
  labs(title    = "ADAM Model — Sales History & 2019 Forecast",
       subtitle = "Grey=Actual | Pink=Fitted | Red=Forecast",
       x = "Year", y = "Sales (USD)", color = "", linewidth = "") +
  theme_minimal(base_size = 12) +
  theme(legend.position  = "top",
        axis.text.x      = element_text(angle = 35, hjust = 1),
        panel.grid.minor = element_blank())


# ================================================================
#  EXERCISE 3 
#  Use model = "ZZZ" instead of "AAN" to see whats the difference?
#  AAN = Additive Error + Additive Trend + No Season

# ================================================================
# my_adam <- smooth::adam(
#   data    = sales_ts,
#   model   = [???],    # "AAN" or "ZZZ" — What's the difference?
#   h       = 12,
#   holdout = TRUE,
#   silent  = TRUE
# )
# print(round(as.numeric(my_adam$forecast), 0))


# ----------------------------------------------------------------
# STEP 8: MODEL ACCURACY COMPARE KARO
# RMSE = Root Mean Squared Error (dollar error)
# MAPE = Mean Absolute % Error
# Lower = Better
# ----------------------------------------------------------------
cat("\n--- Model Accuracy Comparison ---\n")

get_err <- function(mod, ts_obj) {
  r <- tryCatch(as.numeric(residuals(mod)), error = function(e) NULL)
  if (is.null(r) || all(is.na(r))) {
    fv <- tryCatch(as.numeric(fitted(mod)), error = function(e) NULL)
    if (!is.null(fv)) {
      av <- tail(as.numeric(ts_obj), length(fv))
      r  <- av - fv
    } else return(data.frame(RMSE=NA, MAE=NA, MAPE=NA))
  }
  a  <- tail(as.numeric(ts_obj), length(r))
  nz <- !is.na(a) & !is.na(r) & a != 0
  data.frame(
    RMSE = round(sqrt(mean(r^2, na.rm=TRUE)), 0),
    MAE  = round(mean(abs(r),  na.rm=TRUE), 0),
    MAPE = round(mean(abs(r[nz]/a[nz])*100, na.rm=TRUE), 1))
}

e1 <- get_err(mes_model,  sales_ts)
e2 <- get_err(adam_model, sales_ts)
e3 <- get_err(es_model,   sales_ts)

acc <- data.frame(
  Model = c("smoothCombine", "ADAM (ZZZ)", "ETS (AAdN)"),
  RMSE  = c(e1$RMSE, e2$RMSE, e3$RMSE),
  MAE   = c(e1$MAE,  e2$MAE,  e3$MAE),
  MAPE  = c(e1$MAPE, e2$MAPE, e3$MAPE))

acc[is.na(acc)] <- 0
print(knitr::kable(acc, caption = "Model Accuracy Comparison"))

best_model <- acc$Model[which.min(acc$RMSE)]
cat("Best model:", best_model, "\n")

# RMSE bar chart
ggplot(acc, aes(x = reorder(Model, RMSE), y = RMSE, fill = Model)) +
  geom_col(width = 0.55) +
  geom_text(aes(label = paste0("$", scales::comma(RMSE))),
            hjust = -0.1, size = 4, fontface = "bold") +
  coord_flip() +
  scale_fill_manual(values = c("smoothCombine" = "#1565C0",
                                "ADAM (ZZZ)"    = "#b71c1c",
                                "ETS (AAdN)"    = "#1b5e20")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.3))) +
  labs(title    = "Which Model is Most Accurate?",
       subtitle = "Lower RMSE = Better forecast",
       x = "", y = "RMSE (USD)") +
  theme_minimal(base_size = 12) +
  theme(legend.position      = "none",
        panel.grid.major.y   = element_blank())


# ================================================================
#  EXERCISE 4  MAIN EXERCISE

# ================================================================

# MY_CATEGORY <- "[???]"   # Choose your own category
#
# my_cat_ts <- df %>%
#   filter(Category == MY_CATEGORY) %>%
#   mutate(YM = format(Order.Date, "%Y-%m")) %>%
#   group_by(YM) %>%
#   summarise(Sales = sum(Sales), .groups = "drop") %>%
#   arrange(YM) %>%
#   pull(Sales) %>%
#   ts(start = c(2015, 1), frequency = 12)
#
# my_cat_model <- smoothCombine(
#   y       = my_cat_ts,
#   h       = [???],      # How much months used for forecast?
#   holdout = FALSE,
#   silent  = TRUE
# )
#
# cat("My forecast for", MY_CATEGORY, ":\n")
# print(round(as.numeric(my_cat_model$forecast), 0))


# ----------------------------------------------------------------
# STEP 9: PREDICTION INTERVALS
# Future uncertain — Don't know exact value 
# Lower = minimum expected | Point = most likely | Upper = maximum
# ----------------------------------------------------------------
cat("\n--- 95% Prediction Intervals ---\n")

adam_pi <- forecast(adam_model, h = 12,
                    interval = "prediction",
                    level    = 0.95)

pi_df <- data.frame(
  Month = factor(fc_labels, levels = fc_labels),
  Lower = as.numeric(adam_pi$lower),
  Point = as.numeric(adam_pi$mean),
  Upper = as.numeric(adam_pi$upper)
)

cat("\nJan 2019 — Lower:", round(pi_df$Lower[1], 0),
    "| Forecast:", round(pi_df$Point[1], 0),
    "| Upper:", round(pi_df$Upper[1], 0), "\n")

ggplot(pi_df, aes(x = Month, group = 1)) +
  geom_ribbon(aes(ymin = Lower, ymax = Upper),
              fill = "#bbdefb", alpha = 0.45) +
  geom_line(aes(y = Point), color = "#0d47a1", linewidth = 2.0) +
  geom_point(aes(y = Point), size = 3, shape = 21,
             fill = "white", color = "#0d47a1", stroke = 2) +
  geom_text(aes(y = Point, label = scales::dollar(round(Point, 0))),
            vjust = -1.6, size = 2.7, color = "#0d47a1", fontface = "bold") +
  scale_y_continuous(labels   = scales::dollar,
                     expand   = expansion(mult = c(0.05, 0.25))) +
  labs(title    = "Sales Forecast with 95% Prediction Intervals",
       subtitle = "Blue band = uncertainty | Line = most likely value",
       x = "Month (2019)", y = "Sales (USD)") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 35, hjust = 1))



# ----------------------------------------------------------------
# QUICK REFERENCE — smooth Package Functions
# ----------------------------------------------------------------
cat("\n
=== smooth Package — Quick Reference ===

smoothCombine(y, h, holdout, loss, ic)
  → Combine Multiple modele (ensemble)
  → Select Best one when single model is not trusted

smooth::adam(data, model, h, holdout)
  → Most powerful — ETS + ARIMA
  → model='ZZZ' = auto-select best

smooth::es(y, model, h, holdout)
  → Classic ETS model
  → model='AAdN' = damped trend (realistic)

smooth::ces(y, model, h, holdout)
  → Complex exponential smoothing
  → model='simple' = conservative forecast

smooth::ssarima(y, orders, h, holdout)
  → State Space ARIMA
  → orders=list(ar=1, i=1, ma=1)

smooth::oes(y, model, h)
  → Occurrence probability (0 to 1)
  → Useful for intermittent demand

forecast(model, h, interval, level)
  → Future values + prediction intervals
  → interval='prediction', level=0.95

accuracy(model) or residuals(model)
  → Get RMSE, MAE, MAPE 
  → Lower = better model

==========================================
")

cat("Starter Script complete!\n")
