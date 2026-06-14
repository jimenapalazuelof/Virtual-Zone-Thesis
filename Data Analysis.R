# Install packages (data cleaning and data exploration analysis) 
install.packages(c("dplyr", "ggplot2", "lubridate", "readr", "scales", "stringr"))
# Install modelling packages (data modeling)
install.packages(c("forecast", "prophet", "xgboost", "Metrics", "tidyr"))
#Install ML packages
install.packages("prophet")
install.packages(c("caret", "randomForest", "CLVTools"))

# Load libraries
library(dplyr)
library(ggplot2)
library(lubridate)
library(readr)
library(scales)
library(stringr)
library(tidyr)
library(forecast)
library(prophet)
library(xgboost)
library(caret)
library(randomForest)
library(CLVTools)
library(Metrics)
library(pROC)
library(MLmetrics)

# ── Load data ─────────────────────────────────────────────────────────────────
df       <- read.csv2("Detalles reservas cpanel(1).csv", fileEncoding="latin1", stringsAsFactors=FALSE)
channels <- read.csv("como_nos_conocio_text.csv", fileEncoding="latin1", stringsAsFactors=FALSE)


##### DATA CLEANING #########
# ── Standardise gender ────────────────────────────────────────────────────────
df$sexo <- tolower(trimws(df$sexo))
df$sexo <- case_when(
  df$sexo %in% c("femenino", "female") ~ "female",
  df$sexo %in% c("masculino", "male")  ~ "male",
  df$sexo %in% c("otro", "other", "neutro") ~ "other",
  TRUE ~ NA_character_
)

# ── Remove duplicates ─────────────────────────────────────────────────────────
df <- df %>%
  arrange(sexo) %>%
  distinct(reserva, fecha_nacimiento, sexo, .keep_all=TRUE)

# ── Parse dates and numeric columns ──────────────────────────────────────────
df$fecha_actividad  <- dmy(df$fecha_actividad)
df$fecha_reserva    <- dmy(df$fecha_reserva)
df$fecha_nacimiento <- dmy(df$fecha_nacimiento)
df$jugadores        <- as.numeric(df$jugadores)
df$precio_final     <- as.numeric(gsub(",", ".", df$precio_final))

# ── Age ───────────────────────────────────────────────────────────────────────
df$age <- as.numeric(difftime(df$fecha_actividad, df$fecha_nacimiento, units="days")) / 365.25

# ── Binary promotion ──────────────────────────────────────────────────────────
df$IS_PROMOTION <- ifelse(!is.na(df$descuento) & df$descuento != "", 1, 0)

# ── Merge channels ────────────────────────────────────────────────────────────
channels <- channels %>% rename(como_nos_conocio=id, channel_label=texto)
df$como_nos_conocio <- as.numeric(df$como_nos_conocio)
df <- left_join(df, channels, by="como_nos_conocio")

# ── Filter to 5 main cities ───────────────────────────────────────────────────
main_cities <- c("madrid", "alicante", "murcia", "sevilla", "valencia")
df <- df %>% filter(ciudad %in% main_cities)

# ── Temporal features ─────────────────────────────────────────────────────────
df$DAY_OF_WEEK  <- wday(df$fecha_actividad, week_start=1) - 1
df$MONTH        <- month(df$fecha_actividad)
df$WEEK_OF_YEAR <- isoweek(df$fecha_actividad)
df$IS_WEEKEND   <- ifelse(df$DAY_OF_WEEK >= 5, 1, 0)
df$YEAR         <- year(df$fecha_actividad)

# ── Holiday features ──────────────────────────────────────────────────────────
get_holidays <- function(year) {
  as.Date(c(
    paste0(year, "-01-01"),
    paste0(year, "-01-06"),
    paste0(year, "-04-18"),
    paste0(year, "-05-01"),
    paste0(year, "-08-15"),
    paste0(year, "-10-12"),
    paste0(year, "-11-01"),
    paste0(year, "-12-06"),
    paste0(year, "-12-08"),
    paste0(year, "-12-25")
  ))
}

years <- unique(df$YEAR)
all_holidays <- as.Date(unlist(lapply(years, get_holidays)))

df$IS_HOLIDAY <- ifelse(df$fecha_actividad %in% all_holidays, 1, 0)

df$DAYS_TO_HOLIDAY <- sapply(df$fecha_actividad, function(d) {
  if (is.na(d)) return(NA)
  future <- all_holidays[all_holidays > d]
  if (length(future) == 0) return(NA)
  as.numeric(min(future) - d)
})

# ── DEMAND_LEVEL ──────────────────────────────────────────────────────────────
daily_demand <- df %>%
  group_by(fecha_actividad, ciudad) %>%
  summarise(daily_players=sum(jugadores, na.rm=TRUE), .groups="drop")

city_avg <- daily_demand %>%
  group_by(ciudad) %>%
  summarise(avg_players=mean(daily_players, na.rm=TRUE))

daily_demand <- daily_demand %>%
  left_join(city_avg, by="ciudad") %>%
  mutate(DEMAND_LEVEL=daily_players / avg_players)

df <- df %>%
  left_join(daily_demand %>% select(fecha_actividad, ciudad, daily_players, DEMAND_LEVEL),
            by=c("fecha_actividad", "ciudad"))

# ── Save ──────────────────────────────────────────────────────────────────────
write.csv(df, "df_clean.csv", row.names=FALSE)

cat("Done! Shape:", nrow(df), "rows,", ncol(df), "cols\n")
cat("Holiday distribution:\n")
print(table(df$IS_HOLIDAY))
cat("\nDEMAND_LEVEL summary:\n")
print(summary(df$DEMAND_LEVEL))
cat("\nExperience type check:\n")
df %>%
  filter(tipo_experiencia %in% c("gaming", "cultural")) %>%
  group_by(tipo_experiencia) %>%
  summarise(players=sum(jugadores, na.rm=TRUE)) %>%
  mutate(pct=players/sum(players)) %>%
  print()



##### EDA ANALYSIS #########
# ── Thesis theme ──────────────────────────────────────────────────────────────
thesis_theme <- theme_classic() +
  theme(
    text             = element_text(family="Times New Roman", size=11),
    plot.title       = element_text(size=13, face="plain", margin=ggplot2::margin(b=12)),
    axis.title       = element_text(size=11),
    axis.text        = element_text(size=10),
    legend.text      = element_text(size=10),
    legend.title     = element_blank(),
    legend.key       = element_blank(),
    panel.grid       = element_blank(),
    strip.text       = element_text(family="Times New Roman", size=10),
    strip.background = element_blank()
  )

BLUE  <- "#B8D0E0"
CORAL <- "#F7C5BB"
GREEN <- "#B8D4B8"

df_direct <- df %>% filter(tipo_experiencia %in% c("gaming", "cultural"))

# ── 1. Daily demand over time — two panels ────────────────────────────────────
daily_all_plot <- df %>%
  group_by(fecha_actividad) %>%
  summarise(players=sum(jugadores, na.rm=TRUE)) %>%
  mutate(type="All bookings (incl. Fever/externa)")

daily_direct_plot <- df_direct %>%
  group_by(fecha_actividad) %>%
  summarise(players=sum(jugadores, na.rm=TRUE)) %>%
  mutate(type="Direct bookings (gaming & cultural)")

daily_both <- bind_rows(daily_all_plot, daily_direct_plot)

p1 <- ggplot(daily_both, aes(x=fecha_actividad, y=players, color=type)) +
  geom_line(linewidth=0.6) +
  scale_color_manual(values=c(
    "All bookings (incl. Fever/externa)"  = BLUE,
    "Direct bookings (gaming & cultural)" = CORAL)) +
  scale_y_continuous(labels=comma) +
  facet_wrap(~type, scales="free_y", ncol=2) +
  labs(title="Total Daily Players Over Time",
       x="Date", y="Players per Day") +
  thesis_theme +
  theme(axis.text.x=element_text(angle=45, hjust=1),
        legend.position="none")
ggsave("fig1_daily_demand.png", p1, width=12, height=4, dpi=150)
print(p1)

# ── 2. Total players by city — two panels ─────────────────────────────────────
city_all <- df %>%
  group_by(ciudad) %>%
  summarise(players=sum(jugadores, na.rm=TRUE)) %>%
  arrange(players) %>%
  mutate(ciudad=factor(ciudad, levels=ciudad),
         type="All bookings (incl. Fever/externa)")

city_direct <- df_direct %>%
  group_by(ciudad) %>%
  summarise(players=sum(jugadores, na.rm=TRUE)) %>%
  arrange(players) %>%
  mutate(ciudad=factor(ciudad, levels=ciudad),
         type="Direct bookings (gaming & cultural)")

city_both <- bind_rows(city_all, city_direct)

p2 <- ggplot(city_both, aes(x=players, y=ciudad, fill=type)) +
  geom_col(width=0.6) +
  scale_fill_manual(values=c(
    "All bookings (incl. Fever/externa)"  = BLUE,
    "Direct bookings (gaming & cultural)" = CORAL)) +
  scale_x_continuous(labels=comma) +
  facet_wrap(~type, scales="free_x", ncol=2) +
  labs(title="Total Players by City", x="Total Players", y=NULL) +
  thesis_theme +
  theme(legend.position="none")
ggsave("fig2_players_by_city.png", p2, width=12, height=4.5, dpi=150)
print(p2)

# ── 3. Gaming vs Cultural pie ─────────────────────────────────────────────────
exp_counts <- df_direct %>%
  group_by(tipo_experiencia) %>%
  summarise(players=sum(jugadores, na.rm=TRUE)) %>%
  mutate(
    pct   = players / sum(players),
    label = paste0(str_to_title(tipo_experiencia), "\n", percent(pct, accuracy=0.1))
  )

p3 <- ggplot(exp_counts, aes(x="", y=players, fill=tipo_experiencia)) +
  geom_col(width=1, color="white", linewidth=1.5) +
  coord_polar("y") +
  scale_fill_manual(values=c("gaming"=BLUE, "cultural"=CORAL)) +
  geom_text(aes(label=label), position=position_stack(vjust=0.5),
            family="Times New Roman", size=4) +
  labs(title="Gaming vs Cultural Bookings\n(direct bookings only)") +
  thesis_theme +
  theme(axis.text=element_blank(), axis.title=element_blank(),
        axis.ticks=element_blank(), axis.line=element_blank(),
        legend.position="none")
ggsave("fig3_experience_split.png", p3, width=5.5, height=5.5, dpi=150)
print(p3)

# ── 4. Avg by day of week — two panels ───────────────────────────────────────
dow_labels <- c("Mon","Tue","Wed","Thu","Fri","Sat","Sun")

dow_all <- df %>%
  group_by(fecha_actividad) %>%
  summarise(players=sum(jugadores, na.rm=TRUE)) %>%
  mutate(dow=factor(wday(fecha_actividad, week_start=1, label=TRUE), levels=dow_labels)) %>%
  group_by(dow) %>%
  summarise(avg=mean(players, na.rm=TRUE)) %>%
  mutate(type="All bookings (incl. Fever/externa)")

dow_direct <- df_direct %>%
  group_by(fecha_actividad) %>%
  summarise(players=sum(jugadores, na.rm=TRUE)) %>%
  mutate(dow=factor(wday(fecha_actividad, week_start=1, label=TRUE), levels=dow_labels)) %>%
  group_by(dow) %>%
  summarise(avg=mean(players, na.rm=TRUE)) %>%
  mutate(type="Direct bookings (gaming & cultural)")

dow_both <- bind_rows(dow_all, dow_direct)

p4 <- ggplot(dow_both, aes(x=dow, y=avg, fill=type)) +
  geom_col(width=0.6) +
  scale_fill_manual(values=c(
    "All bookings (incl. Fever/externa)"  = BLUE,
    "Direct bookings (gaming & cultural)" = CORAL)) +
  scale_y_continuous(labels=comma) +
  facet_wrap(~type, scales="free_y", ncol=2) +
  labs(title="Average Daily Players by Day of Week",
       x="Day", y="Avg Players per Day") +
  thesis_theme +
  theme(legend.position="none")
ggsave("fig4_dow.png", p4, width=12, height=4.5, dpi=150)
print(p4)

# ── 5. Avg by month — three panels ───────────────────────────────────────────
month_labels <- c("Jan","Feb","Mar","Apr","May","Jun","Jul","Aug","Sep","Oct","Nov","Dec")

month_all_overall <- df %>%
  group_by(fecha_actividad) %>%
  summarise(players=sum(jugadores, na.rm=TRUE)) %>%
  mutate(month=factor(month(fecha_actividad), levels=1:12, labels=month_labels)) %>%
  group_by(month) %>%
  summarise(avg=mean(players, na.rm=TRUE)) %>%
  mutate(type="Overall (incl. Fever/externa)")

month_direct_overall <- df_direct %>%
  group_by(fecha_actividad) %>%
  summarise(players=sum(jugadores, na.rm=TRUE)) %>%
  mutate(month=factor(month(fecha_actividad), levels=1:12, labels=month_labels)) %>%
  group_by(month) %>%
  summarise(avg=mean(players, na.rm=TRUE)) %>%
  mutate(type="Overall (direct only)")

month_alicante <- df %>%
  filter(ciudad=="alicante") %>%
  group_by(fecha_actividad) %>%
  summarise(players=sum(jugadores, na.rm=TRUE)) %>%
  mutate(month=factor(month(fecha_actividad), levels=1:12, labels=month_labels)) %>%
  group_by(month) %>%
  summarise(avg=mean(players, na.rm=TRUE)) %>%
  mutate(type="Alicante (incl. Fever/externa)")

month_three <- bind_rows(month_all_overall, month_direct_overall, month_alicante)
month_three$type <- factor(month_three$type, levels=c(
  "Overall (incl. Fever/externa)",
  "Overall (direct only)",
  "Alicante (incl. Fever/externa)"))

p5 <- ggplot(month_three, aes(x=month, y=avg, fill=type)) +
  geom_col(width=0.6) +
  scale_fill_manual(values=c(
    "Overall (incl. Fever/externa)"   = BLUE,
    "Overall (direct only)"           = CORAL,
    "Alicante (incl. Fever/externa)"  = GREEN)) +
  scale_y_continuous(labels=comma) +
  facet_wrap(~type, scales="free_y", ncol=3) +
  labs(title="Average Daily Players by Month",
       x="Month", y="Avg Players per Day") +
  thesis_theme +
  theme(axis.text.x=element_text(angle=45, hjust=1),
        legend.position="none")
ggsave("fig5_month.png", p5, width=14, height=5, dpi=150)
print(p5)

# ── 6. Holiday vs non-holiday — two panels ───────────────────────────────────
hol_all <- df %>%
  group_by(fecha_actividad) %>%
  summarise(players=sum(jugadores, na.rm=TRUE)) %>%
  mutate(is_holiday=ifelse(fecha_actividad %in% all_holidays, "Holiday", "Non-Holiday")) %>%
  group_by(is_holiday) %>%
  summarise(avg=mean(players, na.rm=TRUE)) %>%
  mutate(type="All bookings (incl. Fever/externa)")

hol_direct <- df_direct %>%
  group_by(fecha_actividad) %>%
  summarise(players=sum(jugadores, na.rm=TRUE)) %>%
  mutate(is_holiday=ifelse(fecha_actividad %in% all_holidays, "Holiday", "Non-Holiday")) %>%
  group_by(is_holiday) %>%
  summarise(avg=mean(players, na.rm=TRUE)) %>%
  mutate(type="Direct bookings (gaming & cultural)")

hol_both <- bind_rows(hol_all, hol_direct)

p6 <- ggplot(hol_both, aes(x=is_holiday, y=avg, fill=type)) +
  geom_col(width=0.5) +
  scale_fill_manual(values=c(
    "All bookings (incl. Fever/externa)"  = BLUE,
    "Direct bookings (gaming & cultural)" = CORAL)) +
  scale_y_continuous(labels=comma) +
  facet_wrap(~type, scales="free_y", ncol=2) +
  labs(title="Average Daily Players: Holiday vs Non-Holiday",
       x=NULL, y="Avg Players per Day") +
  thesis_theme +
  theme(legend.position="none")
ggsave("fig6_holiday.png", p6, width=10, height=4.5, dpi=150)
print(p6)

print("All figures saved!")



####### RQ1: Demand Forecasting (SARIMA, Prophet, XGBoost per city) ############

## Prepare daily demand data per city (including externa) ----------------------
daily_demand <- df %>%
  group_by(fecha_actividad, ciudad) %>%
  summarise(players=sum(jugadores, na.rm=TRUE), .groups="drop")

## Fill missing dates with zeros per city --------------------------------------
full_dates <- seq(min(daily_demand$fecha_actividad),
                  max(daily_demand$fecha_actividad),
                  by="day")

daily_demand_full <- daily_demand %>%
  group_by(ciudad) %>%
  complete(fecha_actividad=full_dates, fill=list(players=0)) %>%
  ungroup()

## Add temporal and holiday features -------------------------------------------
daily_demand_full <- daily_demand_full %>%
  mutate(
    DAY_OF_WEEK  = wday(fecha_actividad, week_start=1) - 1,
    MONTH        = month(fecha_actividad),
    WEEK_OF_YEAR = isoweek(fecha_actividad),
    IS_WEEKEND   = ifelse(DAY_OF_WEEK >= 5, 1, 0),
    IS_HOLIDAY   = ifelse(fecha_actividad %in% all_holidays, 1, 0),
    DAYS_TO_HOLIDAY = sapply(fecha_actividad, function(d) {
      future <- all_holidays[all_holidays > d]
      if (length(future) == 0) return(NA)
      as.numeric(min(future) - d)
    })
  )

## Check -----------------------------------------------------------------------
cat("Rows per city after filling:\n")
print(table(daily_demand_full$ciudad))

## Train/test split — last 90 days as test -------------------------------------
cutoff_date <- max(daily_demand_full$fecha_actividad) - 90

cat("Train up to:", as.character(cutoff_date), "\n")
cat("Test from:", as.character(cutoff_date + 1), "\n")

## Function to evaluate models per city ----------------------------------------
cities <- c("alicante", "madrid", "murcia", "sevilla", "valencia")
results <- data.frame()

for (city in cities) {
  
  cat("\n── Processing:", city, "──\n")
  
  city_data <- daily_demand_full %>%
    filter(ciudad == city) %>%
    arrange(fecha_actividad)
  
  ## Use data from city's first non-zero day -----------------------------------
  first_active <- min(city_data$fecha_actividad[city_data$players > 0])
  city_data <- city_data %>% filter(fecha_actividad >= first_active)
  
  train <- city_data %>% filter(fecha_actividad <= cutoff_date)
  test  <- city_data %>% filter(fecha_actividad > cutoff_date)
  
  cat("Train rows:", nrow(train), "| Test rows:", nrow(test), "\n")
  cat("First active date:", as.character(first_active), "\n")
  
  ## SARIMA --------------------------------------------------------------------
  ts_train <- ts(train$players, frequency=7)
  sarima_fit <- auto.arima(ts_train, seasonal=TRUE, stepwise=TRUE, approximation=TRUE)
  sarima_pred <- forecast(sarima_fit, h=nrow(test))$mean
  sarima_rmse <- rmse(test$players, sarima_pred)
  sarima_mae  <- mae(test$players, sarima_pred)
  cat("SARIMA — RMSE:", round(sarima_rmse, 2), "| MAE:", round(sarima_mae, 2), "\n")
  
  ## Prophet -------------------------------------------------------------------
  prophet_train <- train %>% rename(ds=fecha_actividad, y=players)
  prophet_test  <- test  %>% rename(ds=fecha_actividad, y=players)
  
  m <- prophet(prophet_train, yearly.seasonality=TRUE, weekly.seasonality=TRUE,
               daily.seasonality=FALSE, seasonality.mode="multiplicative")
  future <- make_future_dataframe(m, periods=nrow(test))
  forecast_prophet <- predict(m, future)
  prophet_pred <- tail(forecast_prophet$yhat, nrow(test))
  prophet_pred <- pmax(prophet_pred, 0)
  prophet_rmse <- rmse(test$players, prophet_pred)
  prophet_mae  <- mae(test$players, prophet_pred)
  cat("Prophet — RMSE:", round(prophet_rmse, 2), "| MAE:", round(prophet_mae, 2), "\n")
  
  ## XGBoost -------------------------------------------------------------------
  features <- c("DAY_OF_WEEK", "MONTH", "WEEK_OF_YEAR", "IS_WEEKEND", 
                "IS_HOLIDAY", "DAYS_TO_HOLIDAY")
  
  train_x <- as.matrix(train %>% select(all_of(features)) %>% mutate(across(everything(), ~replace_na(., 0))))
  test_x  <- as.matrix(test  %>% select(all_of(features)) %>% mutate(across(everything(), ~replace_na(., 0))))
  train_y <- train$players
  
  xgb_fit  <- xgb.train(
    params  = list(objective="reg:squarederror", learning_rate=0.1, max_depth=6),
    data    = xgb.DMatrix(data=train_x, label=train_y),
    nrounds = 100
  )
  xgb_pred <- predict(xgb_fit, xgb.DMatrix(data=test_x))
  xgb_pred <- pmax(xgb_pred, 0)
  xgb_rmse <- rmse(test$players, xgb_pred)
  xgb_mae  <- mae(test$players, xgb_pred)
  cat("XGBoost — RMSE:", round(xgb_rmse, 2), "| MAE:", round(xgb_mae, 2), "\n")
  
  ## Store results -------------------------------------------------------------
  results <- bind_rows(results, data.frame(
    city    = city,
    model   = c("SARIMA", "Prophet", "XGBoost"),
    RMSE    = c(sarima_rmse, prophet_rmse, xgb_rmse),
    MAE     = c(sarima_mae, prophet_mae, xgb_mae)))}
cat("\n── Final Results ──\n")
print(results %>% arrange(city, RMSE))


###### DEMAND RESULTS VISUALIZATION #######

## Plot model comparison results -----------------------------------------------
results$model <- factor(results$model, levels=c("SARIMA", "Prophet", "XGBoost"))
results$city  <- factor(results$city,  levels=c("alicante", "madrid", "murcia", "sevilla", "valencia"))

## RMSE comparison -------------------------------------------------------------
p_rmse <- ggplot(results, aes(x=model, y=RMSE, fill=model)) +
  geom_col(width=0.6) +
  scale_fill_manual(values=c("SARIMA"=BLUE, "Prophet"=CORAL, "XGBoost"=GREEN)) +
  scale_y_continuous(labels=comma) +
  facet_wrap(~city, scales="free_y", ncol=3) +
  labs(title="Demand Forecasting — RMSE by Model and City",
       x=NULL, y="RMSE") +
  thesis_theme +
  theme(legend.position="bottom",
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank())
ggsave("fig_forecast_rmse.png", p_rmse, width=12, height=7, dpi=150)
print(p_rmse)

## MAE comparison --------------------------------------------------------------
p_mae <- ggplot(results, aes(x=model, y=MAE, fill=model)) +
  geom_col(width=0.6) +
  scale_fill_manual(values=c("SARIMA"=BLUE, "Prophet"=CORAL, "XGBoost"=GREEN)) +
  scale_y_continuous(labels=comma) +
  facet_wrap(~city, scales="free_y", ncol=3) +
  labs(title="Demand Forecasting — MAE by Model and City",
       x=NULL, y="MAE") +
  thesis_theme +
  theme(legend.position="bottom",
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank())
ggsave("fig_forecast_mae.png", p_mae, width=12, height=7, dpi=150)
print(p_mae)


####### RQ2: Retention Model with RFM features (Logistic, Random, XGBoost) ############

# Customer retention data preparation -----------------------------------------
df_retention <- df %>%
  filter(tipo_experiencia %in% c("gaming", "cultural")) %>%
  filter(!is.na(fecha_nacimiento)) %>%
  filter(age >= 5 & age <= 90) %>%
  arrange(fecha_actividad)

cat("Rows for retention modelling:", nrow(df_retention), "\n")
cat("Date range:", as.character(min(df_retention$fecha_actividad)), 
    "to", as.character(max(df_retention$fecha_actividad)), "\n")

## Build customer-level RFM features -------------------------------------------
## Customer identified by birthdate + city + gender
observation_end <- max(df_retention$fecha_actividad)

customer_rfm <- df_retention %>%
  group_by(fecha_nacimiento, ciudad, sexo) %>%
  summarise(
    first_booking  = min(fecha_actividad),
    last_booking   = max(fecha_actividad),
    frequency      = n_distinct(reserva),
    monetary       = mean(precio_final, na.rm=TRUE),
    recency        = as.numeric(observation_end - max(fecha_actividad)),
    avg_group_size = mean(jugadores, na.rm=TRUE),
    n_gaming       = sum(tipo_experiencia=="gaming"),
    n_cultural     = sum(tipo_experiencia=="cultural"),
    IS_PROMOTION   = max(IS_PROMOTION),
    avg_demand     = mean(DEMAND_LEVEL, na.rm=TRUE),
    .groups="drop"
  ) %>%
  mutate(
    pct_gaming = n_gaming / (n_gaming + n_cultural),
    tenure     = as.numeric(last_booking - first_booking)
  )

cat("Unique customers:", nrow(customer_rfm), "\n")
cat("RFM summary:\n")
print(summary(customer_rfm %>% select(recency, frequency, monetary, avg_demand)))

## Calibration/holdout split ---------------------------------------------------
cal_end  <- as.Date("2025-06-01")
hold_end <- max(df_retention$fecha_actividad)

cat("Calibration period:", as.character(min(df_retention$fecha_actividad)), 
    "to", as.character(cal_end), "\n")
cat("Holdout period:", as.character(cal_end + 1), 
    "to", as.character(hold_end), "\n")

## Split data ------------------------------------------------------------------
df_cal  <- df_retention %>% filter(fecha_actividad <= cal_end)
df_hold <- df_retention %>% filter(fecha_actividad > cal_end)

cat("\nCalibration rows:", nrow(df_cal), "\n")
cat("Holdout rows:", nrow(df_hold), "\n")

## Build RFM using calibration period only -------------------------------------
## Customer identified by birthdate + city + gender
customer_rfm_cal <- df_cal %>%
  group_by(fecha_nacimiento, ciudad, sexo) %>%
  summarise(
    first_booking  = min(fecha_actividad),
    last_booking   = max(fecha_actividad),
    frequency      = n_distinct(reserva),
    monetary       = mean(precio_final, na.rm=TRUE),
    recency        = as.numeric(cal_end - max(fecha_actividad)),
    avg_group_size = mean(jugadores, na.rm=TRUE),
    n_gaming       = sum(tipo_experiencia=="gaming"),
    n_cultural     = sum(tipo_experiencia=="cultural"),
    IS_PROMOTION   = max(IS_PROMOTION),
    avg_demand     = mean(DEMAND_LEVEL, na.rm=TRUE),
    .groups="drop"
  ) %>%
  mutate(
    pct_gaming = n_gaming / (n_gaming + n_cultural),
    tenure     = as.numeric(last_booking - first_booking)
  )

## Define return within 90 and 180 days after calibration end ------------------
holdout_returns <- df_hold %>%
  group_by(fecha_nacimiento, ciudad, sexo) %>%
  summarise(
    first_return = min(fecha_actividad),
    .groups="drop"
  ) %>%
  mutate(
    days_to_return = as.numeric(first_return - cal_end),
    returned_90    = ifelse(days_to_return <= 90,  1, 0),
    returned_180   = ifelse(days_to_return <= 180, 1, 0)
  )

## Join RFM with targets -------------------------------------------------------
data_final <- customer_rfm_cal %>%
  left_join(holdout_returns %>% select(fecha_nacimiento, ciudad, sexo,
                                       returned_90, returned_180),
            by=c("fecha_nacimiento", "ciudad", "sexo")) %>%
  mutate(
    returned_90  = replace_na(returned_90,  0),
    returned_180 = replace_na(returned_180, 0)
  )

cat("\nCustomers in calibration:", nrow(data_final), "\n")
cat("90-day return rate:",  round(mean(data_final$returned_90)*100,  1), "%\n")
cat("180-day return rate:", round(mean(data_final$returned_180)*100, 1), "%\n")

## Model features --------------------------------------------------------------
features <- c("recency", "frequency", "monetary", "avg_group_size",
              "pct_gaming", "tenure", "IS_PROMOTION", "avg_demand")

run_retention_models <- function(data, target_col, window_name) {
  
  cat("\n════ Window:", window_name, "════\n")
  
  ## Prepare data --------------------------------------------------------------
  model_data <- data %>%
    select(all_of(features), returned=all_of(target_col)) %>%
    mutate(across(everything(), ~replace_na(., 0))) %>%
    mutate(returned=factor(returned, levels=c(0,1), labels=c("no","yes")))
  
  ## Train/test split (80/20) --------------------------------------------------
  set.seed(42)
  train_idx  <- createDataPartition(model_data$returned, p=0.8, list=FALSE)
  train_data <- model_data[train_idx, ]
  test_data  <- model_data[-train_idx, ]
  
  ## Class imbalance weights ---------------------------------------------------
  class_weights <- ifelse(train_data$returned=="yes",
                          sum(train_data$returned=="no") / sum(train_data$returned=="yes"),
                          1)
  
  ctrl <- trainControl(method="cv", number=5, classProbs=TRUE,
                       summaryFunction=twoClassSummary, savePredictions=TRUE)
  
  ## Logistic Regression -------------------------------------------------------
  lr_fit       <- train(returned ~ ., data=train_data, method="glm", family="binomial",
                        trControl=ctrl, metric="ROC", weights=class_weights)
  lr_pred      <- predict(lr_fit, test_data)
  lr_pred_prob <- predict(lr_fit, test_data, type="prob")[,"yes"]
  lr_f1  <- F1_Score(test_data$returned, lr_pred, positive="yes")
  lr_auc <- as.numeric(pROC::roc(test_data$returned, lr_pred_prob)$auc)
  cat("Logistic Regression — F1:", round(lr_f1,3), "| AUC:", round(lr_auc,3), "\n")
  
  ## Random Forest -------------------------------------------------------------
  rf_fit       <- train(returned ~ ., data=train_data, method="rf", ntree=100,
                        trControl=ctrl, metric="ROC", weights=class_weights)
  rf_pred      <- predict(rf_fit, test_data)
  rf_pred_prob <- predict(rf_fit, test_data, type="prob")[,"yes"]
  rf_f1  <- F1_Score(test_data$returned, rf_pred, positive="yes")
  rf_auc <- as.numeric(pROC::roc(test_data$returned, rf_pred_prob)$auc)
  cat("Random Forest — F1:", round(rf_f1,3), "| AUC:", round(rf_auc,3), "\n")
  
  ## XGBoost -------------------------------------------------------------------
  train_x   <- as.matrix(train_data %>% select(all_of(features)))
  test_x    <- as.matrix(test_data  %>% select(all_of(features)))
  train_y   <- ifelse(train_data$returned=="yes", 1, 0)
  test_y    <- ifelse(test_data$returned=="yes",  1, 0)
  scale_pos <- sum(train_y==0) / sum(train_y==1)
  
  xgb_fit <- xgb.train(
    params  = list(objective="binary:logistic", learning_rate=0.1,
                   max_depth=6, scale_pos_weight=scale_pos),
    data    = xgb.DMatrix(data=train_x, label=train_y),
    nrounds = 100
  )
  xgb_pred_prob <- predict(xgb_fit, xgb.DMatrix(data=test_x))
  xgb_pred      <- ifelse(xgb_pred_prob > 0.5, "yes", "no")
  xgb_f1  <- F1_Score(test_data$returned, xgb_pred, positive="yes")
  xgb_auc <- as.numeric(pROC::roc(test_y, xgb_pred_prob)$auc)
  cat("XGBoost — F1:", round(xgb_f1,3), "| AUC:", round(xgb_auc,3), "\n")
  
  return(data.frame(
    window = window_name,
    model  = c("Logistic Regression", "Random Forest", "XGBoost"),
    F1     = c(lr_f1, rf_f1, xgb_f1),
    AUC    = c(lr_auc, rf_auc, xgb_auc)
  ))
}

## Run models ------------------------------------------------------------------
results_90  <- run_retention_models(data_final, "returned_90",  "90 days")
results_180 <- run_retention_models(data_final, "returned_180", "180 days")

retention_results <- bind_rows(results_90, results_180)
cat("\n── Final Retention Results ──\n")
print(retention_results)



####### RQ2: VISUALISATION #######

## Retention results plot ------------------------------------------------------
retention_results$model  <- factor(retention_results$model,
                                   levels=c("Logistic Regression", "Random Forest", "XGBoost"))
retention_results$window <- factor(retention_results$window,
                                   levels=c("90 days", "180 days"))

## AUC comparison --------------------------------------------------------------
p_rq2_auc <- ggplot(retention_results, aes(x=model, y=AUC, fill=model)) +
  geom_col(width=0.6) +
  scale_fill_manual(values=c("Logistic Regression"=BLUE, "Random Forest"=CORAL, "XGBoost"=GREEN)) +
  scale_y_continuous(labels=comma, limits=c(0,1)) +
  facet_wrap(~window, ncol=2) +
  labs(title="Retention Model — AUC by Model and Window",
       x=NULL, y="ROC-AUC") +
  thesis_theme +
  theme(legend.position="bottom",
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank())
ggsave("fig_rq2_auc.png", p_rq2_auc, width=10, height=5, dpi=150)
print(p_rq2_auc)

## F1 comparison ---------------------------------------------------------------
p_rq2_f1 <- ggplot(retention_results, aes(x=model, y=F1, fill=model)) +
  geom_col(width=0.6) +
  scale_fill_manual(values=c("Logistic Regression"=BLUE, "Random Forest"=CORAL, "XGBoost"=GREEN)) +
  scale_y_continuous(labels=comma, limits=c(0,1)) +
  facet_wrap(~window, ncol=2) +
  labs(title="Retention Model — F1 by Model and Window",
       x=NULL, y="F1 Score") +
  thesis_theme +
  theme(legend.position="bottom",
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank())
ggsave("fig_rq2_f1.png", p_rq2_f1, width=10, height=5, dpi=150)
print(p_rq2_f1)



####### RQ3: Model comparison with and without DEMAND_LEVEL ############

features_base <- c("recency", "frequency", "monetary", "avg_group_size",
                   "pct_gaming", "tenure", "IS_PROMOTION")

features_demand <- c("recency", "frequency", "monetary", "avg_group_size",
                     "pct_gaming", "tenure", "IS_PROMOTION", "avg_demand")

run_retention_models_rq3 <- function(data, target_col, window_name, features, model_type) {
  
  ## Prepare data --------------------------------------------------------------
  model_data <- data %>%
    select(all_of(features), returned=all_of(target_col)) %>%
    mutate(across(everything(), ~replace_na(., 0))) %>%
    mutate(returned=factor(returned, levels=c(0,1), labels=c("no","yes")))
  
  ## Train/test split (80/20) --------------------------------------------------
  set.seed(42)
  train_idx  <- createDataPartition(model_data$returned, p=0.8, list=FALSE)
  train_data <- model_data[train_idx, ]
  test_data  <- model_data[-train_idx, ]
  
  ## Class imbalance weights ---------------------------------------------------
  class_weights <- ifelse(train_data$returned=="yes",
                          sum(train_data$returned=="no") / sum(train_data$returned=="yes"),
                          1)
  
  ctrl <- trainControl(method="cv", number=5, classProbs=TRUE,
                       summaryFunction=twoClassSummary, savePredictions=TRUE)
  
  ## Logistic Regression -------------------------------------------------------
  lr_fit       <- train(returned ~ ., data=train_data, method="glm", family="binomial",
                        trControl=ctrl, metric="ROC", weights=class_weights)
  lr_pred      <- predict(lr_fit, test_data)
  lr_pred_prob <- predict(lr_fit, test_data, type="prob")[,"yes"]
  lr_f1  <- F1_Score(test_data$returned, lr_pred, positive="yes")
  lr_auc <- as.numeric(pROC::roc(test_data$returned, lr_pred_prob)$auc)
  
  ## Random Forest -------------------------------------------------------------
  rf_fit       <- train(returned ~ ., data=train_data, method="rf", ntree=100,
                        trControl=ctrl, metric="ROC", weights=class_weights)
  rf_pred      <- predict(rf_fit, test_data)
  rf_pred_prob <- predict(rf_fit, test_data, type="prob")[,"yes"]
  rf_f1  <- F1_Score(test_data$returned, rf_pred, positive="yes")
  rf_auc <- as.numeric(pROC::roc(test_data$returned, rf_pred_prob)$auc)
  
  ## XGBoost -------------------------------------------------------------------
  train_x   <- as.matrix(train_data %>% select(all_of(features)))
  test_x    <- as.matrix(test_data  %>% select(all_of(features)))
  train_y   <- ifelse(train_data$returned=="yes", 1, 0)
  test_y    <- ifelse(test_data$returned=="yes",  1, 0)
  scale_pos <- sum(train_y==0) / sum(train_y==1)
  
  xgb_fit <- xgb.train(
    params  = list(objective="binary:logistic", learning_rate=0.1,
                   max_depth=6, scale_pos_weight=scale_pos),
    data    = xgb.DMatrix(data=train_x, label=train_y),
    nrounds = 100
  )
  xgb_pred_prob <- predict(xgb_fit, xgb.DMatrix(data=test_x))
  xgb_pred      <- ifelse(xgb_pred_prob > 0.5, "yes", "no")
  xgb_f1  <- F1_Score(test_data$returned, xgb_pred, positive="yes")
  xgb_auc <- as.numeric(pROC::roc(test_y, xgb_pred_prob)$auc)
  
  return(data.frame(
    window     = window_name,
    model_type = model_type,
    model      = c("Logistic Regression", "Random Forest", "XGBoost"),
    F1         = c(lr_f1, rf_f1, xgb_f1),
    AUC        = c(lr_auc, rf_auc, xgb_auc)
  ))
}

## Run all combinations --------------------------------------------------------
cat("Running 90-day window without demand...\n")
r_90_base    <- run_retention_models_rq3(data_final, "returned_90",  "90 days",  features_base,   "Without DEMAND_LEVEL")
cat("Running 90-day window with demand...\n")
r_90_demand  <- run_retention_models_rq3(data_final, "returned_90",  "90 days",  features_demand, "With DEMAND_LEVEL")
cat("Running 180-day window without demand...\n")
r_180_base   <- run_retention_models_rq3(data_final, "returned_180", "180 days", features_base,   "Without DEMAND_LEVEL")
cat("Running 180-day window with demand...\n")
r_180_demand <- run_retention_models_rq3(data_final, "returned_180", "180 days", features_demand, "With DEMAND_LEVEL")

rq3_results <- bind_rows(r_90_base, r_90_demand, r_180_base, r_180_demand)

cat("\n── RQ3 Results ──\n")
print(rq3_results %>% arrange(window, model, model_type))


####### RQ3: VISUALISATION #######

## RQ3 results plot ------------------------------------------------------------
rq3_results$model      <- factor(rq3_results$model, 
                                 levels=c("Logistic Regression", "Random Forest", "XGBoost"))
rq3_results$model_type <- factor(rq3_results$model_type, 
                                 levels=c("Without DEMAND_LEVEL", "With DEMAND_LEVEL"))
rq3_results$window     <- factor(rq3_results$window, 
                                 levels=c("90 days", "180 days"))

## AUC comparison --------------------------------------------------------------
p_rq3_auc <- ggplot(rq3_results, aes(x=model, y=AUC, fill=model_type)) +
  geom_col(position="dodge", width=0.6) +
  scale_fill_manual(values=c("Without DEMAND_LEVEL"=BLUE, "With DEMAND_LEVEL"=CORAL)) +
  facet_wrap(~window, ncol=2) +
  labs(title="RQ3 — Impact of DEMAND_LEVEL on Retention Model AUC",
       x=NULL, y="ROC-AUC") +
  thesis_theme +
  theme(legend.position="bottom",
        axis.text.x=element_text(angle=25, hjust=1))
ggsave("fig_rq3_auc.png", p_rq3_auc, width=10, height=5, dpi=150)
print(p_rq3_auc)

## F1 comparison ---------------------------------------------------------------
p_rq3_f1 <- ggplot(rq3_results, aes(x=model, y=F1, fill=model_type)) +
  geom_col(position="dodge", width=0.6) +
  scale_fill_manual(values=c("Without DEMAND_LEVEL"=BLUE, "With DEMAND_LEVEL"=CORAL)) +
  facet_wrap(~window, ncol=2) +
  labs(title="RQ3 — Impact of DEMAND_LEVEL on Retention Model F1",
       x=NULL, y="F1 Score") +
  thesis_theme +
  theme(legend.position="bottom",
        axis.text.x=element_text(angle=25, hjust=1))
ggsave("fig_rq3_f1.png", p_rq3_f1, width=10, height=5, dpi=150)
print(p_rq3_f1)


# ── Check for potential leakage ───────────────────────────────────────────────
cat("=== Feature correlations with 90-day target ===\n")
data_final %>%
  select(all_of(features), returned_90) %>%
  mutate(across(everything(), ~replace_na(., 0))) %>%
  summarise(across(all_of(features), ~round(cor(., returned_90), 3))) %>%
  print()

cat("\n=== Frequency vs returned_90 ===\n")
data_final %>%
  group_by(frequency, returned_90) %>%
  summarise(n=n(), .groups="drop") %>%
  filter(frequency <= 5) %>%
  print()


####### RQ4: FEATURE IMPORTANCE #######

## Random Forest feature importance (180-day, with DEMAND_LEVEL) ---------------
model_data_180 <- data_final %>%
  select(all_of(features_demand), returned=returned_180) %>%
  mutate(across(everything(), ~replace_na(., 0))) %>%
  mutate(returned=factor(returned, levels=c(0,1), labels=c("no","yes")))

set.seed(42)
train_idx  <- createDataPartition(model_data_180$returned, p=0.8, list=FALSE)
train_data <- model_data_180[train_idx, ]

rf_final <- randomForest(returned ~ ., data=train_data, ntree=100, importance=TRUE)

importance_df <- data.frame(
  feature    = rownames(importance(rf_final)),
  importance = importance(rf_final)[, "MeanDecreaseGini"]
) %>% arrange(desc(importance)) %>%
  mutate(feature=factor(feature, levels=rev(feature)))

p_imp_180 <- ggplot(importance_df, aes(x=importance, y=feature)) +
  geom_col(fill=CORAL, width=0.6) +
  labs(title="Feature Importance — Random Forest\n(180-day window, with DEMAND_LEVEL)",
       x="Mean Decrease Gini", y=NULL) +
  thesis_theme
ggsave("fig_feature_importance_180.png", p_imp_180, width=8, height=5, dpi=150)
print(p_imp_180)

## Random Forest feature importance (90-day, with DEMAND_LEVEL) ----------------
model_data_90 <- data_final %>%
  select(all_of(features_demand), returned=returned_90) %>%
  mutate(across(everything(), ~replace_na(., 0))) %>%
  mutate(returned=factor(returned, levels=c(0,1), labels=c("no","yes")))

set.seed(42)
train_idx  <- createDataPartition(model_data_90$returned, p=0.8, list=FALSE)
train_data <- model_data_90[train_idx, ]

rf_final_90 <- randomForest(returned ~ ., data=train_data, ntree=100, importance=TRUE)

importance_df_90 <- data.frame(
  feature    = rownames(importance(rf_final_90)),
  importance = importance(rf_final_90)[, "MeanDecreaseGini"]
) %>% arrange(desc(importance)) %>%
  mutate(feature=factor(feature, levels=rev(feature)))

p_imp_90 <- ggplot(importance_df_90, aes(x=importance, y=feature)) +
  geom_col(fill=BLUE, width=0.6) +
  labs(title="Feature Importance — Random Forest\n(90-day window, with DEMAND_LEVEL)",
       x="Mean Decrease Gini", y=NULL) +
  thesis_theme
ggsave("fig_feature_importance_90.png", p_imp_90, width=8, height=5, dpi=150)
print(p_imp_90)


## Appendix A
# ── Descriptive statistics ────────────────────────────────────────────────────
cat("=== Dataset Overview ===\n")
cat("Total observations:", nrow(df), "\n")
cat("Unique reservations:", n_distinct(df$reserva), "\n")
cat("Date range:", as.character(min(df$fecha_actividad, na.rm=TRUE)), 
    "to", as.character(max(df$fecha_actividad, na.rm=TRUE)), "\n")
cat("Cities:", paste(sort(unique(df$ciudad)), collapse=", "), "\n")

cat("\n=== Direct Bookings ===\n")
cat("Total rows:", nrow(df_direct), "\n")
cat("Unique customers:", nrow(customer_rfm), "\n")
cat("Unique reservations:", n_distinct(df_direct$reserva), "\n")

cat("\n=== Spending ===\n")
df_direct %>%
  summarise(
    avg_booking_price    = round(mean(precio_final, na.rm=TRUE), 2),
    median_booking_price = round(median(precio_final, na.rm=TRUE), 2),
    avg_group_size       = round(mean(jugadores, na.rm=TRUE), 2),
    avg_price_per_player = round(median(precio_final/jugadores, na.rm=TRUE), 2)
  ) %>% print()

cat("\n=== Return Rates ===\n")
cat("90-day return rate:", round(mean(data_final$returned_90)*100, 1), "%\n")
cat("180-day return rate:", round(mean(data_final$returned_180)*100, 1), "%\n")

















































































































