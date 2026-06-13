# load necessary packages
packages <- c(
  "quantmod", "moments", "ggplot2", "dplyr", "writexl", 
  "lubridate", "scales", "tools", "tseries", "forecast", 
  "rugarch", "FinTS", "xts", "zoo", "gridExtra"
)

install.packages(setdiff(packages, rownames(installed.packages())))
lapply(packages, library, character.only = TRUE)

# part a: fetch and clean stock data
ticker <- "COALINDIA.NS"

getSymbols(ticker,
           src         = "yahoo",
           from        = "2015-01-01",
           to          = "2026-01-01",
           auto.assign = TRUE)

prices_xts <- Ad(COALINDIA.NS)
prices_xts <- na.omit(prices_xts)

price_df <- data.frame(
  Date   = index(prices_xts),
  Price  = as.numeric(prices_xts),
  Source = "Yahoo Finance / COALINDIA.NS"
)

cat("Date range:", as.character(min(price_df$Date)),
    "to", as.character(max(price_df$Date)), "\n")
cat("Total trading days:", nrow(price_df), "\n")

# calculate daily log returns
price_df <- price_df %>%
  arrange(Date) %>%
  mutate(LogReturn = c(NA, diff(log(Price))))

clean_df <- price_df %>%
  filter(!is.na(LogReturn)) %>%
  select(Date, Price, LogReturn, Source)

write_xlsx(clean_df, "COALINDIA_PartA_Data.xlsx")
cat("Excel exported: COALINDIA_PartA_Data.xlsx\n")

md5 <- md5sum("COALINDIA_PartA_Data.xlsx")
cat("MD5 Checksum:", md5, "\n")

# compute summary statistics for the full period
returns <- clean_df$LogReturn

min_date <- clean_df$Date[which.min(returns)]
max_date <- clean_df$Date[which.max(returns)]

stats_full <- data.frame(
  Statistic = c("Mean", "Median", "Std Dev", "Skewness",
                "Excess Kurtosis", "Minimum", "Maximum",
                "Date of Min Return", "Date of Max Return"),
  Value = c(
    round(mean(returns), 6),
    round(median(returns), 6),
    round(sd(returns), 6),
    round(skewness(returns), 6),
    round(kurtosis(returns) - 3, 6),
    round(min(returns), 6),
    round(max(returns), 6),
    as.character(min_date),
    as.character(max_date)
  )
)

print(stats_full)

# generate basic series plots
p1 <- ggplot(clean_df, aes(x = Date, y = Price)) +
  geom_line(color = "#1a3c5e", linewidth = 0.8, lineend = "round") +
  scale_x_date(date_breaks = "6 months", date_labels = "%b-%Y") +
  scale_y_continuous(labels = scales::comma,
                     breaks = scales::pretty_breaks(n = 10)) +
  labs(title = "COALINDIA: Adjusted Closing Price (Jan 2015 – Dec 2025)",
       x = "Date", y = "Price (INR)") +
  theme_minimal(base_size = 12) +
  theme(
    panel.border       = element_rect(color = "black", fill = NA, linewidth = 0.7),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_line(color = "grey85", linewidth = 0.3),
    panel.grid.major.y = element_line(color = "grey80", linewidth = 0.3),
    axis.text.x        = element_text(angle = 45, hjust = 1),
    plot.title         = element_text(face = "bold", size = 13)
  )

print(p1)
ggsave("COALINDIA_A4a_Price.png", p1, width = 10, height = 4, dpi = 250)

p2 <- ggplot(clean_df, aes(x = Date, y = LogReturn)) +
  geom_line(color = "#c0392b", linewidth = 0.3, alpha = 0.75, lineend = "round") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black", linewidth = 0.6) +
  scale_x_date(date_breaks = "6 months", date_labels = "%b-%Y") +
  scale_y_continuous(breaks = scales::pretty_breaks(n = 10)) +
  labs(title = "COALINDIA: Daily Log Returns (Jan 2015 – Dec 2025)",
       x = "Date", y = "Log Return") +
  theme_minimal(base_size = 12) +
  theme(
    panel.border       = element_rect(color = "black", fill = NA, linewidth = 0.7),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_line(color = "grey85", linewidth = 0.25),
    panel.grid.major.y = element_line(color = "grey80", linewidth = 0.25),
    axis.text.x        = element_text(angle = 45, hjust = 1),
    plot.title         = element_text(face = "bold", size = 13)
  )

print(p2)
ggsave("COALINDIA_A4b_LogReturns.png", p2, width = 10, height = 4, dpi = 250)

p3 <- ggplot(clean_df, aes(x = LogReturn)) +
  geom_histogram(aes(y = after_stat(density)),
                 bins = 70, fill = "#2980b9", color = "white", alpha = 0.8) +
  stat_function(fun  = dnorm,
                args = list(mean = mean(returns), sd = sd(returns)),
                color = "#c0392b", linewidth = 1.2) +
  scale_y_continuous(breaks = scales::pretty_breaks(n = 8)) +
  scale_x_continuous(breaks = scales::pretty_breaks(n = 10)) +
  labs(title = "COALINDIA: Histogram of Log Returns with Normal Overlay",
       x = "Log Return", y = "Density") +
  theme_minimal(base_size = 12) +
  theme(
    panel.border     = element_rect(color = "black", fill = NA, linewidth = 0.7),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "grey85", linewidth = 0.3),
    plot.title       = element_text(face = "bold", size = 13)
  )

print(p3)
ggsave("COALINDIA_A4c_Histogram.png", p3, width = 8, height = 5, dpi = 250)
cat("All 3 plots saved.\n")

# subset analysis by pre/during/post covid periods
clean_df <- clean_df %>%
  mutate(Period = case_when(
    Date < as.Date("2020-03-01")  ~ "Pre-COVID (Jan 2015 – Feb 2020)",
    Date <= as.Date("2021-12-31") ~ "COVID (Mar 2020 – Dec 2021)",
    TRUE                          ~ "Post-COVID (Jan 2022 – Dec 2025)"
  ))

subperiod_stats <- clean_df %>%
  group_by(Period) %>%
  summarise(
    N              = n(),
    Mean           = round(mean(LogReturn), 6),
    Median         = round(median(LogReturn), 6),
    SD             = round(sd(LogReturn), 6),
    Skewness       = round(skewness(LogReturn), 6),
    ExcessKurtosis = round(kurtosis(LogReturn) - 3, 6),
    Min            = round(min(LogReturn), 6),
    Max            = round(max(LogReturn), 6),
    .groups = "drop"
  )

print(subperiod_stats)

worst_row <- clean_df[which.min(clean_df$LogReturn), ]
cat("\n--- A6: Largest Single-Day Price Drop ---\n")
cat("Date:", as.character(worst_row$Date), "\n")
cat("Log Return:", round(worst_row$LogReturn, 6), "\n")
cat("Price on that day: INR", round(worst_row$Price, 2), "\n")

# part b: time series modeling (arima)
returns <- clean_df$LogReturn

adf_result <- adf.test(returns)

cat("====== ADF Test Results ======\n")
cat("Test Statistic :", round(adf_result$statistic, 4), "\n")
cat("P-Value        :", round(adf_result$p.value, 4), "\n")
cat("Lags Used      :", adf_result$parameter, "\n")
cat("Conclusion     : ")
if (adf_result$p.value < 0.05) {
  cat("Reject H0 → Series is STATIONARY. No differencing needed.\n")
} else {
  cat("Fail to reject H0 → Series is NON-STATIONARY. Differencing required.\n")
}

# plot acf and pacf
png("COALINDIA_B2_ACF_PACF.png", width = 2400, height = 1200, res = 250)
par(mfrow = c(1, 2), mar = c(5, 4, 4, 2), bg = "white")

acf(returns,  lag.max = 20, main = "COALINDIA: ACF of Log Returns (Lag 0–20)",
    col = "#1a3c5e", lwd = 2, ci.col = "#c0392b")
pacf(returns, lag.max = 20, main = "COALINDIA: PACF of Log Returns (Lag 0–20)",
     col = "#1a3c5e", lwd = 2, ci.col = "#c0392b")

dev.off()

par(mfrow = c(1, 2), mar = c(5, 4, 4, 2), bg = "white")
acf(returns,  lag.max = 20, main = "COALINDIA: ACF of Log Returns (Lag 0–20)",
    col = "#1a3c5e", lwd = 2, ci.col = "#c0392b")
pacf(returns, lag.max = 20, main = "COALINDIA: PACF of Log Returns (Lag 0–20)",
     col = "#1a3c5e", lwd = 2, ci.col = "#c0392b")
par(mfrow = c(1, 1))

cat("ACF/PACF plot saved: COALINDIA_B2_ACF_PACF.png\n")

# test candidate arima models
m1 <- Arima(returns, order = c(0,0,0), include.mean = FALSE)
m2 <- Arima(returns, order = c(1,0,0), include.mean = TRUE)
m3 <- Arima(returns, order = c(0,0,1), include.mean = TRUE)
m4 <- Arima(returns, order = c(1,0,1), include.mean = TRUE)

auto_model <- auto.arima(returns, ic = "aic", stepwise = FALSE, approximation = FALSE)
cat("\nAuto ARIMA suggestion:\n")
print(auto_model)

model_names <- c("ARIMA(0,0,0)", "ARIMA(1,0,0)", "ARIMA(0,0,1)", "ARIMA(1,0,1)")
model_list  <- list(m1, m2, m3, m4)

comparison_table <- data.frame(
  Model  = model_names,
  AIC    = sapply(model_list, AIC),
  BIC    = sapply(model_list, BIC),
  LogLik = sapply(model_list, logLik),
  stringsAsFactors = FALSE
)
comparison_table <- comparison_table %>%
  mutate(across(c(AIC, BIC, LogLik), ~ round(., 3)))

cat("\n====== ARIMA Model Comparison Table ======\n")
print(comparison_table)

best_aic <- comparison_table$Model[which.min(comparison_table$AIC)]
best_bic <- comparison_table$Model[which.min(comparison_table$BIC)]
cat("\nBest by AIC:", best_aic, "\n")
cat("Best by BIC:", best_bic, "\n")

preferred_model  <- m1
secondbest_model <- m3
preferred_name   <- "ARIMA(0,0,0)"
secondbest_name  <- "ARIMA(0,0,1)"

# check residuals of the preferred model
cat("\n====== B4: Preferred Model Summary:", preferred_name, "======\n")
print(summary(preferred_model))

coef_vals <- coef(preferred_model)

if (length(coef_vals) > 0 && !is.null(names(coef_vals))) {
  coef_se   <- sqrt(diag(vcov(preferred_model)))
  coef_z    <- coef_vals / coef_se
  coef_pval <- 2 * (1 - pnorm(abs(coef_z)))
  
  coef_table <- data.frame(
    Coefficient = names(coef_vals),
    Estimate    = round(coef_vals, 6),
    Std_Error   = round(coef_se, 6),
    Z_Statistic = round(coef_z, 4),
    P_Value     = round(coef_pval, 4),
    Significant = ifelse(coef_pval < 0.05, "Yes", "No")
  )
  cat("\n--- Coefficient Table ---\n")
  print(coef_table)
} else {
  cat("ARIMA(0,0,0) with zero mean: no coefficients to report (by design).\n")
}

p_order   <- preferred_model$arma[1]
q_order   <- preferred_model$arma[2]
fitdf_val <- p_order + q_order

cat("\nLjung-Box fitdf used:", fitdf_val,
    "(AR order:", p_order, "+ MA order:", q_order, ")\n")

resid_preferred <- residuals(preferred_model)

lb_lags   <- c(5, 10, 20)
lb_results <- data.frame(
  Lag        = lb_lags,
  Statistic  = NA_real_,
  P_Value    = NA_real_,
  Conclusion = NA_character_,
  stringsAsFactors = FALSE
)

for (i in seq_along(lb_lags)) {
  lb <- Box.test(resid_preferred, lag = lb_lags[i],
                 type = "Ljung-Box", fitdf = fitdf_val)
  lb_results$Statistic[i]  <- round(lb$statistic, 4)
  lb_results$P_Value[i]    <- round(lb$p.value, 4)
  lb_results$Conclusion[i] <- ifelse(lb$p.value > 0.05,
                                     "No autocorrelation (Good)",
                                     "Autocorrelation detected")
}

cat("\n--- Ljung-Box Test on Residuals ---\n")
print(lb_results)

# 10-day ahead forecast
fc_preferred <- forecast(preferred_model, h = 10, level = 95)

last60    <- tail(clean_df, 60)
last_date <- max(clean_df$Date)

# filter out weekends and upcoming NSE holidays
nse_holidays <- as.Date(c("2026-01-01", "2026-01-26"))

all_future <- seq(last_date + 1, by = "day", length.out = 40)
fc_dates   <- head(
  all_future[!weekdays(all_future) %in% c("Saturday", "Sunday") &
               !all_future %in% nse_holidays],
  10
)

fc_df <- data.frame(
  Date    = fc_dates,
  Point   = as.numeric(fc_preferred$mean),
  Lower95 = as.numeric(fc_preferred$lower),
  Upper95 = as.numeric(fc_preferred$upper)
)

p_b5 <- ggplot() +
  geom_line(data = last60, aes(x = Date, y = LogReturn),
            color = "#1a3c5e", linewidth = 0.7) +
  geom_ribbon(data = fc_df, aes(x = Date, ymin = Lower95, ymax = Upper95),
              fill = "#2980b9", alpha = 0.25) +
  geom_line(data = fc_df, aes(x = Date, y = Point),
            color = "#c0392b", linewidth = 1, linetype = "dashed") +
  geom_point(data = fc_df, aes(x = Date, y = Point),
             color = "#c0392b", size = 2.5) +
  geom_vline(xintercept = last_date,
             linetype = "dotted", color = "grey40", linewidth = 0.7) +
  scale_x_date(date_breaks = "1 week", date_labels = "%d-%b-%Y") +
  scale_y_continuous(breaks = pretty_breaks(n = 8)) +
  labs(
    title    = "COALINDIA: ARIMA(0,0,0) — 10-Day Forecast with 95% CI",
    subtitle = "Blue band = 95% CI | Red dashed = Point forecast | Navy = Actual (last 60 days)",
    x = "Date", y = "Log Return"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.border       = element_rect(color = "black", fill = NA, linewidth = 0.7),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_line(color = "grey85", linewidth = 0.3),
    panel.grid.major.y = element_line(color = "grey80", linewidth = 0.3),
    axis.text.x        = element_text(angle = 45, hjust = 1),
    plot.title         = element_text(face = "bold", size = 13),
    plot.subtitle      = element_text(size = 10, color = "grey40")
  )

print(p_b5)
ggsave("COALINDIA_B5_Forecast_Preferred.png", p_b5, width = 10, height = 5, dpi = 250)

cat("\n--- 10-Day Point Forecast: ARIMA(0,0,0) ---\n")
fc_table_preferred <- data.frame(
  Day      = 1:10,
  Date     = fc_dates,
  Forecast = round(as.numeric(fc_preferred$mean), 6),
  Lower95  = round(as.numeric(fc_preferred$lower), 6),
  Upper95  = round(as.numeric(fc_preferred$upper), 6),
  CI_Width = round(as.numeric(fc_preferred$upper) - as.numeric(fc_preferred$lower), 6)
)
print(fc_table_preferred)

# compare forecast with the second-best model
fc_secondbest <- forecast(secondbest_model, h = 10, level = 95)

comparison_forecast <- data.frame(
  Day           = 1:10,
  Date          = fc_dates,
  Preferred_FC  = round(as.numeric(fc_preferred$mean), 6),
  SecondBest_FC = round(as.numeric(fc_secondbest$mean), 6),
  Difference    = round(as.numeric(fc_preferred$mean) - as.numeric(fc_secondbest$mean), 6),
  Pref_CI_Width = round(as.numeric(fc_preferred$upper) - as.numeric(fc_preferred$lower), 6),
  SB_CI_Width   = round(as.numeric(fc_secondbest$upper) - as.numeric(fc_secondbest$lower), 6)
)

cat("\n====== B6: Forecast Comparison — ARIMA(0,0,0) vs", secondbest_name, "======\n")
print(comparison_forecast)

fc_sb_df <- data.frame(
  Date    = fc_dates,
  Point   = as.numeric(fc_secondbest$mean),
  Lower95 = as.numeric(fc_secondbest$lower),
  Upper95 = as.numeric(fc_secondbest$upper)
)

p_b6 <- ggplot() +
  geom_line(data = last60, aes(x = Date, y = LogReturn),
            color = "#1a3c5e", linewidth = 0.7) +
  geom_ribbon(data = fc_df,
              aes(x = Date, ymin = Lower95, ymax = Upper95),
              fill = "#c0392b", alpha = 0.12) +
  geom_line(data = fc_df,
            aes(x = Date, y = Point, color = "ARIMA(0,0,0) [Preferred]"),
            linewidth = 1.1, linetype = "dashed") +
  geom_ribbon(data = fc_sb_df,
              aes(x = Date, ymin = Lower95, ymax = Upper95),
              fill = "#27ae60", alpha = 0.12) +
  geom_line(data = fc_sb_df,
            aes(x = Date, y = Point, color = paste0(secondbest_name, " [Runner-up]")),
            linewidth = 1.1, linetype = "dotdash") +
  geom_vline(xintercept = last_date,
             linetype = "dotted", color = "grey40", linewidth = 0.7) +
  scale_color_manual(values = c("#c0392b", "#27ae60"), name = "Model") +
  scale_x_date(date_breaks = "1 week", date_labels = "%d-%b-%Y") +
  scale_y_continuous(breaks = pretty_breaks(n = 8)) +
  labs(
    title    = "COALINDIA: 10-Day Forecast Comparison (B6)",
    subtitle = "Shaded bands = 95% CI for each model",
    x = "Date", y = "Log Return"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.border       = element_rect(color = "black", fill = NA, linewidth = 0.7),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_line(color = "grey85", linewidth = 0.3),
    panel.grid.major.y = element_line(color = "grey80", linewidth = 0.3),
    axis.text.x        = element_text(angle = 45, hjust = 1),
    plot.title         = element_text(face = "bold", size = 13),
    plot.subtitle      = element_text(size = 10, color = "grey40"),
    legend.position    = "bottom"
  )

print(p_b6)
ggsave("COALINDIA_B6_Forecast_Comparison.png", p_b6, width = 10, height = 5, dpi = 250)

# part c: volatility modeling
arch_lm_5  <- FinTS::ArchTest(returns, lags = 5)
arch_lm_10 <- FinTS::ArchTest(returns, lags = 10)

cat("====== C1: ARCH-LM Test Results ======\n")
cat("\n--- Lag = 5 ---\n")
cat("Chi-squared Statistic :", round(arch_lm_5$statistic, 4), "\n")
cat("Degrees of Freedom    :", arch_lm_5$parameter, "\n")
cat("P-Value               :", round(arch_lm_5$p.value, 6), "\n")

cat("\n--- Lag = 10 ---\n")
cat("Chi-squared Statistic :", round(arch_lm_10$statistic, 4), "\n")
cat("Degrees of Freedom    :", arch_lm_10$parameter, "\n")
cat("P-Value               :", round(arch_lm_10$p.value, 6), "\n")

arch_conclusion <- if (arch_lm_5$p.value < 0.05 | arch_lm_10$p.value < 0.05) {
  "Reject H0 → Significant ARCH effects detected. GARCH modelling is warranted."
} else {
  "Fail to reject H0 → No significant ARCH effects."
}
cat("\nConclusion:", arch_conclusion, "\n")

# define and fit garch(1,1) base model
spec_garch11 <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model     = list(armaOrder = c(0, 0), include.mean = FALSE),
  distribution.model = "norm"
)

fit_garch11 <- ugarchfit(spec = spec_garch11, data = returns, solver = "hybrid")

cat("\n====== C2: GARCH(1,1) Summary ======\n")
show(fit_garch11)

coef_g11   <- coef(fit_garch11)
se_g11     <- sqrt(diag(vcov(fit_garch11)))
z_g11      <- coef_g11 / se_g11
pval_g11   <- 2 * (1 - pnorm(abs(z_g11)))

coef_table_g11 <- data.frame(
  Parameter   = names(coef_g11),
  Estimate    = round(coef_g11, 6),
  Std_Error   = round(se_g11, 6),
  Z_Statistic = round(z_g11, 4),
  P_Value     = round(pval_g11, 4),
  Significant = ifelse(pval_g11 < 0.05, "Yes", "No"),
  stringsAsFactors = FALSE
)

cat("\n--- GARCH(1,1) Coefficient Table ---\n")
print(coef_table_g11)

alpha_g11       <- coef_g11["alpha1"]
beta_g11        <- coef_g11["beta1"]
persistence_g11 <- alpha_g11 + beta_g11

cat("\n--- Persistence Measure ---\n")
cat("alpha (ARCH)     :", round(alpha_g11, 6), "\n")
cat("beta  (GARCH)    :", round(beta_g11, 6), "\n")
cat("alpha + beta     :", round(persistence_g11, 6), "\n")
cat("Interpretation   : A persistence of", round(persistence_g11, 4),
    "means volatility shocks decay very slowly,",
    "implying high volatility clustering for COALINDIA.\n")

# test alternative garch specifications
spec_gjr <- ugarchspec(
  variance.model = list(model = "gjrGARCH", garchOrder = c(1, 1)),
  mean.model     = list(armaOrder = c(0, 0), include.mean = FALSE),
  distribution.model = "norm"
)
fit_gjr <- ugarchfit(spec = spec_gjr, data = returns, solver = "hybrid")

cat("\n====== C3a: GJR-GARCH(1,1) Summary ======\n")
show(fit_gjr)

coef_gjr  <- coef(fit_gjr)
se_gjr    <- sqrt(diag(vcov(fit_gjr)))
z_gjr     <- coef_gjr / se_gjr
pval_gjr  <- 2 * (1 - pnorm(abs(z_gjr)))

coef_table_gjr <- data.frame(
  Parameter   = names(coef_gjr),
  Estimate    = round(coef_gjr, 6),
  Std_Error   = round(se_gjr, 6),
  Z_Statistic = round(z_gjr, 4),
  P_Value     = round(pval_gjr, 4),
  Significant = ifelse(pval_gjr < 0.05, "Yes", "No"),
  stringsAsFactors = FALSE
)
cat("\n--- GJR-GARCH(1,1) Coefficient Table ---\n")
print(coef_table_gjr)

gamma_gjr <- coef_gjr["gamma1"]
cat("\nAsymmetry (gamma1):", round(gamma_gjr, 6),
    "\nInterpretation: No significant leverage effect observed for COALINDIA.",
    "\nThe p-value (0.2164) indicates that volatility responds symmetrically to both",
    "\npositive and negative shocks of equal magnitude.\n")

spec_egarch <- ugarchspec(
  variance.model = list(model = "eGARCH", garchOrder = c(1, 1)),
  mean.model     = list(armaOrder = c(0, 0), include.mean = FALSE),
  distribution.model = "norm"
)
fit_egarch <- ugarchfit(spec = spec_egarch, data = returns, solver = "hybrid")

cat("\n====== C3b: EGARCH(1,1) Summary ======\n")
show(fit_egarch)

coef_eg   <- coef(fit_egarch)
se_eg     <- sqrt(diag(vcov(fit_egarch)))
z_eg      <- coef_eg / se_eg
pval_eg   <- 2 * (1 - pnorm(abs(z_eg)))

coef_table_eg <- data.frame(
  Parameter   = names(coef_eg),
  Estimate    = round(coef_eg, 6),
  Std_Error   = round(se_eg, 6),
  Z_Statistic = round(z_eg, 4),
  P_Value     = round(pval_eg, 4),
  Significant = ifelse(pval_eg < 0.05, "Yes", "No"),
  stringsAsFactors = FALSE
)
cat("\n--- EGARCH(1,1) Coefficient Table ---\n")
print(coef_table_eg)

spec_garch11_t <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model     = list(armaOrder = c(0, 0), include.mean = FALSE),
  distribution.model = "std"
)
fit_garch11_t <- ugarchfit(spec = spec_garch11_t, data = returns, solver = "hybrid")

cat("\n====== C3c: GARCH(1,1)-Student-t Summary ======\n")
show(fit_garch11_t)

coef_t    <- coef(fit_garch11_t)
se_t      <- sqrt(diag(vcov(fit_garch11_t)))
z_t       <- coef_t / se_t
pval_t    <- 2 * (1 - pnorm(abs(z_t)))

coef_table_t <- data.frame(
  Parameter   = names(coef_t),
  Estimate    = round(coef_t, 6),
  Std_Error   = round(se_t, 6),
  Z_Statistic = round(z_t, 4),
  P_Value     = round(pval_t, 4),
  Significant = ifelse(pval_t < 0.05, "Yes", "No"),
  stringsAsFactors = FALSE
)
cat("\n--- GARCH(1,1)-t Coefficient Table ---\n")
print(coef_table_t)

# compare garch models and select best fit
extract_ic <- function(fit, model_name) {
  ic  <- infocriteria(fit)
  llh <- likelihood(fit)
  data.frame(
    Model      = model_name,
    AIC        = round(ic["Akaike",  ], 6),
    BIC        = round(ic["Bayes",   ], 6),
    LogLik     = round(llh, 3),
    stringsAsFactors = FALSE
  )
}

c4_table <- rbind(
  extract_ic(fit_garch11,   "GARCH(1,1)-Normal"),
  extract_ic(fit_gjr,       "GJR-GARCH(1,1)-Normal"),
  extract_ic(fit_egarch,    "EGARCH(1,1)-Normal"),
  extract_ic(fit_garch11_t, "GARCH(1,1)-Student-t")
)

cat("\n====== C4: GARCH Model Comparison Table ======\n")
print(c4_table)

best_c4_aic <- c4_table$Model[which.min(c4_table$AIC)]
best_c4_bic <- c4_table$Model[which.min(c4_table$BIC)]
cat("\nPreferred by AIC:", best_c4_aic, "\n")
cat("Preferred by BIC:", best_c4_bic, "\n")

preferred_garch_name <- best_c4_aic

preferred_garch_fit <- switch(preferred_garch_name,
                              "GARCH(1,1)-Normal"       = fit_garch11,
                              "GJR-GARCH(1,1)-Normal"   = fit_gjr,
                              "EGARCH(1,1)-Normal"      = fit_egarch,
                              "GARCH(1,1)-Student-t"    = fit_garch11_t,
                              fit_garch11_t
)

cat("\nPreferred model selected for C5–C7:", preferred_garch_name, "\n")

# visualize conditional volatility
cond_vol <- as.numeric(sigma(preferred_garch_fit))

vol_df <- data.frame(
  Date    = clean_df$Date,
  CondVol = cond_vol
)

cluster_labels <- data.frame(
  Date  = as.Date(c("2020-03-23", "2022-06-16", "2024-06-04")),
  Label = c(
    "COVID Crash\n(Mar 2020)",
    "Global Rate Hikes\n(Jun 2022)",
    "Election Volatility\n(Jun 2024)"
  ),
  y = c(
    max(cond_vol) * 0.95,
    max(cond_vol) * 0.70,
    max(cond_vol) * 0.80
  )
)

p_c5 <- ggplot(vol_df, aes(x = Date, y = CondVol)) +
  geom_line(color = "#1a3c5e", linewidth = 0.5, alpha = 0.85) +
  geom_label(
    data = cluster_labels,
    aes(x = Date, y = y, label = Label),
    color = "#c0392b", fill = "white",
    size = 3, fontface = "bold",
    label.size = 0.4
  ) +
  geom_vline(
    data = cluster_labels,
    aes(xintercept = Date),
    linetype = "dashed", color = "#c0392b", linewidth = 0.5, alpha = 0.7
  ) +
  scale_x_date(date_breaks = "6 months", date_labels = "%b-%Y") +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 0.1),
    breaks = scales::pretty_breaks(n = 8)
  ) +
  labs(
    title    = paste0("COALINDIA: Conditional Volatility — ", preferred_garch_name),
    subtitle = "Three major volatility clusters identified and labelled",
    x = "Date", y = "Conditional Volatility (Daily SD)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.border       = element_rect(color = "black", fill = NA, linewidth = 0.7),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_line(color = "grey85", linewidth = 0.3),
    panel.grid.major.y = element_line(color = "grey80", linewidth = 0.3),
    axis.text.x        = element_text(angle = 45, hjust = 1),
    plot.title         = element_text(face = "bold", size = 13),
    plot.subtitle      = element_text(size = 10, color = "grey40")
  )

print(p_c5)
ggsave("COALINDIA_C5_CondVol.png", p_c5, width = 11, height = 5, dpi = 250)
cat("Plot saved: COALINDIA_C5_CondVol.png\n")

# 30-day rolling out-of-sample volatility forecast
n_total    <- length(returns)
n_oos      <- 30
train_end  <- n_total - n_oos

preferred_garch_spec <- switch(preferred_garch_name,
                               "GARCH(1,1)-Normal"       = spec_garch11,
                               "GJR-GARCH(1,1)-Normal"   = spec_gjr,
                               "EGARCH(1,1)-Normal"      = spec_egarch,
                               "GARCH(1,1)-Student-t"    = spec_garch11_t,
                               spec_garch11_t
)

cat("\nRunning 30-step expanding-window forecast (this may take ~30 seconds)...\n")

fc_vol   <- numeric(n_oos)
fc_dates_c6 <- clean_df$Date[(train_end + 1):n_total]

for (i in seq_len(n_oos)) {
  train_data <- returns[1:(train_end + i - 1)]
  fit_roll   <- tryCatch(
    ugarchfit(spec = preferred_garch_spec, data = train_data,
              solver = "hybrid", out.sample = 0),
    error = function(e) NULL
  )
  if (is.null(fit_roll)) {
    fc_vol[i] <- NA
  } else {
    fc_obj    <- ugarchforecast(fit_roll, n.ahead = 1)
    fc_vol[i] <- as.numeric(sigma(fc_obj))
  }
  if (i %% 10 == 0) cat("  Step", i, "of", n_oos, "complete.\n")
}

cat("Expanding-window forecast complete.\n")

realised_abs <- abs(returns[(train_end + 1):n_total])

roll_fc_df <- data.frame(
  Date          = fc_dates_c6,
  Forecast_Vol  = fc_vol,
  Realised_Abs  = realised_abs
)

garch_sigma_daily      <- tail(fc_vol[!is.na(fc_vol)], 1)
garch_sigma_annualised <- garch_sigma_daily * sqrt(252)

cat("\n--- C6 GARCH Volatility Estimates (for Part E) ---\n")
cat("Last 1-step-ahead daily sigma   :", round(garch_sigma_daily, 6), "\n")
cat("Annualised sigma (×√252)        :", round(garch_sigma_annualised, 6), "\n")
cat(">> USE THIS IN PART E as σ      :", round(garch_sigma_annualised, 6), "\n")

p_c6 <- ggplot(roll_fc_df, aes(x = Date)) +
  geom_line(aes(y = Realised_Abs, color = "Realised |Return|"),
            linewidth = 0.6, alpha = 0.8) +
  geom_line(aes(y = Forecast_Vol, color = "GARCH Forecast σ"),
            linewidth = 0.9, linetype = "dashed") +
  scale_color_manual(
    values = c("Realised |Return|" = "#1a3c5e",
               "GARCH Forecast σ"  = "#c0392b"),
    name = NULL
  ) +
  scale_x_date(date_breaks = "1 week", date_labels = "%d-%b") +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 0.1),
    breaks = scales::pretty_breaks(n = 8)
  ) +
  labs(
    title    = paste0("COALINDIA: 30-Day Rolling OOS Volatility Forecast — ", preferred_garch_name),
    subtitle = "Expanding window re-estimation | Red dashed = 1-step-ahead σ | Navy = Realised |return|",
    x = "Date", y = "Volatility / |Return|"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.border       = element_rect(color = "black", fill = NA, linewidth = 0.7),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_line(color = "grey85", linewidth = 0.3),
    panel.grid.major.y = element_line(color = "grey80", linewidth = 0.3),
    axis.text.x        = element_text(angle = 45, hjust = 1),
    plot.title         = element_text(face = "bold", size = 13),
    plot.subtitle      = element_text(size = 10, color = "grey40"),
    legend.position    = "bottom"
  )

print(p_c6)
ggsave("COALINDIA_C6_RollingForecast.png", p_c6, width = 10, height = 5, dpi = 250)
cat("Plot saved: COALINDIA_C6_RollingForecast.png\n")

top3_idx <- order(cond_vol, decreasing = TRUE)[1:3]

top3_df <- data.frame(
  Rank        = 1:3,
  Date        = clean_df$Date[top3_idx],
  CondVol     = round(cond_vol[top3_idx], 6),
  CondVol_pct = paste0(round(cond_vol[top3_idx] * 100, 4), "%"),
  LogReturn   = round(clean_df$LogReturn[top3_idx], 6)
)

cat("\n====== C7: Top 3 Conditional Volatility Observations ======\n")
print(top3_df)

cat("\nNote: Link each date above to a specific COALINDIA or market event in your PDF report.\n")
cat("Example context pointers:\n")
cat("  - If 2020-03-xx appears: COVID-19 pandemic lockdown announcement by Indian govt.\n")
cat("  - If 2024-06-04 appears: Indian general election results (BJP lost majority).\n")
cat("  - If 2022-xx-xx appears: Russia-Ukraine war / global commodity shock affecting coal prices.\n")

cat("\n====== PART C CROSS-REFERENCE SUMMARY ======\n")
cat("Preferred GARCH model         :", preferred_garch_name, "\n")
cat("Persistence (alpha+beta)      :", round(persistence_g11, 6),
    "[from GARCH(1,1)-Normal baseline]\n")
cat("GARCH daily sigma (C6 OOS)    :", round(garch_sigma_daily, 6), "\n")
cat("GARCH annualised sigma (→E1)  :", round(garch_sigma_annualised, 6), "\n")
cat("Top volatility dates          :", paste(top3_df$Date, collapse = ", "), "\n")
cat("C6 forecast saved in: roll_fc_df (keep this object for Part E)\n")

# part d: compute value at risk (var) and expected shortfall (es)
mu_full    <- mean(returns)
sigma_full <- sd(returns)

var_param_95 <- -(mu_full + qnorm(0.05) * sigma_full)
var_param_99 <- -(mu_full + qnorm(0.01) * sigma_full)

cat("====== D1a: Parametric VaR (Full-Sample Normal) ======\n")
cat("Full-sample Mean (daily)  :", round(mu_full, 6), "\n")
cat("Full-sample Std Dev       :", round(sigma_full, 6), "\n")
cat("VaR 95% (log return loss) :", round(var_param_95, 6),
    " |", round(var_param_95 * 100, 4), "%\n")
cat("VaR 99% (log return loss) :", round(var_param_99, 6),
    " |", round(var_param_99 * 100, 4), "%\n")

n_full    <- length(returns)
hs_window <- returns[(n_full - 251):n_full]

var_hs_95 <- -quantile(hs_window, probs = 0.05, names = FALSE)
var_hs_99 <- -quantile(hs_window, probs = 0.01, names = FALSE)

cat("\n====== D1b: Historical Simulation VaR (Last 252-day Window) ======\n")
cat("Window           : last 252 trading days\n")
cat("VaR 95%          :", round(var_hs_95, 6), " |", round(var_hs_95 * 100, 4), "%\n")
cat("VaR 99%          :", round(var_hs_99, 6), " |", round(var_hs_99 * 100, 4), "%\n")

last_sigma_insample <- tail(as.numeric(sigma(preferred_garch_fit)), 1)
var_garch_95 <- -qnorm(0.05) * last_sigma_insample
var_garch_99 <- -qnorm(0.01) * last_sigma_insample

cat("\n--- GARCH-Parametric VaR (computed for use in D5 as third method) ---\n")
cat("Preferred GARCH model      :", preferred_garch_name, "\n")
cat("Last in-sample sigma       :", round(last_sigma_insample, 6), "\n")
cat("VaR 95%                    :", round(var_garch_95, 6), " |", round(var_garch_95 * 100, 4), "%\n")
cat("VaR 99%                    :", round(var_garch_99, 6), " |", round(var_garch_99 * 100, 4), "%\n")

d2_table <- data.frame(
  Method = c(
    "Parametric (Normal)",   "Parametric (Normal)",
    "Historical Simulation", "Historical Simulation"
  ),
  Confidence    = rep(c("95%", "99%"), 2),
  VaR_LogReturn = round(c(var_param_95, var_param_99,
                          var_hs_95,    var_hs_99), 6),
  VaR_Percent   = paste0(round(c(var_param_95, var_param_99,
                                 var_hs_95,    var_hs_99) * 100, 4), "%"),
  Key_Assumption = c(
    "Returns i.i.d. Normal, constant mean and variance over time",
    "Returns i.i.d. Normal, constant mean and variance over time",
    "Past 252 trading days are representative of the future loss distribution",
    "Past 252 trading days are representative of the future loss distribution"
  ),
  stringsAsFactors = FALSE
)

cat("\n====== D2: VaR Comparison Table (2 methods × 2 confidence levels) ======\n")
print(d2_table)

es_threshold_95 <- quantile(hs_window, probs = 0.05, names = FALSE)
es_threshold_99 <- quantile(hs_window, probs = 0.01, names = FALSE)

es_hs_95 <- -mean(hs_window[hs_window <= es_threshold_95])
es_hs_99 <- -mean(hs_window[hs_window <= es_threshold_99])

cat("\n====== D3: Expected Shortfall (CVaR) — Historical Simulation ======\n")
cat("ES (CVaR) 95%  :", round(es_hs_95, 6), " |", round(es_hs_95 * 100, 4), "%\n")
cat("ES (CVaR) 99%  :", round(es_hs_99, 6), " |", round(es_hs_99 * 100, 4), "%\n")

cat("\n--- VaR vs ES Comparison ---\n")
d3_table <- data.frame(
  Confidence        = c("95%", "99%"),
  VaR_HS            = round(c(var_hs_95, var_hs_99), 6),
  ES_HS             = round(c(es_hs_95,  es_hs_99),  6),
  ES_exceeds_VaR_by = round(c(es_hs_95 - var_hs_95, es_hs_99 - var_hs_99), 6),
  stringsAsFactors  = FALSE
)
print(d3_table)
cat("\nNote: ES is always >= VaR; the excess reveals the average severity of")
cat("\ntail losses beyond the VaR threshold for COALINDIA specifically.\n")

# perform var backtesting on the 99% historical simulation
cat("\nRunning full-sample backtest (rolling 252-day HS VaR at 99%)...\n")

backtest_start  <- 253
n_bt            <- length(returns)
bt_dates        <- clean_df$Date[backtest_start:n_bt]
bt_returns      <- returns[backtest_start:n_bt]
rolling_var99   <- numeric(n_bt - backtest_start + 1)

for (t in backtest_start:n_bt) {
  window_bt                             <- returns[(t - 252):(t - 1)]
  rolling_var99[t - backtest_start + 1] <- -quantile(window_bt, 0.01, names = FALSE)
}

violations        <- bt_returns < -rolling_var99
violation_dates   <- bt_dates[violations]
violation_returns <- bt_returns[violations]
violation_vars    <- rolling_var99[violations]

n_violations    <- sum(violations)
n_backtest_days <- length(bt_returns)
violation_rate  <- n_violations / n_backtest_days
expected_viols  <- round(n_backtest_days * 0.01, 1)

cat("====== D4: Backtest Results — 99% Historical Simulation VaR ======\n")
cat("Backtest period       :", as.character(min(bt_dates)),
    "to", as.character(max(bt_dates)), "\n")
cat("Total obs (days)      :", n_backtest_days, "\n")
cat("Expected violations   :", expected_viols, "(at 1% rate)\n")
cat("Actual violations     :", n_violations, "\n")
cat("Violation rate        :", round(violation_rate * 100, 4), "%\n")
cat("Kupiec ratio (actual/expected):", round(n_violations / expected_viols, 3), "\n")

bt_violations_df <- data.frame(
  Date            = violation_dates,
  Actual_Return   = round(violation_returns, 6),
  VaR_99_HS       = round(violation_vars, 6),
  Excess_Over_VaR = round(abs(violation_returns) - violation_vars, 6)
)
cat("\n--- All VaR Violation Dates (D4) ---\n")
print(bt_violations_df)

bt_df <- data.frame(
  Date      = bt_dates,
  Return    = bt_returns,
  NegVaR99  = -rolling_var99,
  Violation = violations
)

p_d4 <- ggplot(bt_df, aes(x = Date, y = Return)) +
  geom_line(color = "#1a3c5e", linewidth = 0.3, alpha = 0.7) +
  geom_line(aes(y = NegVaR99),
            color = "#c0392b", linewidth = 0.7, linetype = "dashed") +
  geom_point(data = bt_df[bt_df$Violation, ],
             aes(x = Date, y = Return),
             color = "#e74c3c", size = 2.5, shape = 21,
             fill = "#e74c3c", alpha = 0.9) +
  scale_x_date(date_breaks = "6 months", date_labels = "%b-%Y") +
  scale_y_continuous(breaks = scales::pretty_breaks(n = 10)) +
  labs(
    title    = "COALINDIA: Backtest — 99% Historical Simulation VaR (Full Sample)",
    subtitle = paste0("Red dashed = −VaR(99%) | Red dots = violations (n = ",
                      n_violations, ") | Violation rate = ",
                      round(violation_rate * 100, 4), "%"),
    x = "Date", y = "Log Return"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.border       = element_rect(color = "black", fill = NA, linewidth = 0.7),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_line(color = "grey85", linewidth = 0.3),
    panel.grid.major.y = element_line(color = "grey80", linewidth = 0.3),
    axis.text.x        = element_text(angle = 45, hjust = 1),
    plot.title         = element_text(face = "bold", size = 13),
    plot.subtitle      = element_text(size = 10, color = "grey40")
  )

print(p_d4)
ggsave("COALINDIA_D4_Backtest.png", p_d4, width = 11, height = 5, dpi = 250)
cat("Plot saved: COALINDIA_D4_Backtest.png\n")

postcovid_df <- clean_df %>% filter(Date >= as.Date("2022-01-01"))
ret_pc       <- postcovid_df$LogReturn
n_pc         <- length(ret_pc)

cat("\n====== D5: Post-COVID Sub-Period (Jan 2022 – Dec 2025) ======\n")
cat("Post-COVID observations:", n_pc, "\n")

mu_pc           <- mean(ret_pc)
sigma_pc        <- sd(ret_pc)
var_param_99_pc <- -(mu_pc + qnorm(0.01) * sigma_pc)
cat("Post-COVID Mean  :", round(mu_pc, 6), "\n")
cat("Post-COVID SD    :", round(sigma_pc, 6), "\n")

if (n_pc >= 252) {
  hs_window_pc <- ret_pc[(n_pc - 251):n_pc]
  cat("HS window        : last 252 days of post-COVID period\n")
} else {
  hs_window_pc <- ret_pc
  cat("Note: post-COVID window <252 days; using all", n_pc, "observations.\n")
}
var_hs_99_pc <- -quantile(hs_window_pc, probs = 0.01, names = FALSE)

cat("Re-fitting", preferred_garch_name, "on post-COVID returns...\n")
fit_garch_pc <- tryCatch(
  ugarchfit(spec = preferred_garch_spec, data = ret_pc, solver = "hybrid"),
  error = function(e) { cat("Warning: GARCH re-fit on post-COVID data failed.\n"); NULL }
)

if (!is.null(fit_garch_pc)) {
  last_sigma_pc   <- tail(as.numeric(sigma(fit_garch_pc)), 1)
  var_garch_99_pc <- -qnorm(0.01) * last_sigma_pc
  cat("Post-COVID GARCH last sigma:", round(last_sigma_pc, 6), "\n")
} else {
  last_sigma_pc   <- NA
  var_garch_99_pc <- NA
}

d5_table <- data.frame(
  Method = c("Parametric (Normal)", "Historical Simulation", "GARCH-Parametric"),
  FullSample_VaR99 = round(c(var_param_99, var_hs_99, var_garch_99), 6),
  PostCOVID_VaR99  = round(c(var_param_99_pc, var_hs_99_pc, var_garch_99_pc), 6),
  Difference       = round(c(
    var_param_99_pc - var_param_99,
    var_hs_99_pc    - var_hs_99,
    var_garch_99_pc - var_garch_99
  ), 6),
  Direction = c(
    ifelse(var_param_99_pc > var_param_99, "Higher in post-COVID", "Lower in post-COVID"),
    ifelse(var_hs_99_pc    > var_hs_99,   "Higher in post-COVID", "Lower in post-COVID"),
    ifelse(!is.na(var_garch_99_pc) && var_garch_99_pc > var_garch_99,
           "Higher in post-COVID", "Lower in post-COVID")
  ),
  stringsAsFactors = FALSE
)

cat("\n--- D5: Post-COVID vs Full-Sample VaR(99%) — Three-Method Comparison ---\n")
print(d5_table)

largest_viol_idx <- which.min(violation_returns)

d6_row <- data.frame(
  Date              = violation_dates[largest_viol_idx],
  Actual_Return     = round(violation_returns[largest_viol_idx], 6),
  Actual_Return_Pct = paste0(round(violation_returns[largest_viol_idx] * 100, 4), "%"),
  VaR_99_HS         = round(violation_vars[largest_viol_idx], 6),
  VaR_99_HS_Pct     = paste0(round(violation_vars[largest_viol_idx] * 100, 4), "%"),
  Excess_Over_VaR   = round(abs(violation_returns[largest_viol_idx]) -
                              violation_vars[largest_viol_idx], 6)
)

cat("\n====== D6: Largest Single VaR Violation ======\n")
print(d6_row)
cat("\nActual loss of", round(abs(violation_returns[largest_viol_idx]) * 100, 4),
    "% breached the VaR threshold of",
    round(violation_vars[largest_viol_idx] * 100, 4), "%\n")
cat("Excess beyond VaR:",
    round((abs(violation_returns[largest_viol_idx]) -
             violation_vars[largest_viol_idx]) * 100, 4), "%\n")

cat("\n====== PART D CROSS-REFERENCE SUMMARY ======\n")
cat("VaR Param  95%  :", round(var_param_95 * 100, 4), "%\n")
cat("VaR Param  99%  :", round(var_param_99 * 100, 4), "%\n")
cat("VaR HS     95%  :", round(var_hs_95    * 100, 4), "%\n")
cat("VaR HS     99%  :", round(var_hs_99    * 100, 4), "%\n")
cat("VaR GARCH  95%  :", round(var_garch_95 * 100, 4), "%\n")
cat("VaR GARCH  99%  :", round(var_garch_99 * 100, 4), "%\n")
cat("ES HS      95%  :", round(es_hs_95     * 100, 4), "%\n")
cat("ES HS      99%  :", round(es_hs_99     * 100, 4), "%\n")
cat("Backtest violations (99% HS):", n_violations,
    "| Rate:", round(violation_rate * 100, 4), "%\n")
cat("Largest violation date      :", as.character(d6_row$Date), "\n")

# part e: options pricing using black-scholes
S       <- tail(clean_df$Price, 1)
K       <- S
T_years <- 30 / 252
r_annual <- 0.0529
sigma_garch <- garch_sigma_annualised

cat("====== E1: Black-Scholes Input Parameters ======\n")
cat("S  (Last closing price, INR) :", round(S, 4), "\n")
cat("K  (Strike = ATM = S, INR)  :", round(K, 4), "\n")
cat("T  (30 days / 252, years)   :", round(T_years, 6), "\n")
cat("r  (91-day T-bill, annual)  :", r_annual * 100, "%\n")
cat("σ  (GARCH OOS, annualised)  :", round(sigma_garch, 6),
    "=", round(sigma_garch * 100, 4), "%\n")
cat("Source for r: RBI / CCIL 91-day T-bill yield, 31 Dec 2025\n")

# calculate option prices and check put-call parity
d1_bs <- (log(S / K) + (r_annual + 0.5 * sigma_garch^2) * T_years) /
  (sigma_garch * sqrt(T_years))
d2_bs <- d1_bs - sigma_garch * sqrt(T_years)

cat("\n--- Intermediate BS Values ---\n")
cat("d1              :", round(d1_bs, 6), "\n")
cat("d2              :", round(d2_bs, 6), "\n")
cat("N(d1)           :", round(pnorm(d1_bs), 6), "\n")
cat("N(d2)           :", round(pnorm(d2_bs), 6), "\n")
cat("N(-d1)          :", round(pnorm(-d1_bs), 6), "\n")
cat("N(-d2)          :", round(pnorm(-d2_bs), 6), "\n")
cat("K·exp(-rT)      :", round(K * exp(-r_annual * T_years), 4), "\n")

call_price <- S * pnorm(d1_bs) - K * exp(-r_annual * T_years) * pnorm(d2_bs)
put_price  <- K * exp(-r_annual * T_years) * pnorm(-d2_bs) - S * pnorm(-d1_bs)

cat("\n====== E2: Black-Scholes Prices ======\n")
cat("European Call Price (INR) :", round(call_price, 4), "\n")
cat("European Put  Price (INR) :", round(put_price,  4), "\n")

lhs_parity  <- call_price - put_price
rhs_parity  <- S - K * exp(-r_annual * T_years)
parity_diff <- abs(lhs_parity - rhs_parity)

cat("\n--- Put-Call Parity Verification ---\n")
cat("Parity condition   : C - P = S - K·exp(-rT)\n")
cat("LHS  (C - P)       :", round(lhs_parity, 6), "\n")
cat("RHS  (S - Ke^-rT)  :", round(rhs_parity, 6), "\n")
cat("Absolute difference:", round(parity_diff, 10), "\n")
cat("Parity holds       :",
    ifelse(parity_diff < 1e-6, "YES — numerically exact (< 1e-6)", "FAIL — check inputs"), "\n")

# calculate option greeks
phi_d1 <- dnorm(d1_bs)

delta_call <- pnorm(d1_bs)
delta_put  <- pnorm(d1_bs) - 1

gamma_bs <- phi_d1 / (S * sigma_garch * sqrt(T_years))

theta_call_annual <- -S * phi_d1 * sigma_garch / (2 * sqrt(T_years)) -
  r_annual * K * exp(-r_annual * T_years) * pnorm(d2_bs)
theta_put_annual  <- -S * phi_d1 * sigma_garch / (2 * sqrt(T_years)) +
  r_annual * K * exp(-r_annual * T_years) * pnorm(-d2_bs)

theta_call_day <- theta_call_annual / 365
theta_put_day  <- theta_put_annual  / 365

vega_1pct <- S * phi_d1 * sqrt(T_years) / 100

rho_call_1pct <-  K * T_years * exp(-r_annual * T_years) * pnorm(d2_bs)  / 100
rho_put_1pct  <- -K * T_years * exp(-r_annual * T_years) * pnorm(-d2_bs) / 100

cat("\n====== E3: Greeks Table ======\n")
greeks_table <- data.frame(
  Greek = c(
    "Delta (Call)", "Delta (Put)",
    "Gamma",
    "Theta Call (INR/day)", "Theta Put  (INR/day)",
    "Vega  (INR per 1% σ)",
    "Rho Call (INR per 1% r)", "Rho Put  (INR per 1% r)"
  ),
  Formula = c(
    "N(d1)", "N(d1) − 1",
    "φ(d1) / [S·σ·√T]",
    "[−S·φ(d1)·σ/(2√T) − r·K·e^{−rT}·N(d2)] / 365",
    "[−S·φ(d1)·σ/(2√T) + r·K·e^{−rT}·N(−d2)] / 365",
    "S·φ(d1)·√T / 100",
    " K·T·e^{−rT}·N(d2)  / 100",
    "−K·T·e^{−rT}·N(−d2) / 100"
  ),
  Value = round(c(
    delta_call, delta_put,
    gamma_bs,
    theta_call_day, theta_put_day,
    vega_1pct,
    rho_call_1pct, rho_put_1pct
  ), 6),
  Interpretation = c(
    paste0("Call gains INR ", round(delta_call, 4),
           " per INR 1 rise in COALINDIA price"),
    paste0("Put loses INR ", round(abs(delta_put), 4),
           " per INR 1 rise in COALINDIA price"),
    paste0("Delta changes by ", round(gamma_bs, 6),
           " per INR 1 move in COALINDIA price"),
    paste0("Call loses INR ", round(abs(theta_call_day), 4),
           " per calendar day due to time decay"),
    paste0("Put loses INR ", round(abs(theta_put_day), 4),
           " per calendar day due to time decay"),
    paste0("Option gains INR ", round(vega_1pct, 4),
           " per 1% increase in COALINDIA volatility"),
    paste0("Call gains INR ", round(rho_call_1pct, 4),
           " per 1% rise in the Indian risk-free rate"),
    paste0("Put loses INR ",  round(abs(rho_put_1pct), 4),
           " per 1% rise in the Indian risk-free rate")
  ),
  stringsAsFactors = FALSE
)
print(greeks_table)

# sensitivity analysis: strike price vs call price
K_vec   <- seq(0.80 * S, 1.20 * S, by = 0.01 * S)
call_K  <- numeric(length(K_vec))
delta_K <- numeric(length(K_vec))

for (i in seq_along(K_vec)) {
  ki        <- K_vec[i]
  d1_k      <- (log(S / ki) + (r_annual + 0.5 * sigma_garch^2) * T_years) /
    (sigma_garch * sqrt(T_years))
  d2_k      <- d1_k - sigma_garch * sqrt(T_years)
  call_K[i]  <- S * pnorm(d1_k) - ki * exp(-r_annual * T_years) * pnorm(d2_k)
  delta_K[i] <- pnorm(d1_k)
}

sens_df <- data.frame(
  K         = K_vec,
  K_rel     = round(K_vec / S, 4),
  CallPrice = round(call_K, 4),
  Delta     = round(delta_K, 6)
)

cat("\n--- E4: Strike Sensitivity Table ---\n")
print(sens_df)

scale_factor <- max(call_K)

p_e4 <- ggplot(sens_df, aes(x = K)) +
  geom_line(aes(y = CallPrice, color = "Call Price (INR)"),
            linewidth = 1.1) +
  geom_line(aes(y = Delta * scale_factor, color = "Delta (right axis)"),
            linewidth = 1.0, linetype = "dashed") +
  geom_vline(xintercept = S, linetype = "dotted",
             color = "grey40", linewidth = 0.8) +
  annotate("text", x = S, y = scale_factor * 0.90,
           label = paste0("ATM\n(S = INR", round(S, 0), ")"),
           hjust = -0.08, size = 3.2, color = "grey30", fontface = "bold") +
  scale_color_manual(
    values = c("Call Price (INR)"    = "#1a3c5e",
               "Delta (right axis)" = "#c0392b"),
    name = NULL
  ) +
  scale_y_continuous(
    name = "Call Price (INR)",
    breaks = scales::pretty_breaks(n = 8),
    sec.axis = sec_axis(~ . / scale_factor,
                        name   = "Delta",
                        breaks = scales::pretty_breaks(n = 8))
  ) +
  scale_x_continuous(
    breaks = scales::pretty_breaks(n = 10),
    labels = scales::comma
  ) +
  labs(
    title    = paste0("COALINDIA: BS Call Price & Delta vs Strike (σ = ",
                      round(sigma_garch * 100, 2), "%)"),
    subtitle = paste0("GARCH-derived σ used | ATM = INR ",
                      round(S, 2), " marked with dotted line"),
    x = "Strike Price K (INR)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.border     = element_rect(color = "black", fill = NA, linewidth = 0.7),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "grey85", linewidth = 0.3),
    axis.text.x      = element_text(angle = 45, hjust = 1),
    plot.title       = element_text(face = "bold", size = 13),
    plot.subtitle    = element_text(size = 10, color = "grey40"),
    legend.position  = "bottom"
  )

print(p_e4)
ggsave("COALINDIA_E4_Strike_Sensitivity.png", p_e4, width = 10, height = 5, dpi = 250)
cat("Plot saved: COALINDIA_E4_Strike_Sensitivity.png\n")

# sensitivity analysis: volatility vs call price
sigma_vec  <- seq(0.5 * sigma_garch, 2.0 * sigma_garch, length.out = 20)
call_sigma <- numeric(length(sigma_vec))

for (i in seq_along(sigma_vec)) {
  si       <- sigma_vec[i]
  d1_s     <- (log(S / K) + (r_annual + 0.5 * si^2) * T_years) /
    (si * sqrt(T_years))
  d2_s     <- d1_s - si * sqrt(T_years)
  call_sigma[i] <- S * pnorm(d1_s) - K * exp(-r_annual * T_years) * pnorm(d2_s)
}

vol_sens_df <- data.frame(
  Sigma_Annual = round(sigma_vec, 6),
  Sigma_Pct    = round(sigma_vec * 100, 4),
  CallPrice    = round(call_sigma, 4)
)

cat("\n--- E5: Volatility Sensitivity Table ---\n")
print(vol_sens_df)

call_at_garch <- call_price

p_e5 <- ggplot(vol_sens_df, aes(x = Sigma_Pct, y = CallPrice)) +
  geom_line(color = "#1a3c5e", linewidth = 1.1) +
  geom_point(color = "#1a3c5e", size = 2.2, shape = 16) +
  geom_vline(xintercept = sigma_garch * 100,
             linetype = "dashed", color = "#c0392b", linewidth = 0.9) +
  geom_point(aes(x = sigma_garch * 100, y = call_at_garch),
             color = "#c0392b", size = 5, shape = 17) +
  annotate("text",
           x     = sigma_garch * 100,
           y     = call_at_garch + 0.08 * diff(range(call_sigma)),
           label = paste0("GARCH σ = ", round(sigma_garch * 100, 2),
                          "%\nCall = INR ", round(call_at_garch, 2)),
           hjust = -0.08, color = "#c0392b",
           size = 3.4, fontface = "bold") +
  scale_x_continuous(
    breaks = scales::pretty_breaks(n = 8),
    labels = function(x) paste0(round(x, 1), "%")
  ) +
  scale_y_continuous(
    breaks = scales::pretty_breaks(n = 8),
    labels = scales::comma
  ) +
  labs(
    title    = "COALINDIA: Call Option Price Sensitivity to Volatility σ",
    subtitle = paste0("σ range: ", round(min(sigma_vec) * 100, 2), "% – ",
                      round(max(sigma_vec) * 100, 2),
                      "% | Red triangle = GARCH estimate (",
                      round(sigma_garch * 100, 2), "%)"),
    x = "Annualised Volatility σ (%)", y = "Call Price (INR)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.border     = element_rect(color = "black", fill = NA, linewidth = 0.7),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "grey85", linewidth = 0.3),
    axis.text.x      = element_text(angle = 45, hjust = 1),
    plot.title       = element_text(face = "bold", size = 13),
    plot.subtitle    = element_text(size = 10, color = "grey40")
  )

print(p_e5)
ggsave("COALINDIA_E5_Vol_Sensitivity.png", p_e5, width = 10, height = 5, dpi = 250)
cat("Plot saved: COALINDIA_E5_Vol_Sensitivity.png\n")

cat("\n====== PART E CROSS-REFERENCE SUMMARY ======\n")
cat("S  (INR)                     :", round(S, 4), "\n")
cat("K  (INR, ATM)                :", round(K, 4), "\n")
cat("T  (years)                   :", round(T_years, 6), "\n")
cat("r  (annual)                  :", r_annual * 100, "%\n")
cat("σ  (GARCH OOS, annualised)   :", round(sigma_garch * 100, 4), "%\n")
cat("d1                           :", round(d1_bs, 6), "\n")
cat("d2                           :", round(d2_bs, 6), "\n")
cat("Call Price (INR)             :", round(call_price, 4), "\n")
cat("Put  Price (INR)             :", round(put_price,  4), "\n")
cat("Put-Call Parity Difference   :", round(parity_diff, 10), "\n")
cat("Delta Call                   :", round(delta_call, 6), "\n")
cat("Delta Put                    :", round(delta_put,  6), "\n")
cat("Gamma                        :", round(gamma_bs, 6), "\n")
cat("Theta Call/day (INR)         :", round(theta_call_day, 6), "\n")
cat("Theta Put /day (INR)         :", round(theta_put_day,  6), "\n")
cat("Vega  (INR per 1% σ)         :", round(vega_1pct,      6), "\n")
cat("Rho   Call (INR per 1% r)    :", round(rho_call_1pct,  6), "\n")
cat("Rho   Put  (INR per 1% r)    :", round(rho_put_1pct,   6), "\n")

sessionInfo()