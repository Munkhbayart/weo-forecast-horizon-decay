# ------------------------------------------------------------
# IMF WEO Forecast Accuracy for Small Open Economies
# Mexico, Norway, Poland | 1990-2022
#
# Reproduces the regressions, tables, and figures in paper/paper.pdf.
#
# Data:
#   - data/raw/WEOhistorical.xlsx        IMF WEO historical forecast database
#   - data/raw/wb_gdp_constant_lcu.xls   World Bank GDP, constant LCU (NY.GDP.MKTP.KN)
#
# Both files are included in this repo so the script runs without any
# network access. Set REDOWNLOAD_DATA <- TRUE below to instead pull fresh
# copies from the IMF and World Bank.
# ------------------------------------------------------------

REDOWNLOAD_DATA <- FALSE

library(readxl)
library(dplyr)
library(xts)
library(forecast)   # checkresiduals() / Ljung-Box
library(ggplot2)
library(sandwich)   # NeweyWest()
library(lmtest)     # coeftest()

dir.create("figures", showWarnings = FALSE)
dir.create("data/raw", showWarnings = FALSE, recursive = TRUE)

raw_weo_path <- "data/raw/WEOhistorical.xlsx"
raw_wb_path  <- "data/raw/wb_gdp_constant_lcu.xls"

if (REDOWNLOAD_DATA) {
  download.file(
    "https://www.imf.org/-/media/Files/Publications/WEO/WEO-Database/WEOhistorical.ashx",
    raw_weo_path, mode = "wb"
  )
  download.file(
    "https://api.worldbank.org/v2/en/indicator/NY.GDP.MKTP.KN?downloadformat=excel",
    raw_wb_path, mode = "wb"
  )
}

countries <- c("Mexico", "Norway", "Poland")

# ------------------------------------------------------------
# Load IMF WEO forecasts
# ------------------------------------------------------------
# The WEO historical database stores one column per (season, vintage year)
# pair, e.g. S1990ngdp_rpch = Spring 1990 forecast, F1990... = Fall 1990.
# Reading the *diagonal* of the resulting country x vintage-year matrix
# gives, for each vintage year, the forecast that vintage made for its own
# year (the "current-year" forecast) and the one it made for the following
# year (the "one-year-ahead" forecast).

weo_raw <- read_excel(raw_weo_path, sheet = "ngdp_rpch")

extract_diagonal_forecasts <- function(weo_raw, season_prefix, country_name) {
  vintage_years <- 1990:2023
  sub <- weo_raw %>%
    filter(country == country_name) %>%
    select(country, year, starts_with(season_prefix))
  colnames(sub) <- c("country", "year", vintage_years)
  sub$year <- as.Date(paste0(sub$year, "-01-01"))

  mat <- as.matrix(sub[3:35, 3:36])          # square block used for the diagonal
  current_year_fcst  <- as.numeric(diag(mat))
  mat_lead <- as.matrix(sub[4:36, 3:36])
  one_yr_ahead_fcst   <- as.numeric(diag(mat_lead))

  data.frame(
    year  = sub$year[3:35],
    fcst1 = current_year_fcst,   # forecast for the current year
    fcst2 = one_yr_ahead_fcst    # forecast made one year earlier, for this year
  )
}

# ------------------------------------------------------------
# Load World Bank GDP data
# ------------------------------------------------------------
wb_gdp <- read_excel(raw_wb_path, sheet = 1, skip = 3)
wb_gdp <- data.frame(wb_gdp$`Country Name`, wb_gdp[, -(1:4)])
colnames(wb_gdp) <- c("country", 1960:2022)
rownames(wb_gdp) <- wb_gdp$country
wb_gdp <- wb_gdp[, -1]

pct_growth <- function(levels) {
  d <- diff(levels)
  d / head(levels, -1) * 100
}

realized_growth <- function(country_name, n_years = 33) {
  levels <- unlist(wb_gdp[country_name, ], use.names = FALSE)
  tail(pct_growth(levels), n_years)
}

# ------------------------------------------------------------
# Combine forecasts with realized GDP
#    horizons + forecast errors, for a given WEO season
# ------------------------------------------------------------
# The Fall vintage is used for the headline results reported in the paper
# (it is the more complete release each year). Swap season_prefix to "S"
# to reproduce the Spring-vintage results instead.

build_country_panel <- function(country_name, season_prefix = "F") {
  fcst <- extract_diagonal_forecasts(weo_raw, season_prefix, country_name)
  gdp  <- realized_growth(country_name)

  df <- data.frame(year = fcst$year, gdp = gdp, fcst1 = fcst$fcst1, fcst2 = fcst$fcst2)

  # Poland's WB series has no usable 1990 GDP level, so its realized
  # growth rate for the first row is NA; drop that row entirely.
  if (country_name == "Poland") {
    df <- df[-1, ]
  }

  df$error1 <- df$gdp - df$fcst1
  df$error2 <- df$gdp - df$fcst2
  df
}


world_panel <- build_country_panel("World")
panels <- setNames(lapply(countries, build_country_panel), countries)

# World forecasts, aligned to xts, for use as a regressor below
world_fcst1_xts <- xts(world_panel$fcst1, order.by = world_panel$year)
world_fcst2_xts <- xts(world_panel$fcst2, order.by = world_panel$year)

# ------------------------------------------------------------
# Plot realized growth and forecasts
# ------------------------------------------------------------
plot_growth_vs_forecast <- function(df, country_name, out_file) {
  long <- data.frame(
    year  = rep(df$year, 3),
    value = c(df$gdp, df$fcst1, df$fcst2),
    series = rep(c("GDP growth", "H=1", "H=2"), each = nrow(df))
  )
  p <- ggplot(long, aes(x = year, y = value, colour = series)) +
    geom_line(linewidth = 0.8) +
    theme_minimal() +
    labs(title = paste(country_name, "GDP growth and WEO forecast"),
         subtitle = "in %", x = NULL, y = NULL, colour = NULL)
  ggsave(out_file, plot = p, width = 16, height = 10, units = "cm", dpi = 150)
  p
}

plot_growth_vs_forecast(panels$Mexico, "Mexico", "figures/mexico_gdp_weo.png")
plot_growth_vs_forecast(panels$Norway, "Norway", "figures/norway_gdp_weo.png")
plot_growth_vs_forecast(panels$Poland, "Poland", "figures/poland_gdp_weo.png")

# ------------------------------------------------------------
# Forecast bias tests
# ------------------------------------------------------------
# error_t = alpha + e_t ; unbiased iff alpha = 0. Newey-West (lag 1)
# standard errors account for potential serial correlation in annual
# forecast errors.

bias_regression <- function(df, horizon) {
  err_col <- if (horizon == 1) df$error1 else df$error2
  model <- lm(err_col ~ 1)
  coeftest(model, vcov. = NeweyWest(model, lag = 1))
}

# ------------------------------------------------------------
# Mincer-Zarnowitz plots (Appendix 3): realized growth vs. forecast,
# with the 45-degree line of perfect forecasts and a fitted OLS line.
# y_t = alpha + beta * fcst_t + e_t ; unbiased iff alpha = 0, beta = 1.
# ------------------------------------------------------------
mz_plot <- function(df, country_name, horizon, out_file) {

  fcst_col <- if (horizon == 1) "fcst1" else "fcst2"
  p <- ggplot(df, aes(x = .data[[fcst_col]], y = gdp)) +
    geom_point() +
    theme_minimal() +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey40") +
    geom_smooth(method = "lm", formula = y ~ x, colour = "steelblue") +
    labs(title = paste0(country_name, " (H=", horizon, ")"),
         x = "Forecast (%)", y = "Realized GDP growth (%)")
  ggsave(out_file, plot = p, width = 12, height = 10, units = "cm", dpi = 150)
  p
}

bias_results <- list()
for (cn in countries) {
  df <- panels[[cn]]
  bias_results[[cn]] <- list(h1 = bias_regression(df, 1), h2 = bias_regression(df, 2))
  mz_plot(df, cn, 1, paste0("figures/", tolower(cn), "_mz_h1.png"))
  mz_plot(df, cn, 2, paste0("figures/", tolower(cn), "_mz_h2.png"))
}

# ------------------------------------------------------------
# Serial correlation checks
# ------------------------------------------------------------
ljung_box_results <- list()
for (cn in countries) {
  df <- panels[[cn]]
  err1_ts <- ts(df$error1)
  err2_ts <- ts(df$error2)

  png(paste0("figures/res_", tolower(cn), "_a.png"), width = 900, height = 700, res = 150)
  print(checkresiduals(err1_ts, plot = TRUE))
  dev.off()

  png(paste0("figures/res_", tolower(cn), "_b.png"), width = 900, height = 700, res = 150)
  print(checkresiduals(err2_ts, plot = TRUE))
  dev.off()

  ljung_box_results[[cn]] <- list(
    h1 = Box.test(err1_ts, lag = 1, type = "Ljung-Box"),
    h2 = Box.test(err2_ts, lag = 1, type = "Ljung-Box")
  )
}

# ------------------------------------------------------------
# Forecast efficiency
#    (Appendix 5)
# ------------------------------------------------------------
efficiency_regression <- function(df, horizon, world_fcst_xts) {
  err_col   <- if (horizon == 1) df$error1 else df$error2
  err_xts   <- xts(err_col, order.by = df$year)
  merged    <- merge(err_xts, world_fcst_xts, join = "inner")
  model     <- lm(merged[, 1] ~ merged[, 2])
  coeftest(model, vcov. = NeweyWest(model, lag = 1))
}

efficiency_results <- list()
for (cn in countries) {
  df <- panels[[cn]]
  efficiency_results[[cn]] <- list(
    h1 = efficiency_regression(df, 1, world_fcst1_xts),
    h2 = efficiency_regression(df, 2, world_fcst2_xts)
  )
}

# ------------------------------------------------------------
# Export results
# ------------------------------------------------------------
sink("figures/results_summary.txt")
for (cn in countries) {
  cat("\n====", cn, "====\n")
  cat("\n-- Bias test (error ~ 1), H=1 --\n"); print(bias_results[[cn]]$h1)
  cat("\n-- Bias test (error ~ 1), H=2 --\n"); print(bias_results[[cn]]$h2)
  cat("\n-- Ljung-Box, H=1 --\n"); print(ljung_box_results[[cn]]$h1)
  cat("\n-- Ljung-Box, H=2 --\n"); print(ljung_box_results[[cn]]$h2)
  cat("\n-- Error vs. world forecast, H=1 --\n"); print(efficiency_results[[cn]]$h1)
  cat("\n-- Error vs. world forecast, H=2 --\n"); print(efficiency_results[[cn]]$h2)
}
sink()

cat("Done. Figures written to figures/, full regression output in figures/results_summary.txt\n")