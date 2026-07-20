# Clearing the environment
rm(list = ls())

# Set working directory to the folder where this script is located
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

# -------------------------------------------------------
# Auto-install and load all required packages
# -------------------------------------------------------

packages <- c(
  # Data reading
  "readxl",
  "readr",
  # Time series
  "zoo",
  "tseries",
  "mFilter",
  # Data wrangling
  "dplyr",
  # Plotting
  "ggplot2",
  "scales",
  "patchwork",
  # Statistics
  "moments",
  # Tables
  "knitr",
  "kableExtra",
  # Local projections
  "lpirfs",
  # Word export
  "officer",
  # Fonts
  "extrafont"
)

# Install any that are missing
installed <- rownames(installed.packages())
to_install <- packages[!packages %in% installed]
if (length(to_install) > 0) {
  install.packages(to_install)
}

# Load all
invisible(lapply(packages, library, character.only = TRUE))

# Load Windows fonts for Times New Roman (only needed once per machine)
# If fonts are not found, run: font_import() once, then loadfonts()
loadfonts(device = "win", quiet = TRUE)  # remove this line on Mac/Linux

# -------------------------------------------------------

##################################################
##              Loading time series             ## 
##################################################


# Inflation
library(readr)
CPI <- read_csv("CPI by Eurostat_2.csv")
CPI$TIME_PERIOD <- as.Date(paste0(CPI$TIME_PERIOD, "-01"))
ts_cpi <- zoo(CPI$OBS_VALUE, order.by = CPI$TIME_PERIOD)


# GDP
GDP <- read_csv("Eurostat GDP time series_adjusted.csv")



# Calculating output gap: HP filter (λ = 1600 for quarterly data)
library(mFilter)
hp <- hpfilter(GDP$OBS_VALUE, freq = 1600)

gdp_trend <- hp$trend
gdp_cycle <- hp$cycle   # this is your output gap
output_gap <- ((GDP$OBS_VALUE - gdp_trend) / gdp_trend)*100

GDP$output_gap <- as.numeric(output_gap)
ts_gap_hp <- zoo(GDP$output_gap, as.yearqtr(GDP$TIME_PERIOD, format = "%Y-Q%q"))


##################################################
##      Aligning with quarterly frequency       ##
##################################################

rate_quarters <- read_excel("MNB policy rate history — harmonized with the scale.xlsx")
View(rate_quarters)

# Convert "Q1-2026" → "2026 Q1"
rate_quarters$Quarter_clean <- sub("Q([0-9])-(\\d{4})", "\\2 Q\\1", rate_quarters$Quarter)

# Convert to yearqtr
rate_quarters$Quarter_yq <- as.yearqtr(rate_quarters$Quarter_clean, format = "%Y Q%q")
rate_quarters <- rate_quarters[order(rate_quarters$Quarter_yq, rate_quarters$Date), ]

rate_q_unique <- aggregate(rate_quarters$Rate,
                           by = list(rate_quarters$Quarter_yq),
                           FUN = tail, 1)

colnames(rate_q_unique) <- c("Quarter", "Rate")
ts_rate <- zoo(rate_q_unique$Rate, rate_q_unique$Quarter)

### 1. Define quarterly index
start_q <- as.yearqtr("2001 Q2")  # June 2001 → Q2

end_q <- as.yearqtr("2025 Q4", format = "%Y Q%q")

quarterly_index <- seq(start_q, end_q, by = 1/4)

### 2. Policy rate → quarterly (last within quarter)
ts_rate_q <- ts_rate

### 3. Inflation → quarterly (average)
ts_cpi_q <- aggregate(ts_cpi, as.yearqtr, mean)

### 4. Output gap → already quarterly
ts_gap_q <- ts_gap_hp

### 5. Align to common index
ts_rate_q <- merge(ts_rate_q, zoo(, quarterly_index))
ts_cpi_q  <- merge(ts_cpi_q, zoo(, quarterly_index))
ts_gap_q  <- merge(ts_gap_q, zoo(, quarterly_index))

### 6. Merge all series
data_q <- merge(ts_rate_q, ts_cpi_q, ts_gap_q)

colnames(data_q) <- c("rate", "inflation", "output_gap")

### 7. Trim sample
data_q <- window(data_q, start = start_q, end = end_q)
data_q <- na.omit(data_q)


##################################################
##     Plot the series aligned to one scale     ##
##################################################

library(ggplot2)
library(scales)

# Convert zoo object to data frame for ggplot
df <- data.frame(
  date = as.yearqtr(index(data_q)),
  rate = coredata(data_q)[, "rate"],
  inflation = coredata(data_q)[, "inflation"],
  output_gap = coredata(data_q)[, "output_gap"]
)

# Common theme for all plots
research_theme <- theme_minimal(base_size = 12, base_family = "Times New Roman") +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5, margin = margin(b = 8)),
    plot.subtitle = element_text(size = 11, hjust = 0.5, color = "grey40", margin = margin(b = 12)),
    axis.title = element_text(size = 11, color = "grey20"),
    axis.text = element_text(size = 10, color = "grey30"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.major = element_line(color = "grey90", linewidth = 0.4),
    panel.grid.minor = element_blank(),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    plot.margin = margin(15, 20, 10, 15)
  )

# Plot 1: Interest Rate
p1 <- ggplot(df, aes(x = date, y = rate)) +
  geom_line(color = "#2166AC", linewidth = 0.9) +
  geom_point(color = "#2166AC", size = 1.6) +
  scale_x_yearqtr(format = "%Y Q%q", n = 10) +
  labs(
    title = "Policy Interest Rate",
    subtitle = "Quarterly observations",
    x = NULL,
    y = "Interest Rate (%)"
  ) +
  research_theme

# Plot 2: Inflation
p2 <- ggplot(df, aes(x = date, y = inflation)) +
  geom_line(color = "#D6604D", linewidth = 0.9) +
  geom_point(color = "#D6604D", size = 1.6) +
  scale_x_yearqtr(format = "%Y Q%q", n = 10) +
  labs(
    title = "Inflation",
    subtitle = "Quarterly observations",
    x = NULL,
    y = "Inflation Rate (%)"
  ) +
  research_theme

# Plot 3: Output Gap
p3 <- ggplot(df, aes(x = date, y = output_gap)) +
  geom_line(color = "#4DAC26", linewidth = 0.9) +
  geom_point(color = "#4DAC26", size = 1.6) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50", linewidth = 0.5) +
  scale_x_yearqtr(format = "%Y Q%q", n = 10) +
  labs(
    title = "Output Gap",
    subtitle = "Quarterly observations",
    x = NULL,
    y = "Output Gap (%)"
  ) +
  research_theme

print(p1)
print(p2)
print(p3)


# Plot GDP and hp filter
library(ggplot2)

df_hp <- data.frame(
  date      = as.yearqtr(GDP$TIME_PERIOD, format = "%Y-Q%q"),
  actual    = GDP$OBS_VALUE,
  trend     = as.numeric(gdp_trend)
)

p_hp <- ggplot(df_hp, aes(x = date)) +
  geom_line(aes(y = actual, color = "Actual GDP"),   linewidth = 0.9) +
  geom_line(aes(y = trend,  color = "HP Trend"),     linewidth = 0.9, linetype = "dashed") +
  scale_color_manual(
    name   = NULL,
    values = c("Actual GDP" = "#2166AC", "HP Trend" = "#D6604D")
  ) +
  scale_x_yearqtr(format = "%Y Q%q", n = 10) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title    = "GDP and HP Filter Trend",
    subtitle = "Quarterly observations, λ = 1600",
    x        = NULL,
    y        = "GDP (millions €)"
  ) +
  research_theme +
  theme(
    legend.position     = c(0.15, 0.88),
    legend.background   = element_rect(fill = "white", color = "grey85", linewidth = 0.3),
    legend.key          = element_rect(fill = "white"),
    legend.text         = element_text(size = 10),
    legend.margin       = margin(4, 8, 4, 8)
  )

print(p_hp)


##################################################
##             Summary statistics               ##
##################################################

library(tseries)   # for adf.test
library(moments)   # for skewness, kurtosis
library(zoo)
library(dplyr)
library(knitr)
library(kableExtra)

# Build a named list of your series as plain numeric vectors
series_list <- list(
  "Interest Rate"  = as.numeric(coredata(data_q[, "rate"])),
  "Inflation"      = as.numeric(coredata(data_q[, "inflation"])),
  "Output Gap"     = as.numeric(coredata(data_q[, "output_gap"]))
)

# Function to compute all stats for one series
calc_stats <- function(x) {
  adf_p <- adf.test(x, alternative = "stationary")$p.value
  ar1   <- cor(x[-length(x)], x[-1])          # lag-1 autocorrelation
  
  data.frame(
    Mean      = round(mean(x, na.rm = TRUE),   3),
    Median    = round(median(x, na.rm = TRUE), 3),
    Std.Dev   = round(sd(x, na.rm = TRUE),     3),
    Min       = round(min(x, na.rm = TRUE),    3),
    Max       = round(max(x, na.rm = TRUE),    3),
    Skewness  = round(skewness(x, na.rm = TRUE), 3),
    Kurtosis  = round(kurtosis(x, na.rm = TRUE), 3),
    AR1       = round(ar1, 3),
    ADF.pval  = round(adf_p, 3)
  )
}

# Apply to all series and bind into one table
stats_table <- bind_rows(lapply(series_list, calc_stats), .id = "Variable")

# Print a publication-ready table
stats_table %>%
  kbl(
    caption = "Table 1: Descriptive Statistics",
    align   = c("l", rep("r", ncol(stats_table) - 1)),
    col.names = c("Variable", "Mean", "Median", "Std. Dev.",
                  "Min", "Max", "Skewness", "Kurtosis",
                  "AR(1)", "ADF p-val")
  ) %>%
  kable_styling(
    bootstrap_options = c("striped", "hover", "condensed"),
    full_width        = FALSE,
    font_size         = 13
  ) %>%
  column_spec(1, bold = TRUE) %>%
  footnote(
    general = "Kurtosis is excess kurtosis (normal = 3). ADF null hypothesis: unit root present. AR(1) is the lag-1 autocorrelation coefficient.",
    general_title = "Note: "
  )


##################################################
## Estimating local projections (levels) 4 lags ##
##################################################

# Data input for local projections
data_q <- as.data.frame(data_q)
endog_data <- data_q[, c("output_gap", "inflation", "rate")]

# Information criteria
library(vars)
VARselect(endog_data, lag.max = 8, type = "const")

# Estimate linear model 4 lags
library(lpirfs)
results_lin4 <- lp_lin(endog_data = endog_data,
                      lags_endog_lin = 4,
                      trend = 0,
                      shock_type = 1,
                      confint = 1.96,
                      hor = 12)


##################################################
##           Graph impulse responses            ##
##################################################

library(lpirfs)
library(ggplot2)
library(dplyr)
library(patchwork)

# Extract IRF data from results object
# results_lin4$irf_lin_mean  : array [horizon, response, shock]
# dimensions match column order of endog_data

var_names <- results_lin4$specs$column_names  # pulls directly: c("output_gap", "inflation", "rate")
n_vars    <- length(var_names)
horizons  <- 0:12

label_map <- c(
  "rate"       = "Interest Rate",
  "inflation"  = "Inflation",
  "output_gap" = "Output Gap"
)

# Re-estimate with 90% confidence interval
results_lin4_90 <- lp_lin(endog_data = endog_data,
                          lags_endog_lin = 4,
                          trend = 0,
                          shock_type = 1,
                          confint = 1.645,
                          hor = 12)

# Extract IRF data with both confidence bands
irf_df <- do.call(rbind, lapply(seq_len(n_vars), function(shock_i) {
  do.call(rbind, lapply(seq_len(n_vars), function(resp_i) {
    data.frame(
      horizon  = horizons,
      mean     = results_lin4$irf_lin_mean[resp_i, , shock_i],
      # 95% bands (from original model)
      lower_95 = results_lin4$irf_lin_low[resp_i,  , shock_i],
      upper_95 = results_lin4$irf_lin_up[resp_i,   , shock_i],
      # 90% bands (from re-estimated model)
      lower_90 = results_lin4_90$irf_lin_low[resp_i,  , shock_i],
      upper_90 = results_lin4_90$irf_lin_up[resp_i,   , shock_i],
      shock    = var_names[shock_i],
      response = var_names[resp_i]
    )
  }))
}))

irf_df <- irf_df %>%
  mutate(
    shock_label    = label_map[shock],
    response_label = label_map[response],
    panel_title    = paste0("Shock: ", shock_label, "  →  Response: ", response_label)
  )

# Updated plot function with two ribbons
plot_irf <- function(df_sub) {
  ggplot(df_sub, aes(x = horizon)) +
    # 95% band — lighter and wider
    geom_ribbon(aes(ymin = lower_95, ymax = upper_95),
                fill = "#2166AC", alpha = 0.10) +
    # 90% band — darker and narrower
    geom_ribbon(aes(ymin = lower_90, ymax = upper_90),
                fill = "#2166AC", alpha = 0.20) +
    geom_line(aes(y = mean),
              color = "#2166AC", linewidth = 0.9) +
    geom_hline(yintercept = 0,
               linetype = "dashed", color = "grey50", linewidth = 0.5) +
    scale_x_continuous(breaks = seq(0, 12, by = 2)) +
    labs(
      title = unique(df_sub$panel_title),
      x     = "Horizon (quarters)",
      y     = "Response"
    ) +
    research_theme +
    theme(plot.title = element_text(size = 10, face = "bold", hjust = 0.5))
}

# Generate and arrange all 9 panels
plots <- irf_df %>%
  group_by(shock, response) %>%
  group_split() %>%
  lapply(plot_irf)

wrap_plots(plots, ncol = n_vars) +
  plot_annotation(
    title    = "Linear Impulse Response Functions",
    subtitle = "4 lags | Dark shading: 90% CI, light shading: 95% CI",
    theme = theme(
      plot.title    = element_text(face = "bold", size = 15, hjust = 0.5),
      plot.subtitle = element_text(size = 11, hjust = 0.5, color = "grey40")
    )
  )


##################################################
##               Additional output              ##
##################################################

# For each shock-response pair, find the peak (max absolute) response and when it occurs
peak_table <- do.call(rbind, lapply(seq_len(n_vars), function(shock_i) {
  do.call(rbind, lapply(seq_len(n_vars), function(resp_i) {
    irf_vals <- results_lin4$irf_lin_mean[resp_i, , shock_i]
    peak_h   <- which.max(abs(irf_vals)) - 1   # horizon (0-indexed)
    data.frame(
      Shock        = label_map[var_names[shock_i]],
      Response     = label_map[var_names[resp_i]],
      Peak.Value   = round(irf_vals[peak_h + 1], 4),
      Peak.Horizon = peak_h
    )
  }))
}))

peak_table %>%
  kbl(caption = "Table: Peak Impulse Responses (4 lags)",
      col.names = c("Shock", "Response", "Peak Coefficient", "Horizon (quarters)")) %>%
  kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE) %>%
  column_spec(1:2, bold = TRUE) %>%
  footnote(general = "Peak coefficient is the largest absolute IRF value across all horizons.",
           general_title = "Note: ")


# Flag horizons where confidence band does not cross zero
sig_table <- do.call(rbind, lapply(seq_len(n_vars), function(shock_i) {
  do.call(rbind, lapply(seq_len(n_vars), function(resp_i) {
    lower    <- results_lin4$irf_lin_low[resp_i, , shock_i]
    upper    <- results_lin4$irf_lin_up[resp_i,  , shock_i]
    sig      <- which(lower > 0 | upper < 0) - 1   # horizons where band excludes zero
    data.frame(
      Shock            = label_map[var_names[shock_i]],
      Response         = label_map[var_names[resp_i]],
      Significant.Hor  = ifelse(length(sig) == 0, "None",
                                paste(sig, collapse = ", ")),
      N.Significant    = length(sig)
    )
  }))
}))

sig_table %>%
  kbl(caption = "Table: Horizons with Statistically Significant Responses (4 lags)",
      col.names = c("Shock", "Response", "Significant Horizons", "No. of Horizons")) %>%
  kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE) %>%
  column_spec(1:2, bold = TRUE) %>%
  footnote(general = "Significance defined as 95% confidence band excluding zero.",
           general_title = "Note: ")

# Cumulative response
cum_table <- do.call(rbind, lapply(seq_len(n_vars), function(shock_i) {
  do.call(rbind, lapply(seq_len(n_vars), function(resp_i) {
    irf_vals <- results_lin4$irf_lin_mean[resp_i, , shock_i]
    data.frame(
      Shock           = label_map[var_names[shock_i]],
      Response        = label_map[var_names[resp_i]],
      Cumulative.4q   = round(sum(irf_vals[1:5]),  4),   # first 4 quarters
      Cumulative.8q   = round(sum(irf_vals[1:9]),  4),   # first 8 quarters
      Cumulative.12q  = round(sum(irf_vals),       4)    # full horizon
    )
  }))
}))

cum_table %>%
  kbl(caption = "Table: Cumulative Impulse Responses (4 lags)",
      col.names = c("Shock", "Response",
                    "Cumulative (4q)", "Cumulative (8q)", "Cumulative (12q)")) %>%
  kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE) %>%
  column_spec(1:2, bold = TRUE) %>%
  footnote(general = "Cumulative response is the sum of IRF coefficients up to the given horizon.",
           general_title = "Note: ")


# Extract R-squared for each shock's equations at each horizon
diag_df <- do.call(rbind, lapply(seq_len(n_vars), function(shock_i) {
  shock_name <- names(results_lin4$diagnostic_list)[shock_i]
  diag       <- results_lin4$diagnostic_list[[shock_i]]
  do.call(rbind, lapply(seq_along(diag), function(h) {
    r2 <- diag[[h]][, "R-sqrd."]
    data.frame(
      Shock    = label_map[var_names[shock_i]],
      Horizon  = h,
      Eq       = label_map[var_names],
      R2       = round(r2, 3)
    )
  }))
}))

# Summarise: average R² across horizons per equation
diag_df %>%
  group_by(Shock, Eq) %>%
  summarise(Mean.R2 = round(mean(R2), 3),
            Min.R2  = round(min(R2),  3),
            Max.R2  = round(max(R2),  3),
            .groups = "drop") %>%
  kbl(caption = "Table: Model Fit — R² by Shock and Equation (4 lags)",
      col.names = c("Shock", "Equation", "Mean R²", "Min R²", "Max R²")) %>%
  kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE) %>%
  column_spec(1:2, bold = TRUE) %>%
  footnote(general = "R² reported per local projection equation across all horizons.",
           general_title = "Note: ")


##################################################
##        Estimation coefficients table         ##
##################################################

library(knitr)
library(kableExtra)
library(dplyr)

# Extract coefficients from results_lin4
# specs$column_names gives variable order
# We need to extract from the diagnostic_list which contains R² etc.
# For LP-OLS coefficients we reconstruct from irf_lin_mean + confidence bands

var_names <- results_lin4$specs$column_names
n_vars    <- length(var_names)
horizons  <- 0:12

label_map <- c(
  "rate"       = "Interest Rate",
  "inflation"  = "Inflation",
  "output_gap" = "Output Gap"
)

# Build full coefficient table
coef_table <- do.call(rbind, lapply(seq_len(n_vars), function(shock_i) {
  do.call(rbind, lapply(seq_len(n_vars), function(resp_i) {
    
    mean_vals  <- results_lin4$irf_lin_mean[resp_i, , shock_i]
    lower_vals <- results_lin4$irf_lin_low[resp_i,  , shock_i]
    upper_vals <- results_lin4$irf_lin_up[resp_i,   , shock_i]
    
    # Approximate std error from 95% CI: SE = (upper - lower) / (2 * 1.96)
    se_vals <- (upper_vals - lower_vals) / (2 * 1.96)
    
    # Approximate p-value from z-score
    z_vals  <- abs(mean_vals / se_vals)
    p_vals  <- round(2 * (1 - pnorm(z_vals)), 3)
    
    # Significance stars
    sig <- case_when(
      p_vals < 0.01 ~ "***",
      p_vals < 0.05 ~ "**",
      p_vals < 0.10 ~ "*",
      TRUE          ~ ""
    )
    
    data.frame(
      Model     = label_map[var_names[resp_i]],
      Shock     = label_map[var_names[shock_i]],
      Horizon   = horizons,
      Estimate  = round(mean_vals, 4),
      Std.Error = round(se_vals,   4),
      CI.Lower  = round(lower_vals, 4),
      CI.Upper  = round(upper_vals, 4),
      P.Value   = p_vals,
      Sig       = sig
    )
  }))
}))

# Render one table per response variable (like your screenshot)
for (resp_var in unique(coef_table$Model)) {
  
  df_sub <- coef_table %>%
    filter(Model == resp_var) %>%
    dplyr::select(Shock, Horizon, Estimate, Std.Error, CI.Lower, CI.Upper, P.Value, Sig) %>%
    arrange(Shock, Horizon)
  
  # Row indices that are significant at any level
  sig_rows <- which(df_sub$Sig != "")
  
  tbl <- df_sub %>%
    kbl(
      caption   = paste0("Impulse Response Coefficients — ", resp_var, " (4 lags)"),
      align     = c("l", "c", "r", "r", "r", "r", "r", "c"),
      col.names = c("Shock Variable", "Horizon", "Estimate", "Std. Error",
                    "CI Lower", "CI Upper", "p-value", "Sig.")
    ) %>%
    kable_styling(
      bootstrap_options = c("striped", "hover", "condensed", "bordered"),
      full_width        = FALSE,
      font_size         = 12
    ) %>%
    column_spec(1, bold = TRUE, width = "8em") %>%
    column_spec(3, bold = TRUE,
                color = ifelse(df_sub$Estimate > 0, "#1a6b3c", "#b30000")) %>%
    column_spec(8, bold = TRUE,
                color = case_when(
                  df_sub$Sig == "***" ~ "#1a6b3c",
                  df_sub$Sig == "**"  ~ "#2166AC",
                  df_sub$Sig == "*"   ~ "#d68910",
                  TRUE                ~ "grey60"
                )) %>%
    row_spec(sig_rows,
             background = "#f0f7ff") %>%   # highlight significant rows
    pack_rows(index = table(df_sub$Shock)) %>%  # group by shock variable
    footnote(
      general       = "Std. Error and p-values approximated from 95% confidence bands. CI = confidence interval.",
      symbol        = c("p < 0.10", "p < 0.05", "p < 0.01"),
      symbol_manual = c("*", "**", "***"),
      general_title = "Note: "
    )
  
  print(tbl)
  cat("\n\n")
}

##################################################
##            Loading exchange rate             ##
##################################################

exchange_rate <- read_csv("ECB Data Portal_exchange rate.csv")
library(dplyr)
library(zoo)

# Clean exchange rate and convert TIME_PERIOD to yearqtr
exchange_rate_clean <- exchange_rate %>%
  rename(exr = `Hungarian forint/Euro ECB reference exchange rate (EXR.Q.HUF.EUR.SP00.A)`) %>%
  mutate(date = as.yearqtr(`TIME PERIOD`, format = "%YQ%q")) %>%
  dplyr::select(date, exr)

# Generate date sequence matching data_q rows
data_q_dates <- as.yearqtr(
  seq(as.Date("2001-07-01"), by = "quarter", length.out = nrow(data_q))
)

# Merge by position using the generated dates
data_q <- data_q %>%
  mutate(date = data_q_dates) %>%
  left_join(exchange_rate_clean, by = "date") %>%
  dplyr::select(-date)

# Check
head(data_q)
sum(is.na(data_q$exr))


##################################################
#Estimating local projections with exchange rate #
##################################################

# Step 0: Compute log change of exchange rate
data_q <- data_q %>%
  mutate(d_log_exr = c(NA, diff(log(exr))))  # first observation becomes NA

# Step 1: Build endog_data with log-differenced exchange rate
# Drop first row due to NA from differencing
endog_data_exr <- data_q %>%
  dplyr::select(output_gap, inflation, d_log_exr, rate) %>%
  na.omit()

# Step 2: Estimate 4-lag model
results_lin4_exr <- lp_lin(endog_data = endog_data_exr,
                           lags_endog_lin = 4,
                           trend = 0,
                           shock_type = 1,
                           confint = 1.96,
                           hor = 12)

results_lin4_exr_90 <- lp_lin(endog_data = endog_data_exr,
                              lags_endog_lin = 4,
                              trend = 0,
                              shock_type = 1,
                              confint = 1.645,
                              hor = 12)

# Step 3: Extract IRFs
var_names_exr <- results_lin4_exr$specs$column_names
n_vars_exr    <- length(var_names_exr)

label_map_exr <- c(
  "rate"      = "Interest Rate",
  "inflation" = "Inflation",
  "output_gap" = "Output Gap",
  "d_log_exr" = "Exchange Rate (log change)"
)

irf_df_exr <- do.call(rbind, lapply(seq_len(n_vars_exr), function(shock_i) {
  do.call(rbind, lapply(seq_len(n_vars_exr), function(resp_i) {
    data.frame(
      horizon  = horizons,
      mean     = results_lin4_exr$irf_lin_mean[resp_i, , shock_i],
      lower_95 = results_lin4_exr$irf_lin_low[resp_i,  , shock_i],
      upper_95 = results_lin4_exr$irf_lin_up[resp_i,   , shock_i],
      lower_90 = results_lin4_exr_90$irf_lin_low[resp_i,  , shock_i],
      upper_90 = results_lin4_exr_90$irf_lin_up[resp_i,   , shock_i],
      shock    = var_names_exr[shock_i],
      response = var_names_exr[resp_i]
    )
  }))
}))

irf_df_exr <- irf_df_exr %>%
  mutate(
    shock_label    = label_map_exr[shock],
    response_label = label_map_exr[response],
    panel_title    = paste0("Shock: ", shock_label, "  →  Response: ", response_label)
  )

# Split into 2 figures: shocks from first 2 vars and last 2 vars

# Figure 1: Shocks to Output Gap and Inflation
plots_exr_fig1 <- irf_df_exr %>%
  filter(shock %in% c("output_gap", "inflation")) %>%
  group_by(shock, response) %>%
  group_split() %>%
  lapply(plot_irf)

wrap_plots(plots_exr_fig1, ncol = 2) +
  plot_annotation(
    title    = "Linear Impulse Response Functions — Extended Model with Exchange Rate (1/2)",
    subtitle = "Shocks to Output Gap and Inflation | 4 lags, exchange rate in log change | Dark shading: 90% CI, light shading: 95% CI",
    theme = theme(
      plot.title    = element_text(face = "bold", size = 13, hjust = 0.5),
      plot.subtitle = element_text(size = 10, hjust = 0.5, color = "grey40")
    )
  )

# Figure 2: Shocks to Exchange Rate and Interest Rate
plots_exr_fig2 <- irf_df_exr %>%
  filter(shock %in% c("d_log_exr", "rate")) %>%
  group_by(shock, response) %>%
  group_split() %>%
  lapply(plot_irf)

wrap_plots(plots_exr_fig2, ncol = 2) +
  plot_annotation(
    title    = "Linear Impulse Response Functions — Extended Model with Exchange Rate (2/2)",
    subtitle = "Shocks to Exchange Rate and Interest Rate | 4 lags, exchange rate in log change | Dark shading: 90% CI, light shading: 95% CI",
    theme = theme(
      plot.title    = element_text(face = "bold", size = 13, hjust = 0.5),
      plot.subtitle = element_text(size = 10, hjust = 0.5, color = "grey40")
    )
  )

########################################################
## Estimating local projections with swapped pi and y ##
########################################################


# Robustness check: swapped ordering (inflation before output gap)
endog_data_swapped <- data_q %>%
  dplyr::select(inflation, output_gap, rate)  # swapped order

# Estimate 4-lag model with swapped ordering
results_lin4_swapped <- lp_lin(endog_data = endog_data_swapped,
                               lags_endog_lin = 4,
                               trend = 0,
                               shock_type = 1,
                               confint = 1.96,
                               hor = 12)

# Re-estimate with 90% CI
results_lin4_swapped_90 <- lp_lin(endog_data = endog_data_swapped,
                                  lags_endog_lin = 4,
                                  trend = 0,
                                  shock_type = 1,
                                  confint = 1.645,
                                  hor = 12)

# Extract IRFs
var_names_swapped <- results_lin4_swapped$specs$column_names
n_vars_swapped    <- length(var_names_swapped)

irf_df_swapped <- do.call(rbind, lapply(seq_len(n_vars_swapped), function(shock_i) {
  do.call(rbind, lapply(seq_len(n_vars_swapped), function(resp_i) {
    data.frame(
      horizon  = horizons,
      mean     = results_lin4_swapped$irf_lin_mean[resp_i, , shock_i],
      lower_95 = results_lin4_swapped$irf_lin_low[resp_i,  , shock_i],
      upper_95 = results_lin4_swapped$irf_lin_up[resp_i,   , shock_i],
      lower_90 = results_lin4_swapped_90$irf_lin_low[resp_i,  , shock_i],
      upper_90 = results_lin4_swapped_90$irf_lin_up[resp_i,   , shock_i],
      shock    = var_names_swapped[shock_i],
      response = var_names_swapped[resp_i]
    )
  }))
}))

irf_df_swapped <- irf_df_swapped %>%
  mutate(
    shock_label    = label_map[shock],
    response_label = label_map[response],
    panel_title    = paste0("Shock: ", shock_label, "  →  Response: ", response_label)
  )

# Plot
plots_swapped <- irf_df_swapped %>%
  group_by(shock, response) %>%
  group_split() %>%
  lapply(plot_irf)

wrap_plots(plots_swapped, ncol = n_vars_swapped) +
  plot_annotation(
    title    = "Linear Impulse Response Functions — Alternative Ordering",
    subtitle = "4 lags, inflation ordered before output gap | Dark shading: 90% CI, light shading: 95% CI",
    theme = theme(
      plot.title    = element_text(face = "bold", size = 15, hjust = 0.5),
      plot.subtitle = element_text(size = 11, hjust = 0.5, color = "grey40")
    )
  )


##################################################
## Estimating local projections (levels) 2 lags ##
##################################################

# Estimate linear model 2 lags
results_lin2 <- lp_lin(endog_data = endog_data,
                      lags_endog_lin = 2,
                      trend = 0,
                      shock_type = 1,
                      confint = 1.96,
                      hor = 12)

results_lin2_90 <- lp_lin(endog_data = endog_data,
                          lags_endog_lin = 2,
                          trend = 0,
                          shock_type = 1,
                          confint = 1.645,
                          hor = 12)


##################################################
##           Graph impulse responses            ##
##################################################

# Extract IRFs with both confidence bands
var_names <- results_lin2$specs$column_names
n_vars    <- length(var_names)
horizons  <- 0:12

irf_df2 <- do.call(rbind, lapply(seq_len(n_vars), function(shock_i) {
  do.call(rbind, lapply(seq_len(n_vars), function(resp_i) {
    data.frame(
      horizon  = horizons,
      mean     = results_lin2$irf_lin_mean[resp_i, , shock_i],
      lower_95 = results_lin2$irf_lin_low[resp_i,  , shock_i],
      upper_95 = results_lin2$irf_lin_up[resp_i,   , shock_i],
      lower_90 = results_lin2_90$irf_lin_low[resp_i,  , shock_i],
      upper_90 = results_lin2_90$irf_lin_up[resp_i,   , shock_i],
      shock    = var_names[shock_i],
      response = var_names[resp_i]
    )
  }))
}))

irf_df2 <- irf_df2 %>%
  mutate(
    shock_label    = label_map[shock],
    response_label = label_map[response],
    panel_title    = paste0("Shock: ", shock_label, "  →  Response: ", response_label)
  )

# Plot (reuses plot_irf which already handles lower_95/upper_95/lower_90/upper_90)
plots2 <- irf_df2 %>%
  group_by(shock, response) %>%
  group_split() %>%
  lapply(plot_irf)

wrap_plots(plots2, ncol = n_vars) +
  plot_annotation(
    title    = "Linear Impulse Response Functions",
    subtitle = "2 lags | Dark shading: 90% CI, light shading: 95% CI",
    theme = theme(
      plot.title    = element_text(face = "bold", size = 15, hjust = 0.5),
      plot.subtitle = element_text(size = 11, hjust = 0.5, color = "grey40")
    )
  )


##################################################
##              Plot exchange rate              ##
##################################################

# Rebuild date sequence for data_q (starts 2001 Q3)
data_q_dates <- as.yearqtr(
  seq(as.Date("2001-07-01"), by = "quarter", length.out = nrow(data_q))
)

# Build data frame for plotting
df_exr <- data.frame(
  date = data_q_dates,
  exr  = data_q$exr
)

# Plot
p_exr <- ggplot(df_exr, aes(x = date, y = exr)) +
  geom_line(color = "#8B4513", linewidth = 0.9) +
  geom_point(color = "#8B4513", size = 1.6) +
  scale_x_yearqtr(format = "%Y Q%q", n = 10) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title    = "HUF/EUR Exchange Rate",
    subtitle = "Quarterly observations",
    x        = NULL,
    y        = "HUF per EUR"
  ) +
  research_theme

print(p_exr)


# Build data frame for plotting
df_d_log_exr <- data.frame(
  date      = data_q_dates,
  d_log_exr = data_q$d_log_exr
)

# Plot
p_d_log_exr <- ggplot(df_d_log_exr, aes(x = date, y = d_log_exr)) +
  geom_line(color = "#8B4513", linewidth = 0.9) +
  geom_point(color = "#8B4513", size = 1.6) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50", linewidth = 0.5) +
  scale_x_yearqtr(format = "%Y Q%q", n = 10) +
  labs(
    title    = "HUF/EUR Exchange Rate (Log Change)",
    subtitle = "Quarterly observations",
    x        = NULL,
    y        = "Log Change"
  ) +
  research_theme

print(p_d_log_exr)

