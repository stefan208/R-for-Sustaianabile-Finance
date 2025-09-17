
# Battery storage P&L simulator (R)
# - 15-min imbalance prices (e.g., TenneT)
# - Respects SoC, power limits, efficiency
# - Time-based depreciation (+ optional throughput wear)


suppressPackageStartupMessages({
  library(readr); library(dplyr); library(lubridate)
})

# Parameters 

battery_capacity_mwh <- 1.0          # usable energy capacity
power_rate_mw        <- 10.0         # max charge/discharge power
dt_h                 <- 0.25         # 15-min intervals
eta_rt               <- 0.90         # round-trip efficiency (0–1)
eta_ch               <- sqrt(eta_rt) # split losses
eta_dis              <- sqrt(eta_rt)

investment_eur <- 120000
lifetime_years <- 10
depr_month_eur <- investment_eur / (lifetime_years * 12)

# Optional throughput-based wear (€/MWh energy moved through the battery)
wear_eur_per_mwh <- 0.0   # set >0 to enable (e.g., 1.5)

# Price data

# Option A: load real prices (CSV with columns: timestamp, eur_per_mwh)
# prices_df <- read_csv("tennet_imbalance_prices.csv", show_col_types = FALSE) %>%
#   mutate(timestamp = ymd_hms(timestamp, tz = "UTC")) %>%
#   arrange(timestamp)

# Option B: synthetic quick test (alternating cheap/expensive)
n_days <- 7
n_int  <- 96 * n_days
ts0    <- ymd_hms("2024-01-01 00:00:00", tz = "UTC")
timestamps <- ts0 + minutes(15) * (0:(n_int-1))
prices_vec <- rep(0, n_int)
p_low <- -50; p_high <- 200
prices_vec[seq(1, n_int, by=2)] <- p_low
prices_vec[seq(2, n_int, by=2)] <- p_high
prices_df <- tibble(timestamp = timestamps, eur_per_mwh = prices_vec)

# Strategy 

# Rule: charge if price < p25, discharge if price > p75, else idle
p25 <- quantile(prices_df$eur_per_mwh, 0.25, na.rm = TRUE)
p75 <- quantile(prices_df$eur_per_mwh, 0.75, na.rm = TRUE)

decide_action <- function(price, p25, p75) {
  if (price < p25) return("charge")
  if (price > p75) return("discharge")
  return("idle")
}

# Simulation

soc <- 0.5 * battery_capacity_mwh   # start half full
max_step_energy <- power_rate_mw * dt_h

log <- vector("list", nrow(prices_df))
gross_revenue <- 0.0
throughput_mwh <- 0.0

for (i in seq_len(nrow(prices_df))) {
  ts    <- prices_df$timestamp[i]
  price <- prices_df$eur_per_mwh[i]
  act   <- decide_action(price, p25, p75)

  e_buy <- 0.0; e_sell <- 0.0; step_rev <- 0.0

  if (act == "charge") {
    # energy added to SoC (post-loss), limited by capacity and power
    e_add <- min(max_step_energy, battery_capacity_mwh - soc)
    if (e_add > 0) {
      e_bought <- e_add / eta_ch         # energy paid from grid
      step_rev <- - price * e_bought     # paying positive price -> negative revenue; if price negative -> positive revenue
      soc      <- soc + e_add
      gross_revenue <- gross_revenue + step_rev
      throughput_mwh <- throughput_mwh + e_bought
      e_buy <- e_bought
    }
  } else if (act == "discharge") {
    # energy drawn from SoC (pre-loss), limited by SoC and power
    e_out <- min(max_step_energy, soc)
    if (e_out > 0) {
      e_delivered <- e_out * eta_dis     # energy delivered to grid
      step_rev    <-  price * e_delivered
      soc         <- soc - e_out
      gross_revenue <- gross_revenue + step_rev
      throughput_mwh <- throughput_mwh + e_out
      e_sell <- e_delivered
    }
  }

  # keep SoC within bounds
  soc <- max(0, min(battery_capacity_mwh, soc))

  log[[i]] <- tibble(
    timestamp = ts,
    price_eur_mwh = price,
    action = act,
    soc_mwh = soc,
    e_buy_mwh = e_buy,
    e_sell_mwh = e_sell,
    step_revenue_eur = step_rev
  )
}

results <- bind_rows(log)

# ----------------------------
# P&L
# ----------------------------
time_depr <- depr_month_eur
throughput_wear <- throughput_mwh * wear_eur_per_mwh
net_profit <- gross_revenue - time_depr - throughput_wear


# Output

cat(sprintf("Gross revenue:         €%.2f\n", gross_revenue))
cat(sprintf("Time depreciation:     €%.2f\n", time_depr))
cat(sprintf("Throughput wear:       €%.2f (rate %.2f €/MWh, throughput %.2f MWh)\n",
            throughput_wear, wear_eur_per_mwh, throughput_mwh))
cat(sprintf("Net profit:            €%.2f\n", net_profit))

