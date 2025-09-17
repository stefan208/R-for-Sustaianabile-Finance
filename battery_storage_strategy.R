
# Battery storage P&L simulator (R) — WORKING DEMO
# - 15-min imbalance prices (synthetic demo included)
# - Respects SoC, power limit per step, and round-trip efficiency
# - Outputs gross revenue, depreciation, wear, net profit


suppressPackageStartupMessages({
  library(dplyr); library(readr); library(lubridate)
})

#  Parameters 
battery_capacity_mwh <- 1.0      # usable capacity
power_rate_mw        <- 4.0      # max charge/discharge power; 4 MW * 0.25 h = 1.0 MWh/step
dt_h                 <- 0.25     # 15-min steps
eta_rt               <- 0.90     # round-trip efficiency
eta_ch               <- sqrt(eta_rt)
eta_dis              <- sqrt(eta_rt)

investment_eur <- 120000
lifetime_years <- 10
depr_month_eur <- investment_eur / (lifetime_years * 12)  # 1000 €/month

wear_eur_per_mwh <- 0.0   # set >0 (e.g., 1.5) to include throughput wear

 Price data 
# Pattern per hour: [cheap, normal, expensive, normal] at 15-min resolution.
# This ensures values <= p25 and >= p75 exist, so the rule triggers.
n_days <- 28
n_int  <- 96 * n_days
ts0    <- ymd_hms("2024-01-01 00:00:00", tz = "UTC")
timestamps <- ts0 + minutes(15) * (0:(n_int-1))

prices_vec <- rep(40, n_int)  # baseline 40 €/MWh
prices_vec[seq(1, n_int, by=4)] <- -40   # cheap (charge)
prices_vec[seq(3, n_int, by=4)] <- 150   # expensive (discharge)

prices_df <- tibble(timestamp = timestamps, eur_per_mwh = prices_vec)


# prices_df <- read_csv("tennet_imbalance_prices.csv", show_col_types = FALSE) |>
#   mutate(timestamp = ymd_hms(timestamp, tz = "UTC")) |>
#   arrange(timestamp)

#  Decision rule 
p25 <- quantile(prices_df$eur_per_mwh, 0.25, na.rm = TRUE)
p75 <- quantile(prices_df$eur_per_mwh, 0.75, na.rm = TRUE)

decide_action <- function(price, p25, p75) {
  if (price <= p25) return("charge")     
  if (price >= p75) return("discharge")  
  return("idle")
}

# -------- Simulation --------
soc <- 0.5 * battery_capacity_mwh
max_step_energy <- power_rate_mw * dt_h

log <- vector("list", nrow(prices_df))
gross_revenue <- 0.0
throughput_mwh <- 0.0
n_charge <- 0L; n_discharge <- 0L; n_idle <- 0L

for (i in seq_len(nrow(prices_df))) {
  ts    <- prices_df$timestamp[i]
  price <- prices_df$eur_per_mwh[i]
  act   <- decide_action(price, p25, p75)

  e_buy <- 0.0; e_sell <- 0.0; step_rev <- 0.0

  if (act == "charge") {
    e_add <- min(max_step_energy, battery_capacity_mwh - soc)  # post-loss energy added to SoC
    if (e_add > 0) {
      e_bought <- e_add / eta_ch
      step_rev <- - price * e_bought         # negative price => positive revenue
      soc      <- soc + e_add
      gross_revenue   <- gross_revenue + step_rev
      throughput_mwh  <- throughput_mwh + e_bought
      e_buy <- e_bought
      n_charge <- n_charge + 1L
    } else {
      act <- "idle"; n_idle <- n_idle + 1L
    }

  } else if (act == "discharge") {
    e_out <- min(max_step_energy, soc)       # pre-loss energy taken from SoC
    if (e_out > 0) {
      e_delivered <- e_out * eta_dis
      step_rev    <-  price * e_delivered
      soc         <- soc - e_out
      gross_revenue   <- gross_revenue + step_rev
      throughput_mwh  <- throughput_mwh + e_out
      e_sell <- e_delivered
      n_discharge <- n_discharge + 1L
    } else {
      act <- "idle"; n_idle <- n_idle + 1L
    }

  } else {
    n_idle <- n_idle + 1L
  }

  soc <- max(0, min(battery_capacity_mwh, soc))

  log[[i]] <- tibble(
    timestamp        = ts,
    price_eur_mwh    = price,
    action           = act,
    soc_mwh          = soc,
    e_buy_mwh        = e_buy,
    e_sell_mwh       = e_sell,
    step_revenue_eur = step_rev
  )
}

results <- bind_rows(log)

# -------- P&L --------
time_depr       <- depr_month_eur
throughput_wear <- throughput_mwh * wear_eur_per_mwh
net_profit      <- gross_revenue - time_depr - throughput_wear

# -------- Output --------
cat(sprintf("Trades: charge=%d, discharge=%d, idle=%d\n", n_charge, n_discharge, n_idle))
cat(sprintf("Gross revenue:         €%.2f\n", gross_revenue))
cat(sprintf("Time depreciation:     €%.2f\n", time_depr))
cat(sprintf("Throughput wear:       €%.2f (rate %.2f €/MWh, throughput %.2f MWh)\n",
            throughput_wear, wear_eur_per_mwh, throughput_mwh))
cat(sprintf("Net profit:            €%.2f\n", net_profit))


