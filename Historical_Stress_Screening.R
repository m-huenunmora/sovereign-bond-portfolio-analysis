# Exploratory screening of historical sovereign repricing episodes.
# Evaluates extreme yield movements and portfolio valuation exposure
# across selected historical stress windows.
#
# Prerequisite: Run Sovereign_Bond_Analysis.R up to and including
# Part VI, subsection a (German and French exposures), in the same R session.
# Subsequent valuation and visualization sections are not required for screening.

### ----------------- Part I: Largest historical yield increases ----------------- ####
# Screen all available dates from January 2024 onward.
screen <- yields_daily[yields_daily$date >= as.Date("2024-01-01"), ]
horizons <- c(1, 5, 20, 40)  # Trading observations

worst_moves <- do.call(rbind, lapply(c("germany", "france"), function(country) {
  do.call(rbind, lapply(tenors, function(t) {
    y <- screen[[yield_column(country, t)]]

    do.call(rbind, lapply(horizons, function(k) {
      change <- 100 * diff(y, lag = k)
      i <- which.max(change)

      data.frame(country = country, tenor = t, days = k,
                 start = screen$date[i], end = screen$date[i + k],
                 increase_bp = round(change[i], 2))
    }))
  }))
}))

print(worst_moves[order(worst_moves$country, worst_moves$tenor, worst_moves$days), ],
      row.names = FALSE)

### ----------------- Part II: Top 5 daily yield jumps -------------------------- ####

top_daily <- do.call(rbind, lapply(c("germany", "france"), function(country) {
  do.call(rbind, lapply(tenors, function(t) {
    y <- screen[[yield_column(country, t)]]
    changes <- 100 * diff(y)
    i <- head(order(changes, decreasing = TRUE), 5)

    data.frame(country = country, tenor = t, rank = 1:5,
               start = screen$date[i], end = screen$date[i + 1],
               increase_bp = round(changes[i], 2))
  }))
}))

print(top_daily, row.names = FALSE)

### ----------------- Part III: Historical stress windows and DV01 --------------- ####
# Original four windows plus other identified repricing episodes.
test_windows <- rbind(event_windows, data.frame(
  scenario = c("Tariff shock - Apr 2025", "Rate shock - Mar 2026",
               "German repricing - Aug 2026", "French repricing - Sep 2026",
               "French repricing - Oct 2026"),
  start = as.Date(c("2025-04-07", "2026-03-20", "2026-08-28",
                    "2026-09-23", "2026-10-21")),
  end = as.Date(c("2025-04-08", "2026-03-23", "2026-08-31",
                  "2026-09-24", "2026-10-22"))
))

# Aggregate country DV01 across the five maturity buckets.
dv01 <- function(country) vapply(tenors, function(t)
  sum(gf_bonds$dv01_eur[gf_bonds$country == country &
                          gf_bonds$tenor_years == t]), numeric(1))

de_dv01 <- dv01("Germany")
fr_dv01 <- dv01("France")

# Calculate country-level and spread-related valuation losses.
# Positive values = losses; negative values = gains.
rank_window <- function(i) {
  a <- yields_daily[match(test_windows$start[i], yields_daily$date), ]
  b <- yields_daily[match(test_windows$end[i], yields_daily$date), ]
  stopifnot(!anyNA(a$date), !anyNA(b$date))

  shock <- function(country) vapply(tenors, function(t)
    100 * (b[[yield_column(country, t)]] -
             a[[yield_column(country, t)]]), numeric(1))

  de <- shock("germany")
  fr <- shock("france")

  data.frame(
    scenario = test_windows$scenario[i],
    german_loss_pct = 100 * sum(de_dv01 * de) / portfolio_value,
    french_loss_pct = 100 * sum(fr_dv01 * fr) / portfolio_value,
    french_spread_loss_pct = 100 * sum(fr_dv01 * (fr - de)) / portfolio_value
  )
}

ranked <- do.call(rbind, lapply(seq_len(nrow(test_windows)), rank_window))


### ----------------- Part IV: Country-level stress rankings --------------------- ####

# German holdings, largest losses first.
print(ranked[order(-ranked$german_loss_pct),
             c("scenario", "german_loss_pct")], row.names = FALSE)

# French holdings, largest losses first.
print(ranked[order(-ranked$french_loss_pct),
             c("scenario", "french_loss_pct")], row.names = FALSE)


### ----------------- Part V: French spread-related stress ranking -------------- ####

# French losses attributable to spread widening, largest losses first.
print(ranked[order(-ranked$french_spread_loss_pct),
             c("scenario", "french_spread_loss_pct")], row.names = FALSE)

# Export screening results for Executive_Summary.Rmd.
saveRDS(list(worst_moves = worst_moves, ranked = ranked,
             test_windows = test_windows, screening_dates = range(screen$date)),
        "stress_screening_results.rds")

file.exists(c(
  "report_results.rds",
  "stress_screening_results.rds",
  "valuation_scenarios3.png",
  "Executive_Summary.Rmd"
))
