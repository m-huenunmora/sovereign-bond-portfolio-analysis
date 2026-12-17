
library(readxl); library(ggplot2); library(flextable)
### ------------------ Part I: Import data ---------------- ####

##### a. Select files ####
ishares_path <- file.choose()

tenors <- c(2, 5, 10, 15, 25)
# Select files in maturity order (2Y, 5Y, 10Y, 15Y, 25Y).
germany_paths <- setNames(replicate(length(tenors), file.choose()), tenors)
france_paths  <- setNames(replicate(length(tenors), file.choose()), tenors)

##### b. Read holdings and yield series ####
holdings_raw_2 <- readxl::read_excel(
  ishares_path, sheet = "Holdings", skip = 19, col_types = "text"
)

read_sovereign_yield <- function(path, country, tenor) {
  # French downloads may use English (comma/point) or French (semicolon/comma) CSV.
  french_csv <- country == "France" && grepl(";", readLines(path, n = 1), fixed = TRUE)
  raw <- if (french_csv) read.csv2(path, na.strings = c("", ".", "NA"), check.names = FALSE) else
    read.csv(path, na.strings = c("", ".", "NA"), check.names = FALSE)
  
  if (country == "Germany") {
    required <- c("BBK_ID", "TIME_PERIOD", "OBS_VALUE")
    expected <- paste0("BBSIS.D.I.ZAR.ZI.EUR.S1311.B.A604.R",
                       sprintf("%02d", tenor), "XX.R.A.A._Z._Z.A")
    stopifnot(all(required %in% names(raw)), all(!is.na(raw$BBK_ID) & raw$BBK_ID == expected))
    date <- raw$TIME_PERIOD
    yield <- raw$OBS_VALUE
  } else {
    required <- c("series_key", "time_period", "obs_value")
    expected <- paste0("FM.D.FR.EUR.FR2.BB.FRMOYTEC", tenor, ".HSTA")
    stopifnot(all(required %in% names(raw)), all(!is.na(raw$series_key) & raw$series_key == expected))
    date <- raw$time_period
    yield <- raw$obs_value
  }
  stopifnot(is.numeric(yield))
  data.frame(date = as.Date(date), tenor_years = tenor, yield_pct = yield)
}

load_country <- function(paths, country) {
  do.call(rbind, lapply(names(paths), function(t)
    read_sovereign_yield(paths[[t]], country, as.integer(t))))
}

germany_curve <- load_country(germany_paths, "Germany")
france_curve  <- load_country(france_paths, "France")

##### c. Import checks ####
stopifnot(all(c("Name", "Asset Class", "Market Value", "Weight (%)", "Duration", "Maturity") %in%
                names(holdings_raw_2)),
          !anyNA(germany_curve$date), !anyNA(france_curve$date))

series_coverage <- function(x, country) {
  do.call(rbind, lapply(split(x, x$tenor_years), function(y) {
    valid <- !is.na(y$yield_pct)
    stopifnot(any(valid), !anyDuplicated(y$date))
    data.frame(country = country, tenor = unique(y$tenor_years),
               first = min(y$date[valid]), last = max(y$date[valid]),
               valid_days = sum(valid))
  }))
}
print(rbind(series_coverage(germany_curve, "Germany"),
            series_coverage(france_curve, "France")), row.names = FALSE)


### ------------------ Part II: Prepare aligned yield curves ---------------- ####

# Keep the original variable names for the 10Y yields (germany_pct, france_pct).
yield_column <- function(country, tenor) if (tenor == 10) paste0(country, "_pct") else
  paste0(country, "_", tenor, "y_pct")

wide_curve <- function(curve, country) {
  x <- reshape(curve, idvar = "date", timevar = "tenor_years", direction = "wide")
  names(x)[match(paste0("yield_pct.", tenors), names(x))] <-
    vapply(tenors, function(t) yield_column(country, t), character(1))
  x
}

yields_daily <- merge(wide_curve(germany_curve, "germany"),
                      wide_curve(france_curve, "france"), by = "date")
yields_daily <- yields_daily[complete.cases(yields_daily), ]
yields_daily <- yields_daily[order(yields_daily$date), ]
rownames(yields_daily) <- NULL
stopifnot(nrow(yields_daily) > 0, !anyNA(yields_daily), !anyDuplicated(yields_daily$date))
cat("Aligned dates:", nrow(yields_daily), "from", as.character(min(yields_daily$date)),
    "to", as.character(max(yields_daily$date)), "\n")


### ------------------ Part III: French–German spreads ---------------- ####
# Spread levels in bp; individual scenario spread CHANGES are computed in Part IV.
for (t in tenors) {
  spread_name <- if (t == 10) "spread_bp" else paste0("spread_", t, "y_bp")
  yields_daily[[spread_name]] <- 100 * (
    yields_daily[[yield_column("france", t)]] - yields_daily[[yield_column("germany", t)]]
  )
}


### ------------------ Part IV: Historical yield-curve shocks ---------------- ####

##### a. Define the four selected historical windows ####
# Dates are reference closes and endpoints; broad/short 2026 windows overlap.
event_windows <- data.frame(
  scenario = c(
    "French snap election - Jun 2024",
    "German fiscal shift - Mar 2025",
    "French sovereign stress - Sep-Oct 2026",
    "French sovereign stress - Oct 2026"
  ),
  start = as.Date(c("2024-06-07", "2025-03-04", "2026-09-01", "2026-10-16")),
  end   = as.Date(c("2024-06-14", "2025-03-06", "2026-10-22", "2026-10-22"))
)

##### b. Measure shocks at all five maturities ####
shock_for_window <- function(i) {
  start <- yields_daily[match(event_windows$start[i], yields_daily$date), , drop = FALSE]
  end   <- yields_daily[match(event_windows$end[i], yields_daily$date), , drop = FALSE]
  stopifnot(!anyNA(start$date), !anyNA(end$date))
  
  shock <- function(country) vapply(tenors, function(t)
    100 * (end[[yield_column(country, t)]] - start[[yield_column(country, t)]]), numeric(1))
  de <- shock("germany")
  fr <- shock("france")
  data.frame(scenario = event_windows$scenario[i], start = event_windows$start[i],
             end = event_windows$end[i], tenor_years = tenors,
             germany_shock_bp = de, france_shock_bp = fr, spread_change_bp = fr - de)
}

all_scenario_shocks <- do.call(rbind, lapply(seq_len(nrow(event_windows)), shock_for_window))
rownames(all_scenario_shocks) <- NULL
stopifnot(nrow(all_scenario_shocks) == nrow(event_windows) * length(tenors),
          !anyNA(all_scenario_shocks))
print(all_scenario_shocks, row.names = FALSE)


### ------------------ Part V: Portfolio exposures ---------------- ####

##### a. Prepare market values and durations ####
holdings <- holdings_raw_2[!is.na(holdings_raw_2$`Asset Class`), ]
to_number <- function(x) as.numeric(gsub("[^0-9.-]", "", x))
holdings$market_value_eur <- to_number(holdings$`Market Value`)
holdings$weight_pct <- to_number(holdings$`Weight (%)`)
portfolio_value <- sum(holdings$market_value_eur)
bonds <- holdings[holdings$`Asset Class` == "Fixed Income", ]
bonds$duration_years <- to_number(bonds$Duration)
stopifnot(!anyNA(holdings$market_value_eur), !anyNA(holdings$weight_pct),
          !anyNA(bonds$duration_years), portfolio_value > 0)

##### b. Country classification and reconciliation ####
bonds$country <- "Other"
for (country in c("France", "Germany", "Italy", "Spain"))
  bonds$country[grepl(paste0("^", toupper(country)), bonds$Name)] <- country
bonds$country[bonds$`Issuer Ticker` == "DBR"] <- "Germany"
bonds$country[bonds$`Issuer Ticker` == "BTPS"] <- "Italy"

country_summary <- do.call(rbind, lapply(split(bonds, bonds$country), function(x)
  data.frame(country = x$country[1], bonds = nrow(x),
             market_value_eur = sum(x$market_value_eur),
             fund_weight_pct = 100 * sum(x$market_value_eur) / portfolio_value,
             weighted_duration = weighted.mean(x$duration_years, x$market_value_eur))))
rownames(country_summary) <- NULL
country_summary <- country_summary[order(-country_summary$market_value_eur), ]

reported <- data.frame(country = c("France", "Italy", "Germany", "Spain"),
                       reported_pct = c(23.18, 21.60, 19.52, 14.06))
reconciliation <- merge(reported, country_summary[c("country", "fund_weight_pct")],
                        by = "country", all.x = TRUE, sort = FALSE)
reconciliation$difference_pp <- reconciliation$fund_weight_pct - reconciliation$reported_pct
stopifnot(!anyNA(reconciliation$difference_pp), max(abs(reconciliation$difference_pp)) < 0.01)

print(reconciliation, row.names = FALSE, digits = 5)
print(country_summary[c("country", "bonds", "fund_weight_pct", "weighted_duration")],
      row.names = FALSE, digits = 5)


### ---------------- Part VI: Duration-based portfolio stress valuation ---------------- ####

##### a. German and French exposures ####
gf_bonds <- bonds[bonds$country %in% c("Germany", "France"), ]

# Parse maturity dates independently of system locale.
maturity_parts <- strsplit(trimws(gf_bonds$Maturity), "/", fixed = TRUE)
stopifnot(all(lengths(maturity_parts) == 3))

maturity_parts <- do.call(rbind, maturity_parts)
maturity_month <- match(tolower(substr(maturity_parts[, 2], 1, 3)), tolower(month.abb))

gf_bonds$maturity_date <- as.Date(sprintf(
  "%s-%02d-%02d", maturity_parts[, 3], maturity_month, as.integer(maturity_parts[, 1])
))

gf_bonds$remaining_years <- as.numeric(gf_bonds$maturity_date - as.Date("2026-11-27")) / 365.25

# Map remaining maturity to the five sovereign yield tenors.
gf_bonds$bucket <- cut(
  gf_bonds$remaining_years, breaks = c(0, 3, 7, 12, 20, Inf),
  labels = c("0-3Y", "3-7Y", "7-12Y", "12-20Y", "20Y+"), right = FALSE
)

gf_bonds$tenor_years <- tenors[as.integer(gf_bonds$bucket)]
gf_bonds$dv01_eur <- gf_bonds$market_value_eur * gf_bonds$duration_years / 10000

stopifnot(!anyNA(gf_bonds$maturity_date), !anyNA(gf_bonds$tenor_years),
          all(gf_bonds$remaining_years > 0))

##### b. Match historical yield shocks ####
shock_lookup <- rbind(
  data.frame(country = "Germany", all_scenario_shocks[c("scenario", "tenor_years")],
             shock_bp = all_scenario_shocks$germany_shock_bp),
  data.frame(country = "France", all_scenario_shocks[c("scenario", "tenor_years")],
             shock_bp = all_scenario_shocks$france_shock_bp)
)

valuation_detail <- merge(gf_bonds, shock_lookup, by = c("country", "tenor_years"), all.x = TRUE)

stopifnot(nrow(valuation_detail) == nrow(gf_bonds) * nrow(event_windows),
          !anyNA(valuation_detail$shock_bp))

##### c. Duration-based valuation ####
# First-order approximation; all other sovereign exposures held constant.
valuation_detail$valuation_change_eur <- -valuation_detail$dv01_eur * valuation_detail$shock_bp
valuation_detail$fund_impact_pct <- 100 * valuation_detail$valuation_change_eur / portfolio_value

##### d. Aggregate valuation contributions ####
country_results <- aggregate(
  cbind(valuation_change_eur, fund_impact_pct) ~ scenario + country,
  data = valuation_detail, FUN = sum
)

get_result <- function(country, variable) {
  x <- country_results[country_results$country == country, ]
  x[[variable]][match(event_windows$scenario, x$scenario)]
}

valuation_summary <- data.frame(
  scenario = event_windows$scenario,
  germany_pct = get_result("Germany", "fund_impact_pct"),
  france_pct = get_result("France", "fund_impact_pct"),
  germany_eur = get_result("Germany", "valuation_change_eur"),
  france_eur = get_result("France", "valuation_change_eur")
)

valuation_summary$total_pct <- valuation_summary$germany_pct + valuation_summary$france_pct
valuation_summary$total_eur <- valuation_summary$germany_eur + valuation_summary$france_eur

bucket_results <- aggregate(
  cbind(valuation_change_eur, fund_impact_pct) ~ scenario + country + bucket + tenor_years,
  data = valuation_detail, FUN = sum
)

# Reconcile maturity-level results with scenario totals.
bucket_totals <- aggregate(fund_impact_pct ~ scenario, data = bucket_results, FUN = sum)

stopifnot(isTRUE(all.equal(
  valuation_summary$total_pct,
  bucket_totals$fund_impact_pct[match(valuation_summary$scenario, bucket_totals$scenario)]
)))

print(valuation_summary[c("scenario", "germany_pct", "france_pct", "total_pct")],
      row.names = FALSE, digits = 6)

# French exposure and loss concentration during autumn 2026.
broad <- subset(valuation_summary, scenario == "French sovereign stress - Sep-Oct 2026")
peak <- subset(valuation_summary, scenario == "French sovereign stress - Oct 2026")

concentration <- c(
  french_exposure_share_pct = 100 * sum(gf_bonds$market_value_eur[
    gf_bonds$country == "France"]) / sum(gf_bonds$market_value_eur),
  french_loss_share_pct = 100 * broad$france_pct / broad$total_pct,
  peak_share_of_french_losses_pct = 100 * peak$france_pct / broad$france_pct
)
print(concentration)


### ---------------- Part VII: Final sovereign stress scenarios ---------------- ####
##### a. Historical scenarios ####
historical <- valuation_summary[c("scenario", "germany_pct", "france_pct", "total_pct")]

march <- historical[historical$scenario == "German fiscal shift - Mar 2025", , drop = FALSE]
stopifnot(nrow(march) == 1)


##### b. Hypothetical combined stress ####
# March 2025 baseline plus additional French spread widening.
france_dv01 <- aggregate(
  dv01_eur ~ tenor_years, data = gf_bonds[gf_bonds$country == "France", ], FUN = sum
)

make_combined <- function(window, label) {
  shock <- all_scenario_shocks[all_scenario_shocks$scenario == window, ]
  idx <- match(france_dv01$tenor_years, shock$tenor_years)
  stopifnot(nrow(shock) == length(tenors), !anyNA(idx))
  extra_pct <- -100 * sum(france_dv01$dv01_eur * shock$spread_change_bp[idx]) / portfolio_value
  data.frame(
    scenario = label,
    germany_pct = march$germany_pct,
    france_pct = march$france_pct + extra_pct,
    total_pct = march$total_pct + extra_pct
  )
}

combined <- rbind(
  make_combined("French sovereign stress - Sep-Oct 2026", "Joint stress - broad"),
  make_combined("French sovereign stress - Oct 2026", "Joint stress - short")
)

##### c. Final results ####
final_scenarios <- rbind(historical, combined)
rownames(final_scenarios) <- NULL

stopifnot(isTRUE(all.equal(
  final_scenarios$total_pct,
  final_scenarios$germany_pct + final_scenarios$france_pct
)))

print(final_scenarios, row.names = FALSE, digits = 6)

# German share of combined losses under joint stress.
joint_german_loss_share_pct <- setNames(
  100 * combined$germany_pct / combined$total_pct, combined$scenario)
print(joint_german_loss_share_pct)


### ---------------- Part VIII: Results visualization ---------------- ####
##### a. Graph 1: Estimated impact on fund value ####
labels_p1 <- c(
  "French snap election - Jun 2024" = "French snap election\nJun 2024",
  "German fiscal shift - Mar 2025" = "German fiscal shift\nMar 2025",
  "French sovereign stress - Sep-Oct 2026" = "French sovereign stress\nSep–Oct 2026",
  "French sovereign stress - Oct 2026" = "French stress:\nPeak Oct 2026",
  "Joint stress - broad" = "Joint stress: German fiscal shift\n+ French stress (broad)",
  "Joint stress - short" = "Joint stress: German fiscal shift\n+ French stress (peak)"
)

# Stack same-sign contributions; show opposite-sign contributions on either side of zero.
plot_values <- rbind(
  data.frame(scenario = final_scenarios$scenario, country = "Germany",
             impact = final_scenarios$germany_pct, start = 0),
  data.frame(scenario = final_scenarios$scenario, country = "France",
             impact = final_scenarios$france_pct,
             start = ifelse(final_scenarios$germany_pct * final_scenarios$france_pct > 0,
                            final_scenarios$germany_pct, 0))
)

plot_values$end <- plot_values$start + plot_values$impact
plot_values$event <- factor(labels_p1[plot_values$scenario], levels = rev(unname(labels_p1)))

# Net impact of both sovereign exposures.
net_points <- data.frame(
  event = factor(labels_p1[final_scenarios$scenario], levels = rev(unname(labels_p1))),
  net = final_scenarios$total_pct
)

# Group the four historical episodes and two hypothetical scenarios.
group_names <- c("Historical \nEpisodes", "Hypothetical \nScenarios")
joint_events <- unname(labels_p1[startsWith(names(labels_p1), "Joint stress")])

scenario_group <- function(event) {
  factor(
    ifelse(event %in% joint_events, group_names[2], group_names[1]),
    levels = group_names
  )
}

plot_values$group <- scenario_group(plot_values$event)
net_points$group <- scenario_group(net_points$event)

# The last two scenarios occupy rows 1 and 2, so the divider falls at 2.5.
divider <- data.frame(
  group = factor(group_names[1], levels = group_names),
  y = length(joint_events) + 0.5
)

p1 <- ggplot(plot_values) +
  # Give every row equal height, including the rows beside the divider.
  geom_blank(aes(y = as.numeric(event) - 0.5)) +
  geom_blank(aes(y = as.numeric(event) + 0.5)) +
  geom_hline(
    data = divider, aes(yintercept = y),
    colour = "grey55", linewidth = 0.4
  ) +
  geom_vline(xintercept = 0, linewidth = 0.4) +
  geom_rect(aes(
    xmin = pmin(start, end), xmax = pmax(start, end),
    ymin = as.numeric(event) - 0.23, ymax = as.numeric(event) + 0.23,
    fill = country
  )) +
  geom_point(
    data = net_points,
    aes(x = net, y = as.numeric(event), shape = "Net impact"),
    size = 2.8, fill = "black", colour = "white", stroke = 0.5
  ) +
  facet_grid(
    rows = vars(group),
    scales = "free_y", space = "free_y", switch = "y"
  ) +
  scale_y_continuous(
    breaks = seq_along(labels_p1),
    labels = rev(unname(labels_p1)),
    expand = expansion(mult = 0)
  ) +
  scale_fill_manual(
    name = NULL,
    breaks = c("Germany", "France"),
    values = c("Germany" = "#2474B5", "France" = "#27A789")
  ) +
  scale_shape_manual(name = NULL, values = c("Net impact" = 21)) +
  guides(
    fill = guide_legend(order = 1, nrow = 1),
    shape = guide_legend(order = 2)
  ) +
  labs(
    x = "Impact on total fund value (%)",
    y = NULL
  ) +
  theme_minimal(base_size = 11, base_family = "Times New Roman") +
  theme(
    legend.position = "bottom",
    legend.box = "horizontal",
    legend.direction = "horizontal",
    legend.spacing.x = grid::unit(4, "pt"),
    legend.text = element_text(size = 13),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    panel.spacing.y = grid::unit(0, "pt"),
    strip.placement = "outside",
    strip.text.y.left = element_text(angle = 90, face = "bold", size = 12),
    axis.text.y = element_text(size = 11),
    axis.text.x = element_text(size = 13),
    axis.title.x = element_text(size = 13),
    plot.margin = margin(10, 15, 10, 10)
  )

print(p1)
ggsave("valuation_scenarios3.png", p1, width = 11, height = 5.5, dpi = 300)


##### b. Graph 2: Sovereign yield movements by maturity ####
labels_p2 <- c(
  "French snap election - Jun 2024" = "French snap election\nJun 2024",
  "German fiscal shift - Mar 2025" = "German fiscal shift\nMar 2025",
  "French sovereign stress - Sep-Oct 2026" = "French sovereign stress\nSep–Oct 2026",
  "French sovereign stress - Oct 2026" = "French sovereign stress (peak) \nOct 2026"
)

# All four historical scenarios, across five maturities.
curve_shocks <- all_scenario_shocks

curve_plot <- rbind(
  data.frame(scenario = curve_shocks$scenario, tenor = curve_shocks$tenor_years,
             country = "Germany", shock = curve_shocks$germany_shock_bp),
  data.frame(scenario = curve_shocks$scenario, tenor = curve_shocks$tenor_years,
             country = "France", shock = curve_shocks$france_shock_bp)
)

curve_plot$event <- factor(curve_plot$scenario, levels = names(labels_p2),
                           labels = unname(labels_p2))

p2 <- ggplot(curve_plot, aes(tenor, shock, color = country)) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  facet_wrap(~event, ncol = 2) +
  scale_x_continuous(breaks = c(2, 5, 10, 15, 25)) +
  scale_color_manual(values = c("Germany" = "#2474B5", "France" = "#27A789")) +
  labs(x = "Maturity (years)", y = "Yield change (bp)", color = NULL) +
  theme_minimal(base_size = 11, base_family = "Times New Roman") +
  theme(
    legend.position = "bottom",
    legend.text = element_text(size = 11),
    legend.box.spacing = grid::unit(0, "pt"),
    legend.margin = margin(t = 0, b = 0),
    strip.text = element_text(size = 11),
    axis.text.x = element_text(size = 11),
    axis.text.y = element_text(size = 11),
    axis.title.x = element_text(size = 13, margin = margin(t = 6, b = 0)),
    axis.title.y = element_text(size = 12),
    plot.margin = margin(10, 10, 5, 10)
  )

print(p2)
ggsave("yield_curve_shocks2.png", p2, width = 10, height = 5.2, dpi = 300)

##### c. Actual ETF NAV changes during historical scenarios ####
nav_raw <- readxl::read_excel(
  ishares_path, sheet = "Historical NAVs", skip = 1,
  col_names = FALSE, col_types = "text"
)

# Parse dates independently of system locale; accepts "Sep" and "Sept".
nav_date_parts <- strsplit(trimws(nav_raw[[1]]), "/", fixed = TRUE)
nav_valid_rows <- lengths(nav_date_parts) == 3
nav_date_parts <- do.call(rbind, nav_date_parts[nav_valid_rows])

nav <- data.frame(
  date = as.Date(sprintf(
    "%s-%02d-%02d", nav_date_parts[, 3],
    match(tolower(substr(nav_date_parts[, 2], 1, 3)), tolower(month.abb)),
    as.integer(nav_date_parts[, 1])
  )),
  nav = as.numeric(nav_raw[[2]][nav_valid_rows])
)

nav <- nav[complete.cases(nav), ]
stopifnot(!anyDuplicated(nav$date))

# Part IV contains only the four historical windows.
windows_nav <- event_windows

windows_nav$nav_start <- nav$nav[match(windows_nav$start, nav$date)]
windows_nav$nav_end <- nav$nav[match(windows_nav$end, nav$date)]
stopifnot(!anyNA(windows_nav$nav_start), !anyNA(windows_nav$nav_end))

windows_nav$nav_change_pct <- 100 * (windows_nav$nav_end / windows_nav$nav_start - 1)

print(windows_nav, row.names = FALSE, digits = 5)


##### d. Table 1: Historical ETF NAV and estimated sovereign contributions ####

# Scenario order follows Part IV.
nav_comparison_scenarios <- event_windows$scenario

nav_comparison_labels <- c(
  "French snap election (Jun 7–14, 2024)",
  "German fiscal shift (Mar 4–6, 2025)",
  "French sovereign stress (Sep 1–Oct 22, 2026)",
  "French sovereign stress, short window (Oct 16–22, 2026)"
)

# Match observed NAV changes to estimated valuation contributions.
nav_comparison_nav_idx <- match(nav_comparison_scenarios, windows_nav$scenario)
nav_comparison_risk_idx <- match(nav_comparison_scenarios, valuation_summary$scenario)

stopifnot(!anyNA(nav_comparison_nav_idx), !anyNA(nav_comparison_risk_idx))

# Estimated sovereign contributions relative to observed NAV movements.
nav_move_share_pct <- setNames(
  100 * valuation_summary$total_pct[nav_comparison_risk_idx] /
    windows_nav$nav_change_pct[nav_comparison_nav_idx], nav_comparison_scenarios)
print(nav_move_share_pct)

nav_comparison_data <- data.frame(
  "Historical episode" = nav_comparison_labels,
  "Actual ETF NAV change (%)" =
    sprintf("%+.3f", windows_nav$nav_change_pct[nav_comparison_nav_idx]),
  "Estimated DE + FR impact (% of fund value)" =
    sprintf("%+.3f", valuation_summary$total_pct[nav_comparison_risk_idx]),
  check.names = FALSE
)

# Editable Word table.
nav_comparison_ft <- flextable::flextable(nav_comparison_data)
nav_comparison_ft <- flextable::theme_booktabs(nav_comparison_ft)
nav_comparison_ft <- flextable::align(nav_comparison_ft, j = 2:3,
                                      align = "right", part = "all")
nav_comparison_ft <- flextable::autofit(nav_comparison_ft)

print(nav_comparison_ft)
flextable::save_as_docx(nav_comparison_ft, path = "historical_etf_nav_comparison.docx")

# Export analytical results for Executive_Summary.Rmd.
saveRDS(list(
  country_summary = country_summary,
  final_scenarios = final_scenarios,
  concentration = concentration,
  joint_german_loss_share_pct = joint_german_loss_share_pct,
  nav_comparison_data = nav_comparison_data,
  nav_move_share_pct = nav_move_share_pct
), "report_results.rds")

