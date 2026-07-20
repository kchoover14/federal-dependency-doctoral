############################# LIBRARIES
library(dplyr)    ## data wrangling
library(tidyr)    ## pivot_wider/pivot_longer for reshaping
library(ggplot2)  ## visualization
library(scales)   ## percent_format, dollar_format
library(viridis)  ## color-blind friendly palette, per plan-portfolio.md
library(stringr)  ## str_remove for field labels




############################# LOAD AND BUILD FLAGS
herd = read.csv('data/herd-post2010.csv')
herd = herd |> select(-level, -grp_label) # vars not needed/homogenous
herd = herd |> rename(tierN = new_val)

# ensure outputs/ and artifacts/ exist
if (!dir.exists("outputs")) dir.create("outputs")
if (!dir.exists("artifacts")) dir.create("artifacts")

# tier factor
herd = herd |>
  mutate(tier = factor(tierN,
                       levels = c(15, 16, 17),
                       labels = c("Tier1", "Tier2", "Tier3")))

# control label
herd = herd |>
  mutate(control = factor(control,
                          levels = c(1, 2, 3),
                          labels = c("Public", "Private", "For-profit")))

# EPSCoR flag -- time-varying by state and year, NOT institution-level
# slice_max(epscor, n=1); that approach collapses an institution's
# eligibility history to a single value and misclassifies any institution
# whose EPSCoR status changed over the window. epscor here stays a
# per-herd_year flag joined on state, so every row keeps its own
# point-in-time eligibility.
eligibleStates = list(
  '2010' = c('AL', 'AK', 'AR', 'DE', 'HI', 'ID', 'IA', 'KS', 'KY', 'LA', 'ME', 'MS', 'MT', 'NE', 'NV', 'NH', 'NM', 'ND', 'OK', 'PR', 'RI', 'SC', 'SD', 'TN', 'UT', 'VT', 'VI', 'WV', 'WY'),
  '2011' = c('AL', 'AK', 'AR', 'DE', 'HI', 'ID', 'IA', 'KS', 'KY', 'LA', 'ME', 'MS', 'MT', 'NE', 'NV', 'NH', 'NM', 'ND', 'OK', 'PR', 'RI', 'SC', 'SD', 'TN', 'UT', 'VT', 'VI', 'WV', 'WY'),
  '2012' = c('AL', 'AK', 'AR', 'DE', 'GU', 'HI', 'ID', 'IA', 'KS', 'KY', 'LA', 'ME', 'MS', 'MO', 'MT', 'NE', 'NV', 'NH', 'NM', 'ND', 'OK', 'PR', 'RI', 'SC', 'SD', 'TN', 'UT', 'VT', 'VI', 'WV', 'WY'),
  '2013' = c('AL', 'AK', 'AR', 'DE', 'GU', 'HI', 'ID', 'IA', 'KS', 'KY', 'LA', 'ME', 'MS', 'MO', 'MT', 'NE', 'NV', 'NH', 'NM', 'ND', 'OK', 'PR', 'RI', 'SC', 'SD', 'TN', 'UT', 'VT', 'VI', 'WV', 'WY'),
  '2014' = c('AL', 'AK', 'AR', 'DE', 'GU', 'HI', 'ID', 'KS', 'KY', 'LA', 'ME', 'MS', 'MO', 'MT', 'NE', 'NV', 'NH', 'NM', 'ND', 'OK', 'PR', 'RI', 'SC', 'SD', 'VT', 'VI', 'WV', 'WY'),
  '2015' = c('AL', 'AK', 'AR', 'DE', 'GU', 'HI', 'ID', 'KS', 'KY', 'LA', 'ME', 'MS', 'MO', 'MT', 'NE', 'NV', 'NH', 'NM', 'ND', 'OK', 'PR', 'RI', 'SC', 'SD', 'VT', 'VI', 'WV', 'WY'),
  '2016' = c('AL', 'AK', 'AR', 'DE', 'GU', 'HI', 'ID', 'KS', 'KY', 'LA', 'ME', 'MS', 'MT', 'NE', 'NV', 'NH', 'NM', 'ND', 'OK', 'PR', 'RI', 'SC', 'SD', 'VT', 'VI', 'WV', 'WY'),
  '2017' = c('AL', 'AK', 'AR', 'DE', 'GU', 'HI', 'ID', 'KS', 'KY', 'LA', 'ME', 'MS', 'MT', 'NE', 'NV', 'NH', 'NM', 'ND', 'OK', 'PR', 'RI', 'SC', 'SD', 'VT', 'VI', 'WV', 'WY'),
  '2018' = c('AL', 'AK', 'AR', 'DE', 'GU', 'HI', 'ID', 'KS', 'KY', 'LA', 'ME', 'MS', 'MT', 'NE', 'NV', 'NH', 'NM', 'ND', 'OK', 'PR', 'RI', 'SC', 'SD', 'VT', 'VI', 'WV', 'WY'),
  '2019' = c('AL', 'AK', 'AR', 'DE', 'GU', 'HI', 'ID', 'KS', 'KY', 'LA', 'ME', 'MS', 'MT', 'NE', 'NV', 'NH', 'ND', 'OK', 'PR', 'RI', 'SC', 'SD', 'VT', 'VI', 'WV', 'WY'),
  '2020' = c('AL', 'AK', 'AR', 'DE', 'GU', 'HI', 'ID', 'IA', 'KS', 'KY', 'LA', 'ME', 'MS', 'MT', 'NE', 'NV', 'NH', 'NM', 'ND', 'OK', 'PR', 'RI', 'SC', 'SD', 'VT', 'VI', 'WV', 'WY'),
  '2021' = c('AL', 'AK', 'AR', 'DE', 'GU', 'HI', 'ID', 'IA', 'KS', 'KY', 'LA', 'ME', 'MS', 'MT', 'NE', 'NV', 'NH', 'NM', 'ND', 'OK', 'PR', 'RI', 'SC', 'SD', 'VT', 'VI', 'WV', 'WY'),
  '2022' = c('AL', 'AK', 'AR', 'DE', 'GU', 'HI', 'ID', 'IA', 'KS', 'KY', 'LA', 'ME', 'MS', 'MT', 'NE', 'NV', 'NH', 'NM', 'ND', 'OK', 'PR', 'RI', 'SC', 'SD', 'VT', 'VI', 'WV', 'WY'),
  '2023' = c('AL', 'AK', 'AR', 'DE', 'GU', 'HI', 'ID', 'IA', 'KS', 'KY', 'LA', 'ME', 'MS', 'MT', 'NE', 'NV', 'NH', 'NM', 'ND', 'OK', 'PR', 'RI', 'SC', 'SD', 'VT', 'VI', 'WV', 'WY'),
  '2024' = c('AL', 'AK', 'AR', 'DE', 'GU', 'HI', 'ID', 'IA', 'KS', 'KY', 'LA', 'ME', 'MS', 'MT', 'NE', 'NV', 'NH', 'NM', 'ND', 'OK', 'PR', 'RI', 'SC', 'SD', 'VT', 'VI', 'WV', 'WY')
)

herd = herd |>
  mutate(epscor = mapply(function(year, state) {
    year_key = as.character(year)
    if (!year_key %in% names(eligibleStates)) return(NA)
    state %in% eligibleStates[[year_key]]
  }, herd_year, state))

# top-level fields for field x tier comparison
top_fields = c(
  "Computer and information sciences, all",
  "Engineering, all",
  "Geosciences, atmospheric sciences, and ocean sciences, all",
  "Life sciences, all",
  "Mathematics and statistics, all",
  "Non-S&E, all",
  "Other sciences, all",
  "Physical sciences, all",
  "Psychology, all",
  "Social sciences, all"
)




########################### DATA EXPLORATION
## tier composition -- institution counts by tier and by tier x cycle
herd |>
  distinct(ipeds, tierN) |>
  count(tierN)

herd |>
  distinct(ipeds, tierN, herd_carnegieCycle) |>
  group_by(herd_carnegieCycle) |>
  count(tierN)




########################### FEDERAL SHARE BY TIER, ALL DATA
## federal share by tier and year, full doctoral population
fed_share_tier = herd |>
  filter(question == "Source") |>
  group_by(tier, herd_year) |>
  summarise(
    federal = sum(data[row == "Federal government"], na.rm = TRUE),
    total   = sum(data[row == "Total"], na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(fed_share = federal / total)

fed_share_overall = herd |>
  filter(question == "Source") |>
  group_by(herd_year) |>
  summarise(
    federal = sum(data[row == "Federal government"], na.rm = TRUE),
    total   = sum(data[row == "Total"], na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(fed_share = federal / total,
         tier = factor("All Doctoral"))

fed_share_all = bind_rows(fed_share_tier, fed_share_overall)

# Federal Share of R&D Expenditures by Carnegie Doctoral Tier, 2010-2024
p_fed_share_all = ggplot(fed_share_all, aes(x = herd_year, y = fed_share,
                                            color = tier, linewidth = tier,
                                            linetype = tier)) +
  geom_line() +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     limits = c(0.35, 0.65)) +
  scale_x_continuous(breaks = seq(2010, 2024, by = 2)) +
  scale_color_manual(values = c(
    "Tier1" = viridis::viridis(3, begin = 0.2, end = 0.7)[1],
    "Tier2" = viridis::viridis(3, begin = 0.2, end = 0.7)[2],
    "Tier3" = viridis::viridis(3, begin = 0.2, end = 0.7)[3],
    "All Doctoral" = "black")) +
  scale_linewidth_manual(values = c("Tier1" = 0.8, "Tier2" = 0.8,
                                    "Tier3" = 0.8, "All Doctoral" = 1.2)) +
  scale_linetype_manual(values = c("Tier1" = "solid", "Tier2" = "solid",
                                   "Tier3" = "solid", "All Doctoral" = "dashed")) +
  labs(x = "Year", y = "Federal Share of Total R&D",
       color = NULL, linewidth = NULL, linetype = NULL,
       caption = "Source: NSF HERD Survey; Carnegie Classification.") +
  theme_minimal() +
  theme(legend.position = "bottom")
p_fed_share_all
ggsave("outputs/fed_share_by_tier.png", p_fed_share_all, width = 9, height = 5, dpi = 300)




########################### FEDERAL POOL SHARE BY TIER, ALL DATA
## each tier's share of the total doctoral federal R&D pool
total_fed_doctoral = herd |>
  filter(question == "Source") |>
  group_by(herd_year) |>
  summarise(
    total_fed_doctoral = sum(data[row == "Federal government"], na.rm = TRUE),
    .groups = "drop"
  )

fed_pool_share = herd |>
  filter(question == "Source") |>
  group_by(tier, herd_year) |>
  summarise(
    tier_fed = sum(data[row == "Federal government"], na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(total_fed_doctoral, by = "herd_year") |>
  mutate(pool_share = tier_fed / total_fed_doctoral)

# Share of Doctoral Federal R&D Pool: Tier2 and Tier3 -- removing Tier1
# shows Tier2 declining faster than Tier3
p_pool_share_t2t3 = fed_pool_share |>
  filter(tier != "Tier1") |>
  ggplot(aes(x = herd_year, y = pool_share, color = tier, linewidth = tier)) +
  geom_line() +
  scale_y_continuous(labels = scales::percent_format(accuracy = 0.1)) +
  scale_x_continuous(breaks = seq(2010, 2024, by = 2)) +
  scale_color_manual(values = c(
    "Tier2" = viridis::viridis(3, begin = 0.2, end = 0.7)[2],
    "Tier3" = viridis::viridis(3, begin = 0.2, end = 0.7)[3]
  )) +
  scale_linewidth_manual(values = c("Tier2" = 0.8, "Tier3" = 0.8)) +
  labs(x = "Year", y = "Share of Total Doctoral Federal R&D",
       color = NULL, linewidth = NULL,
       caption = "Source: NSF HERD Survey; Carnegie Classification.") +
  theme_minimal() +
  theme(legend.position = "bottom")
p_pool_share_t2t3
ggsave("outputs/pool_share_tier2_tier3.png", p_pool_share_t2t3,
       width = 9, height = 5, dpi = 300)

# Share of Doctoral Federal R&D Pool by Carnegie Tier, faceted free scale
p_pool_share_facet = ggplot(fed_pool_share, aes(x = herd_year, y = pool_share, color = tier)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~ tier, scales = "free_y") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 0.1)) +
  scale_x_continuous(breaks = seq(2010, 2024, by = 4)) +
  scale_color_manual(values = c(
    "Tier1" = viridis::viridis(3, begin = 0.2, end = 0.7)[1],
    "Tier2" = viridis::viridis(3, begin = 0.2, end = 0.7)[2],
    "Tier3" = viridis::viridis(3, begin = 0.2, end = 0.7)[3]
  )) +
  labs(x = "Year", y = "Share of Total Doctoral Federal R&D",
       color = NULL,
       caption = "Source: NSF HERD Survey; Carnegie Classification.") +
  theme_minimal() +
  theme(legend.position = "none")
p_pool_share_facet
ggsave("outputs/pool_share_by_tier_facet.png", p_pool_share_facet,
       width = 9, height = 5, dpi = 300)




########################### FIELDS BY TIER, ALL DATA
## federal share by field and tier, full population
fed_field = herd |>
  filter(question == "Federal expenditures by field and agency",
         row %in% top_fields,
         column == "Total") |>
  group_by(tier, herd_year, row) |>
  summarise(federal = sum(data, na.rm = TRUE), .groups = "drop")

nonfed_field = herd |>
  filter(question == "Nonfederal expenditures by field and source",
         row %in% top_fields,
         column == "Total") |>
  group_by(tier, herd_year, row) |>
  summarise(nonfederal = sum(data, na.rm = TRUE), .groups = "drop")

field_tier = left_join(fed_field, nonfed_field,
                       by = c("tier", "herd_year", "row")) |>
  mutate(total     = federal + nonfederal,
         fed_share = federal / total)

field_tier_summary = field_tier |>
  group_by(tier, row) |>
  summarise(mean_fed_share = mean(fed_share, na.rm = TRUE), .groups = "drop")

write.csv(field_tier_summary, "artifacts/field_tier_summary.csv", row.names = FALSE)

# Mean Federal Share of R&D by Field and Tier, average across 2010-2024
p_field_tier = field_tier_summary |>
  mutate(row = str_remove(row, ", all$")) |>
  ggplot(aes(x = mean_fed_share, y = reorder(row, mean_fed_share), color = tier)) +
  geom_point(size = 3) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_color_manual(values = c(
    "Tier1" = viridis::viridis(3, begin = 0.2, end = 0.7)[1],
    "Tier2" = viridis::viridis(3, begin = 0.2, end = 0.7)[2],
    "Tier3" = viridis::viridis(3, begin = 0.2, end = 0.7)[3]
  )) +
  labs(x = "Mean Federal Share of Field R&D", y = NULL, color = NULL,
       caption = "Source: NSF HERD Survey; Carnegie Classification.") +
  theme_minimal() +
  theme(legend.position = "bottom")
p_field_tier
ggsave("outputs/field_by_tier.png", p_field_tier, width = 9, height = 6, dpi = 300)
# Tier3 shows distinct patterns in "Other sciences" (agricultural,
# environmental, other applied fields) and "Non-S&E" (humanities, arts,
# education, business, law) relative to Tier1/Tier2.




########################### CONTROL: PUBLIC VERSUS PRIVATE
## federal and state share by control over time
control_shares = herd |>
  filter(question == "Source",
         control %in% c("Public", "Private")) |>
  group_by(control, herd_year) |>
  summarise(
    federal = sum(data[row == "Federal government"], na.rm = TRUE),
    state   = sum(data[row == "State and local government"], na.rm = TRUE),
    total   = sum(data[row == "Total"], na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    fed_share   = federal / total,
    state_share = state / total
  ) |>
  pivot_longer(cols = c(fed_share, state_share),
               names_to = "source",
               values_to = "share") |>
  mutate(source = factor(source,
                         levels = c("fed_share", "state_share"),
                         labels = c("Federal", "State & Local")))

# Federal and State Share of R&D by Institutional Control, 2010-2024
p_control_shares = ggplot(control_shares, aes(x = herd_year, y = share,
                                              color = control, linetype = source)) +
  geom_line(linewidth = 0.8) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_x_continuous(breaks = seq(2010, 2024, by = 2)) +
  scale_color_manual(values = c(
    "Public"  = viridis::viridis(2, begin = 0.2, end = 0.7)[1],
    "Private" = viridis::viridis(2, begin = 0.2, end = 0.7)[2]
  )) +
  scale_linetype_manual(values = c(
    "Federal"       = "solid",
    "State & Local" = "dashed"
  )) +
  labs(x = "Year", y = "Share of Total R&D", color = NULL, linetype = NULL,
       caption = "Source: NSF HERD Survey; Carnegie Classification.") +
  theme_minimal() +
  theme(legend.position = "bottom")
p_control_shares
ggsave("outputs/control_shares.png", p_control_shares, width = 9, height = 5, dpi = 300)
# Private: higher federal share (~70% -> ~57%), low/flat state share (~3-4%)
# Public: lower federal share (~57-53%), higher state share (~8-9%)
# both declining; private/state gap in federal funds narrows over time

## state share by tier and control
state_share_tier_control = herd |>
  filter(question == "Source", row == "State and local government") |>
  group_by(tier, control, herd_year) |>
  summarise(state_local = sum(data, na.rm = TRUE), .groups = "drop") |>
  left_join(
    herd |>
      filter(question == "Source", row == "Total") |>
      group_by(tier, control, herd_year) |>
      summarise(total = sum(data, na.rm = TRUE), .groups = "drop"),
    by = c("tier", "control", "herd_year")
  ) |>
  mutate(state_share = state_local / total)

# State & Local Share of R&D by Tier and Control, public vs private
p_state_tier_control = state_share_tier_control |>
  filter(control != "For-profit") |>
  ggplot(aes(x = herd_year, y = state_share, color = tier, linetype = control)) +
  geom_line(linewidth = 0.8) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_x_continuous(breaks = seq(2010, 2024, by = 2)) +
  scale_color_manual(values = c(
    "Tier1" = viridis::viridis(3, begin = 0.2, end = 0.7)[1],
    "Tier2" = viridis::viridis(3, begin = 0.2, end = 0.7)[2],
    "Tier3" = viridis::viridis(3, begin = 0.2, end = 0.7)[3]
  )) +
  labs(x = "Year", y = "State & Local Share of Total R&D",
       color = NULL, linetype = NULL,
       caption = "Source: NSF HERD Survey; Carnegie Classification.") +
  theme_minimal() +
  theme(legend.position = "bottom")
p_state_tier_control
ggsave("outputs/state_share_tier_control.png", p_state_tier_control,
       width = 9, height = 5, dpi = 300)




########################### EPSCOR FEDERAL SHARE BY TIER
## federal share by tier and EPSCoR status, time-varying eligibility
epscor_fedshare_tier = herd |>
  filter(question == "Source") |>
  group_by(tier, epscor, herd_year) |>
  summarise(
    federal = sum(data[row == "Federal government"], na.rm = TRUE),
    total   = sum(data[row == "Total"], na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(fed_share = federal / total, epscor = ifelse(epscor, "EPSCoR", "Non-EPSCoR"))

# Federal Share of R&D by Tier and EPSCoR Status, 2010-2024
p_epscor_fedshare_tier = ggplot(epscor_fedshare_tier, aes(x = herd_year, y = fed_share,
                                                          color = epscor, linetype = epscor)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~ tier, scales = "free_y") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_x_continuous(breaks = seq(2010, 2024, by = 4)) +
  scale_color_manual(values = c(
    "EPSCoR"     = viridis::viridis(2, begin = 0.2, end = 0.7)[1],
    "Non-EPSCoR" = viridis::viridis(2, begin = 0.2, end = 0.7)[2]
  )) +
  labs(x = "Year", y = "Federal Share of Total R&D", color = NULL, linetype = NULL,
       caption = "Source: NSF HERD Survey; Carnegie Classification.") +
  theme_minimal() +
  theme(legend.position = "bottom")
p_epscor_fedshare_tier
ggsave("outputs/epscor_fedshare_by_tier.png", p_epscor_fedshare_tier,
       width = 10, height = 5, dpi = 300)
# Tier1: EPSCoR consistently higher than Non-EPSCoR, same pattern shape.




########################### EPSCOR: STATE AND INSTITUTION VARIANCE DECOMPOSITION
## total HERD by state and year
state_herd = herd |>
  filter(question == "Source", row == "Total") |>
  group_by(state, epscor, herd_year) |>
  summarise(total = sum(data, na.rm = TRUE), .groups = "drop")

## 10-year growth by state (2010 to 2024)
state_growth = state_herd |>
  filter(herd_year %in% c(2010, 2024)) |>
  pivot_wider(names_from = herd_year, values_from = total,
              names_prefix = "y") |>
  mutate(pct_change = (y2024 - y2010) / y2010,
         epscor = ifelse(epscor, "EPSCoR", "Non-EPSCoR")) |>
  filter(!is.na(pct_change))

state_variance = state_growth |>
  group_by(epscor) |>
  summarise(
    n_states    = n(),
    mean_growth = mean(pct_change, na.rm = TRUE),
    sd_growth   = sd(pct_change, na.rm = TRUE),
    min_growth  = min(pct_change, na.rm = TRUE),
    max_growth  = max(pct_change, na.rm = TRUE),
    range       = max_growth - min_growth,
    .groups     = "drop"
  )
write.csv(state_variance, "artifacts/state_variance.csv", row.names = FALSE)

# 10-Year Change in Total HERD by State, dashed line = national mean
p_state_growth = ggplot(state_growth, aes(x = reorder(state, pct_change),
                                          y = pct_change, fill = epscor)) +
  geom_col() +
  geom_hline(yintercept = mean(state_growth$pct_change, na.rm = TRUE),
             linetype = "dashed", color = "black", linewidth = 0.8) +
  coord_flip() +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_fill_manual(values = c(
    "EPSCoR"     = viridis::viridis(2, begin = 0.2, end = 0.7)[1],
    "Non-EPSCoR" = viridis::viridis(2, begin = 0.2, end = 0.7)[2]
  )) +
  labs(x = NULL, y = "Percent Change in Total R&D", fill = NULL,
       caption = "Source: NSF HERD Survey; NSF EPSCoR eligibility records.") +
  theme_minimal() +
  theme(legend.position = "bottom")
p_state_growth
ggsave("outputs/state_growth_epscor.png", p_state_growth, width = 8, height = 9, dpi = 300)
# EPSCoR states scattered throughout the ranking, not clustered at the
# bottom. DE is a single-institution outlier at the top. TN has missing
# 2010/2024 endpoints for some institutions producing NA growth values.

## institution-level growth by EPSCoR status
inst_growth = herd |>
  filter(question == "Source", row == "Total",
         herd_year %in% c(2010, 2024)) |>
  group_by(ipeds, recent_name, state, epscor, herd_year) |>
  summarise(total = sum(data, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = herd_year, values_from = total,
              names_prefix = "y") |>
  mutate(pct_change = (y2024 - y2010) / y2010,
         epscor = ifelse(epscor, "EPSCoR", "Non-EPSCoR")) |>
  filter(!is.na(pct_change))

inst_variance = inst_growth |>
  group_by(epscor) |>
  summarise(
    n_inst      = n(),
    mean_growth = mean(pct_change, na.rm = TRUE),
    sd_growth   = sd(pct_change, na.rm = TRUE),
    min_growth  = min(pct_change, na.rm = TRUE),
    max_growth  = max(pct_change, na.rm = TRUE),
    range       = max_growth - min_growth,
    .groups     = "drop"
  )
write.csv(inst_variance, "artifacts/inst_variance.csv", row.names = FALSE)
# Institution-level variance exceeds state-level variance for both groups.
# Non-EPSCoR institutions show ~1.7x greater range and ~1.46x higher mean
# growth than EPSCoR -- the inverse of the state-level pattern, meaning
# state-level aggregation masks within-state institutional differences.

# Distribution of Institution-Level HERD Growth by EPSCoR Status
p_inst_growth_density = ggplot(inst_growth, aes(x = pct_change, fill = epscor, color = epscor)) +
  geom_density(alpha = 0.4, linewidth = 0.8) +
  geom_vline(data = inst_growth |>
               group_by(epscor) |>
               summarise(mean = mean(pct_change, na.rm = TRUE), .groups = "drop"),
             aes(xintercept = mean, color = epscor),
             linetype = "dashed", linewidth = 0.8) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_fill_manual(values = c(
    "EPSCoR"     = viridis::viridis(2, begin = 0.2, end = 0.7)[1],
    "Non-EPSCoR" = viridis::viridis(2, begin = 0.2, end = 0.7)[2]
  )) +
  scale_color_manual(values = c(
    "EPSCoR"     = viridis::viridis(2, begin = 0.2, end = 0.7)[1],
    "Non-EPSCoR" = viridis::viridis(2, begin = 0.2, end = 0.7)[2]
  )) +
  labs(x = "Percent Change in Total R&D", y = "Density", fill = NULL, color = NULL,
       caption = "Source: NSF HERD Survey; NSF EPSCoR eligibility records.") +
  theme_minimal() +
  theme(legend.position = "bottom")
p_inst_growth_density
ggsave("outputs/inst_growth_density_epscor.png", p_inst_growth_density,
       width = 8, height = 6, dpi = 300)
# Both distributions right-skewed with similar modal growth; non-EPSCoR
# has a fatter right tail of high-growth outlier institutions pulling
# non-EPSCoR state averages up. EPSCoR institutions are more tightly
# clustered with fewer extreme high-growth outliers.




############################# TIDY

# rm(list = ls())  # clear environment
# gc()             # release memory