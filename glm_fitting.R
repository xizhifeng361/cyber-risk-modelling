install.packages("dplyr", "stats", "readr")
library(dplyr)
library(stats)
library(readr)
library(ggplot2)
library(tidyverse)
simulate_claims = function(policy_count, claim_lambda, shape, scale, limit){
  r = rpois(policy_count, claim_lambda)
  claims = c()
  insurer_claims = c()
  reinsurer_claims = c()
  for (claim in r) {
    r2 = rgamma(claim, shape = shape, scale = scale)  
    r2_insurer = r2
    r2_insurer[r2_insurer > limit] = limit
    r2_reinsurer = r2
    r2_reinsurer <- pmax(r2_reinsurer - limit, 0)
    claims = c(claims, sum(r2))
    insurer_claims = c(insurer_claims, sum(r2_insurer))
    reinsurer_claims = c(reinsurer_claims, sum(r2_reinsurer))
  }
  total_loss_data = data.frame(total_loss = claims, insurer_claims, reinsurer_claims)
  return(total_loss_data)
}

profit_summary = function(claims, total_premiums, alpha = 0.3, ksi = 0.1, pi = 0.1, limit = 500000) {
  mean_total_claims = mean(claims$total_loss)
  
  prop_total_cost = mean_total_claims * ((1 - alpha) + alpha * (1 + ksi))
  xol_total_cost = mean(claims$insurer_claims) + mean(claims$reinsurer_claims) * (1 + ksi)
  
  # ---- Profit rates ----------------------------------------------------------
  # Baseline: insurer keeps all claims, no reinsurance
  no_re_total_cost = mean_total_claims
  
  profit_rate_none = (total_premiums - no_re_total_cost) / total_premiums   # == pi / (1 + pi)
  profit_rate_prop = (total_premiums - prop_total_cost)    / total_premiums
  profit_rate_xol  = (total_premiums - xol_total_cost)     / total_premiums
  # Quick printout
  # ---- Data for plotting -----------------------------------------------------
  profits <- data.frame(
    Structure  = factor(c("No reinsurance", "Proportional", "XoL"),
                        levels = c("No reinsurance", "Proportional", "XoL")),
    ProfitRate = c(profit_rate_none, profit_rate_prop, profit_rate_xol)
  )
  return(profits)
}
cyber_risk <- read_csv("Enterprise_Cyber_Kill_Chain_Dataset.csv")

cyber_risk$Financial_Loss_USD[is.na(cyber_risk$Financial_Loss_USD)] = 0
cyber_risk$Recovery_Cost_USD[is.na(cyber_risk$Recovery_Cost_USD)] = 0

cyber_risk = cyber_risk %>% mutate(total_loss = Financial_Loss_USD + Recovery_Cost_USD)
mean_loss = mean(cyber_risk$total_loss[cyber_risk$total_loss > 0])

var_loss = var(cyber_risk$total_loss[cyber_risk$total_loss > 0])
cyber_risk$Timestamp = as.Date(cyber_risk$Timestamp, format = "%Y-%m-%d &H:%M:$S")
cyber_risk = cyber_risk %>% mutate(year = format(Timestamp, "%Y"))
proportion_zero_day = cyber_risk %>% group_by(year) %>% summarise(m = mean(Zero_Day))
normalise_factor = as.numeric(difftime("2026-11-07", "2026-1-1", unit = "days"))/365
# Aggregate attack vectors across ALL years -----------------------------
# Normalise the partial year BEFORE summing so the total isn't understated
attack_sources_total <- cyber_risk %>%
  count(year, Attack_Vector) %>%
  mutate(n = if_else(year == 2025, n / normalise_factor, n)) %>%
  group_by(Attack_Vector) %>%
  summarise(total = sum(n))
count_year = cyber_risk %>% 
              count(year) %>% 
              mutate(n = if_else(year == 2025, n / normalise_factor, n))

# 1. LINE: count per year -----------------------------------------------
ggplot(count_year, aes(x = year, y = n, group = 1)) +
  geom_line(linewidth = 1, colour = "steelblue") +
  geom_point(size = 3, colour = "steelblue") +
  labs(
    title = "Cyber incidents per year",
    subtitle = "2025 count normalised to full-year equivalent",
    x = "Year", y = "Count"
  ) +
  theme_minimal()

# 2. COLUMN: proportion zero-day per year -------------------------------
ggplot(proportion_zero_day, aes(x = year, y = m)) +
  geom_col(fill = "steelblue", width  = 0.7) +
  labs(
    title = "Proportion of zero-day incidents per year",
    x = "Year", y = "Mean of Zero_Day"
  ) +
  theme_minimal()

# 3. COLUMN: attack vectors per year ------------------------------------
ggplot(attack_sources_total, aes(x = Attack_Vector, y = total)) +
  geom_col(fill = "steelblue", width = 0.7) +
  labs(
    title = "Total cyber incidents by attack vector (all years)",
    subtitle = "Partial year normalised to full-year equivalent before summing",
    x = "Attack vector", y = "Total count"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
n = 10000000

individual_yearly_rate = count_year$n / n
yearly_lambda = data.frame(year = count_year$year, lambda = individual_yearly_rate)

policy_count = 10000
limit = 500000
alpha = 0.3
ksi = 0.2
pi = 0.1
shape = mean_loss ** 2 / var_loss
scale = var_loss / mean_loss
gamma_mean = shape * scale

claims = simulate_claims(policy_count, yearly_lambda$lambda[3]*policy_count, shape, scale, limit)
baseline_premiums = mean(claims$total_loss) * (1 + pi)


profit_df = profit_summary(claims, baseline_premiums)

mod_lambda = yearly_lambda$lambda[3] * 1.2

mod_claims = simulate_claims(policy_count, mod_lambda * policy_count, shape, scale, limit)
mod_profits = profit_summary(mod_claims, baseline_premiums)

# ---- Stack baseline + modified into one data frame -------------------------
profit_df$Scenario      <- "Baseline"
mod_profits$Scenario    <- "Increased frequency (λ × 1.2)"

profit_compare <- rbind(profit_df, mod_profits)

# Keep bar order stable
profit_compare$Scenario <- factor(
  profit_compare$Scenario,
  levels = c("Baseline", "Increased frequency (λ × 1.2)")
)

# Reference line = no-reinsurance profit rate (same under both scenarios)
profit_rate_none <- profit_df$ProfitRate[profit_df$Structure == "No reinsurance"]

# ---- Grouped column chart --------------------------------------------------
ggplot(profit_compare,
       aes(x = Structure, y = ProfitRate, fill = Scenario)) +
  geom_col(position = position_dodge(width = 0.75),
           width = 0.7) +
  geom_hline(yintercept = 0, colour = "grey30") +
  geom_hline(yintercept = profit_rate_none,
             linetype = "dashed", colour = "grey50") +
  geom_text(aes(label = round(ProfitRate, 4),
                group = Scenario),
            position = position_dodge(width = 0.75),
            vjust = ifelse(profit_compare$ProfitRate >= 0, -0.5, 1.3),
            size = 3.5) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.12))) +
  scale_fill_manual(values = c(Baseline = "#4C72B0",
                               `Increased frequency (λ × 1.2)` = "#DD8452")) +
  labs(
    title    = "Profit Rate by Reinsurance Structure",
    subtitle = "Baseline vs. 20% higher claim frequency. Dashed line = no-reinsurance profit rate.",
    x        = "Reinsurance Structure",
    y        = "Profit Rate",
    fill     = "Scenario"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))
alphas = seq(0, 1, 0.01)
limits = seq(0, 1000000, (1000000)/100)
profit_simulation = list()

for (i in seq(1,101)) {
  sim_claims = simulate_claims(policy_count, yearly_lambda$lambda[3] * policy_count, shape, scale, limits[i])
  prof = profit_summary(sim_claims, baseline_premiums, alphas[i], ksi, pi, limits[i])
  profit_simulation[[i]] = prof$ProfitRate
}

profit_simulation_df = as.data.frame(do.call(rbind, profit_simulation))
colnames(profit_simulation_df) = c("No reinsurance", "Proportional", "XoL")

profit_long <- profit_simulation_df %>%
  mutate(Sim = row_number()) %>%
  pivot_longer(-Sim, names_to = "Structure", values_to = "ProfitRate") %>%
  filter(Structure != "No reinsurance") %>%
  mutate(
    Structure = factor(Structure, levels = c("Proportional", "XoL")),
    # alpha for Proportional, limit for XoL — indexed by the same Sim
    x_val = if_else(Structure == "Proportional", alphas[Sim], limits[Sim])
  )

# Fixed x-range so panels are directly comparable
x_lim <- range(profit_long$ProfitRate)

ggplot(profit_long, aes(x = x_val, y = ProfitRate, colour = Structure)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_line(linewidth = 0.8, show.legend = FALSE) +
  facet_wrap(~ Structure, nrow = 1, scales = "free_x") +
  scale_colour_manual(values = c("Proportional" = "#DD8452",
                                 "XoL"          = "#55A868")) +
  labs(
    title = "Profit Rate vs Reinsurance Parameter",
    x     = "Parameter value (alpha for Proportional; XoL limit)",
    y     = "Profit Rate"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        strip.text  = element_text(face = "bold"))

surplus_baseline = ifelse(baseline_premiums - claims$total_loss >= 0, TRUE, FALSE)
baseline_ruin = mean(surplus_baseline)

surplus_xol = ifelse(baseline_premiums - claims$insurer_claims >= 0, TRUE, FALSE)
xol_ruin = mean(surplus_xol)

surplus_prop = ifelse(baseline_premiums - claims$total_loss * (1 - alpha) >= 0, TRUE, FALSE)
prop_ruin = mean(surplus_prop)