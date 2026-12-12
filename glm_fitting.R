install.packages("dplyr", "stats", "readr")
library(dplyr)
library(stats)
library(readr)
cyber_risk <- read_csv("Enterprise_Cyber_Kill_Chain_Dataset.csv")

cyber_risk$Financial_Loss_USD[is.na(cyber_risk$Financial_Loss_USD)] = 0
cyber_risk$Recovery_Cost_USD[is.na(cyber_risk$Recovery_Cost_USD)] = 0

mean_loss = mean(cyber_risk$Financial_Loss_USD + cyber_risk$Recovery_Cost_USD, na.rm = FALSE)
var_loss = var(cyber_risk$Financial_Loss_USD + cyber_risk$Recovery_Cost_USD, na.rm = FALSE)
cyber_risk$Timestamp = as.Date(cyber_risk$Timestamp, format = "%Y-%m-%d &H:%M:$S")
cyber_risk = cyber_risk %>% mutate(year = format(Timestamp, "%Y"))
proportion_zero_day = cyber_risk %>% group_by(year) %>% summarise(m = mean(Zero_Day))
normalise_factor = as.numeric(difftime("2026-11-07", "2026-1-1", unit = "days"))/365
attack_sources <- cyber_risk %>%
  count(year, Attack_Vector) %>%                 # one row per (year, vector)
  mutate(n = if_else(year == 2025,
                     n / normalise_factor,
                     n))
count_year = cyber_risk %>% 
              count(year) %>% 
              mutate(n = if_else(year == 2025, n / normalise_factor, n))

n = 10000000

individual_yearly_rate = count_year$n / n
yearly_lambda = data.frame(year = count_year$year, lambda = individual_yearly_rate)

policy_count = 10000
mc_n = 1000000
alpha = 0.3
ksi = 0.2
pi = 0.1
shape = mean_loss ** 2 / var_loss
scale = var_loss / mean_loss
gamma_mean = shape * scale
baseline_total_claims = policy_count * yearly_lambda$lambda[3] * gamma_mean
premiums = pi * (1 + baseline_total_claims)


r = rpois(policy_count, yearly_lambda$lambda[3]*policy_count)
claims = c()
for (claim in r) {
  r2 = rgamma(claim, shape = shape, scale = scale)  
  
  claims = c(claims, sum(r2))
}
mean_total_claims = mean(claims)
total_premiums = mean_total_claims * (1 + pi)
prop_total_cost = mean_total_claims * ((1 - alpha) + alpha * (1 + ksi))

S = 