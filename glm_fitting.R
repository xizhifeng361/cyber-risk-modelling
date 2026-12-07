install.packages("dplyr", "stats", "readr")
library(dplyr)
library(stats)
library(readr)
cyber_risk <- read_csv("Enterprise_Cyber_Kill_Chain_Dataset.csv")

mean_loss = mean(cyber_risk$Financial_Loss_USD + cyber_risk$Recovery_Cost_USD, na.rm = TRUE)
cyber_risk$Timestamp = as.Date(cyber_risk$Timestamp, format = "%Y-%m-%d &H:%M:$S")
cyber_risk = cyber_risk %>% mutate(year = format(Timestamp, "%Y"))
proportion_zero_day = cyber_risk %>% group_by(year) %>% summarise(m = mean(Zero_Day))
normalise_factor = as.numeric(difftime("2026-11-07", "2026-1-1", unit = "days"))/365
attack_sources <- cyber_risk %>%
  count(year, Attack_Vector) %>%                 # one row per (year, vector)
  mutate(n = if_else(year == 2025,
                     n / normalise_factor,
                     n))
count_year = cyber_risk %>% count(year) %>% mutate(n = if_else(year == 2025,
                                                               n / normalise_factor,
                                                               n))

