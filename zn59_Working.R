###zn59_Working

## Load the packages

library(tidyverse)
library(ggplot2)
library(dplyr)

## Inputting Dataset

insurance <- read.csv(
  "Dataset of motor insurance portfolio.csv",
  sep = ";",
  header = TRUE
)


head(insurance)

## EDA Part 2

# We linked consecutive records using insured_id and year to predict next-year cancellation from prior-year information. 
# We replaced the coverage-level claims and cost columns with claim_flag for any claim activity and total_incurred for 
# the total claim cost.

insurance <- insurance %>%
  mutate(
    claim_flag = as.integer(
      if_any(matches("_(claims|incurred)$"), ~ .x > 0)
    )
  )


insurance <- insurance %>%
  select(
    insured_id, year, policy_status,
    policy_type, business_type, payment_frequency, bonus_score,
    driver_age, vehicle_age, fuel_type, vehicle_value, seats,
    power_to_weight_ratio, vehicle_brand, municipality_type,
    circulation_area, claim_flag, total_incurred, total_premium
  )

names(insurance)

head(insurance)




