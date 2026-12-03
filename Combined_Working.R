###Combined_Working


###EDA Part 1 -

# Load the packages

library(tidyverse)
library(ggplot2)

# Import the dataset

insurance <- read.csv(
  "Dataset of motor insurance portfolio.csv",
  sep = ";",
  header = TRUE
)

head(insurance)

# Simplifying Insurance Data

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

# Initial inspection

dim(insurance)
names(insurance)
str(insurance)
head(insurance)

# Summary statistics

summary(insurance)

# Check for missing values

colSums(is.na(insurance))

# Check duplicated observations

sum(duplicated(insurance))

# Examine the response variable

table(insurance$policy_status)
prop.table(table(insurance$policy_status))

# Visualise the policy status

status_data <- as.data.frame(
  table(insurance$policy_status)
)

ggplot(status_data,
       aes(x = Var1, y = Freq, fill = Var1)) +
  geom_col() +
  labs(
    title = "Distribution of Motor Insurance Policy Status",
    x = "Policy Status",
    y = "Number of Policies"
  ) +
  theme_minimal()

# Visualise Variable
# Categorical Factors


# Numerical Factors

