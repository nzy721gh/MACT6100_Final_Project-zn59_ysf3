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


## Categorical Factor 
library(ggplot2)
library(patchwork)

# Categorical variables: show the percentage of each status
plot_category <- function(variable, plot_title) {
  ggplot(
    insurance,
    aes(x = .data[[variable]], fill = factor(status))
  ) +
    geom_bar(position = "fill") +
    coord_flip() +
    scale_y_continuous(labels = scales::label_percent()) +
    labs(
      title = plot_title,
      x = NULL,
      y = "Percentage",
      fill = "Status"
    ) +
    theme_minimal()
}

category_plots <- list(
  plot_category("Year", "Status by Year"),
  plot_category("Policy_Type", "Status by Policy Type"),
  plot_category("Business_Type", "Status by Business Type"),
  plot_category("Payment_Frequency", "Status by Payment Frequency"),
  plot_category("Vehicle_Brand", "Status by Vehicle Brand"),
  plot_category("municipality_type", "Status by Municipality Type"),
  plot_category("claim_flag", "Status by Claim Flag")
)

wrap_plots(category_plots, ncol = 2)
