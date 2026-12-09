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
##
set.seed(seed)

# Remove the ID column and make the outcome a factor
model_data <- insurance %>%
  dplyr::select(-insured_id) %>%
  mutate(
    policy_status = factor(policy_status),
    year = as.numeric(year)
  )

# Hold out 2022 and 2023
test_years <- c(2022, 2023)

train_data <- model_data %>%
  filter(!year %in% test_years, !is.na(year))

test_data <- model_data %>%
  filter(year %in% test_years, !is.na(year))

# Check the split and status balance
table(train_data$policy_status)
table(test_data$policy_status)

# Use the same predictors for all models
predictors <- c(
  "policy_type",
  "business_type",
  "payment_frequency",
  "bonus_score",
  "driver_age",
  "vehicle_age",
  "fuel_type",
  "vehicle_value",
  "seats",
  "power_to_weight_ratio",
  "vehicle_brand",
  "municipality_type",
  "circulation_area"
)

# Keep only the response and selected predictors; remove incomplete rows
model_train <- train_data %>%
  dplyr::select(policy_status, all_of(predictors)) %>%
  na.omit()

model_test <- test_data %>%
  dplyr::select(policy_status, all_of(predictors)) %>%
  na.omit()

# Make sure response classes have the same order in both datasets
model_train$policy_status <- factor(
  model_train$policy_status,
  levels = c("A", "C")
)

model_test$policy_status <- factor(
  model_test$policy_status,
  levels = c("A", "C")
)

# Drop unused factor levels in training data, then align test factor levels
model_train <- droplevels(model_train)

for (variable in predictors) {
  if (is.factor(model_train[[variable]])) {
    model_test[[variable]] <- factor(
      model_test[[variable]],
      levels = levels(model_train[[variable]])
    )
  }
}

# Remove test rows with factor values not seen in training
model_test <- na.omit(model_test)

# Formula shared by formula-based models
model_formula <- as.formula(
  paste("policy_status ~", paste(predictors, collapse = " + "))
)

# Use "C" as the event class for evaluation
control <- trainControl(
  method = "none",
  classProbs = TRUE
)

evaluate_model <- function(actual, predicted, probabilities = NULL) {
  predicted <- factor(predicted, levels = c("A", "C"))
  
  cm <- confusionMatrix(
    data = predicted,
    reference = actual,
    positive = "C"
  )
  
  print(cm)
  
  if (!is.null(probabilities)) {
    roc_result <- roc(
      response = actual,
      predictor = probabilities[, "C"],
      levels = c("A", "C"),
      direction = "<"
    )
    
    cat("ROC AUC:", as.numeric(auc(roc_result)), "\n")
  }
}



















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





## Test Train
set.seed(seed)

# Remove the ID column and make the outcome a factor
model_data <- insurance %>%
  select(-insured_id) %>%
  mutate(
    policy_status = factor(policy_status),
    year = as.numeric(year)
  )

# Hold out 2022 and 2023
test_years <- c(2022, 2023)

train_data <- model_data %>%
  filter(!year %in% test_years, !is.na(year))

test_data <- model_data %>%
  filter(year %in% test_years, !is.na(year))

# Check the split and status balance
table(train_data$year)
table(test_data$year)
table(train_data$policy_status)
table(test_data$policy_status)



