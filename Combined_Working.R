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

###EDA Part 2 - 
a