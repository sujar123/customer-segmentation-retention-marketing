# Load packages
library(completejourney)
library(tidyverse)
library(tidymodels)
library(factoextra)

# Load the project data
data(demographics)
data(transactions_sample)
data(products)

# Inspect the datasets
names(demographics)
names(transactions_sample)
names(products)

glimpse(demographics)
glimpse(transactions_sample)
glimpse(products)

# Split transactions into feature and holdout periods

feature_transactions <- transactions_sample %>%
  filter(
    transaction_timestamp >= as.POSIXct("2017-01-01"),
    transaction_timestamp < as.POSIXct("2017-10-01")
  )

holdout_transactions <- transactions_sample %>%
  filter(
    transaction_timestamp >= as.POSIXct("2017-10-01"),
    transaction_timestamp < as.POSIXct("2018-01-01")
  )

# Create one row per household using January–September behavior

customer_features <- feature_transactions %>%
  group_by(household_id) %>%
  summarise(
    frequency = n_distinct(basket_id),
    monetary = sum(sales_value, na.rm = TRUE),
    avg_basket = monetary / frequency,
    last_purchase = max(transaction_timestamp),
    product_diversity = n_distinct(product_id),
    total_quantity = sum(quantity, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    recency = as.numeric(
      as.Date("2017-10-01") - as.Date(last_purchase)
    )
  )

# Identify households that returned during October–December

returned_households <- holdout_transactions %>%
  distinct(household_id) %>%
  mutate(retained = 1)

# Add the return outcome to the household table

customer_data <- customer_features %>%
  left_join(returned_households, by = "household_id") %>%
  mutate(retained = replace_na(retained, 0))

# View the new customer-level dataset

#View(customer_data)
glimpse(customer_data)

# Check the results

nrow(feature_transactions)
nrow(holdout_transactions)

n_distinct(feature_transactions$household_id)
n_distinct(holdout_transactions$household_id)

# Show every column in each table

names(feature_transactions)
names(holdout_transactions)
names(demographics)
names(products)

# Show the columns and example values

glimpse(feature_transactions)
glimpse(holdout_transactions)
glimpse(demographics)
glimpse(products)

# Add product categories to the transaction data

feature_with_products <- feature_transactions %>%
  left_join(
    products %>%
      select(product_id, product_category, department),
    by = "product_id"
  )

# Count categories and departments for each customer

product_summary <- feature_with_products %>%
  group_by(household_id) %>%
  summarise(
    category_count = n_distinct(product_category, na.rm = TRUE),
    department_count = n_distinct(department, na.rm = TRUE),
    .groups = "drop"
  )

# Prepare household demographic information

demographics_clean <- demographics %>%
  transmute(
    household_id,
    household_size = parse_number(as.character(household_size)),
    kids_count = parse_number(as.character(kids_count))
  
  )

# Add product and demographic columns to the customer table

customer_data <- customer_data %>%
  left_join(product_summary, by = "household_id") %>%
  left_join(demographics_clean, by = "household_id")

# Check the completed table

glimpse(customer_data)
#View(customer_data)

# Prepare customer behavior variables for PCA

pca_input <- customer_data %>%
  select(
    frequency,
    monetary,
    avg_basket,
    product_diversity,
    total_quantity,
    recency,
    category_count,
    department_count
  )

# Run PCA

pca_model <- prcomp(
  pca_input,
  center = TRUE,
  scale. = TRUE
)

# View PCA results

summary(pca_model)
pca_model$rotation

# Plot the variance explained by each principal component

fviz_eig(
  pca_model,
  addlabels = TRUE
)


# Use the first four PCA scores for customer grouping

pca_scores <- as.data.frame(
  pca_model$x[, 1:4]
)

# Elbow method: compare different numbers of groups

set.seed(123)

fviz_nbclust(
  pca_scores,
  kmeans,
  method = "wss",
  k.max = 6
)

# Silhouette method: compare how well-separated the groups are

set.seed(123)

fviz_nbclust(
  pca_scores,
  kmeans,
  method = "silhouette",
  k.max = 6
)

# Create the final two customer groups

set.seed(123)

kmeans_model <- kmeans(
  pca_scores,
  centers = 2,
  nstart = 25
)

# Add each customer's group to the customer table

customer_data$cluster <- factor(kmeans_model$cluster)

# Count customers in each group

cluster_sizes <- customer_data %>%
  count(cluster) %>%
  mutate(percent = n / sum(n) * 100)

cluster_sizes

# Compare the behavior of the two groups

cluster_profiles <- customer_data %>%
  group_by(cluster) %>%
  summarise(
    customers = n(),
    avg_frequency = mean(frequency, na.rm = TRUE),
    avg_monetary = mean(monetary, na.rm = TRUE),
    avg_basket = mean(avg_basket, na.rm = TRUE),
    avg_product_diversity = mean(product_diversity, na.rm = TRUE),
    avg_recency = mean(recency, na.rm = TRUE),
    avg_category_count = mean(category_count, na.rm = TRUE),
    avg_household_size = mean(household_size, na.rm = TRUE),
    avg_kids_count = mean(kids_count, na.rm = TRUE),
    return_rate = mean(retained, na.rm = TRUE),
    .groups = "drop"
  )

cluster_profiles

print(cluster_profiles, width = Inf)

cluster_sizes


# Give the two clusters meaningful business names

customer_data <- customer_data %>%
  mutate(
    segment = case_when(
      as.character(cluster) == "1" ~
        "Occasional Lower-Value Customers",
      as.character(cluster) == "2" ~
        "High-Value Loyal Customers"
    )
  )

# Create the final segment summary

segment_summary <- customer_data %>%
  group_by(cluster, segment) %>%
  summarise(
    customers = n(),
    avg_frequency = mean(frequency, na.rm = TRUE),
    avg_monetary = mean(monetary, na.rm = TRUE),
    avg_basket = mean(avg_basket, na.rm = TRUE),
    avg_recency = mean(recency, na.rm = TRUE),
    avg_product_diversity = mean(product_diversity, na.rm = TRUE),
    avg_category_count = mean(category_count, na.rm = TRUE),
    avg_household_size = mean(household_size, na.rm = TRUE),
    avg_kids_count = mean(kids_count, na.rm = TRUE),
    return_rate = mean(retained, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    percent_of_customers = customers / sum(customers) * 100,
    marketing_action = case_when(
      segment == "Occasional Lower-Value Customers" ~
        "Use low-cost reminders, seasonal offers, and targeted promotions.",
      segment == "High-Value Loyal Customers" ~
        "Protect loyalty with personalized rewards and relevant offers."
    )
  )

# View the segment summary

print(segment_summary, width = Inf)


# Logistic regression: predict whether a customer returns

set.seed(123)

model_split <- initial_split(
  customer_data,
  prop = 0.80,
  strata = retained
)

train_data <- training(model_split)
test_data <- testing(model_split)

# Fit the logistic regression model

return_model <- glm(
  retained ~
    frequency +
    monetary +
    avg_basket +
    product_diversity +
    total_quantity +
    recency +
    category_count +
    department_count +
    cluster,
  data = train_data,
  family = binomial
)

# Model summary

summary(return_model)

# Predict return probabilities on the test data

test_results <- test_data %>%
  mutate(
    predicted_probability = predict(
      return_model,
      newdata = test_data,
      type = "response"
    ),
    predicted_class = if_else(
      predicted_probability >= 0.5,
      1,
      0
    ),
    retained = factor(retained, levels = c(0, 1)),
    predicted_class = factor(predicted_class, levels = c(0, 1))
  )

# Confusion matrix

conf_mat(
  test_results,
  truth = retained,
  estimate = predicted_class
)

# Model evaluation

accuracy(
  test_results,
  truth = retained,
  estimate = predicted_class
)

sens(
  test_results,
  truth = retained,
  estimate = predicted_class,
  event_level = "second"
)

spec(
  test_results,
  truth = retained,
  estimate = predicted_class,
  event_level = "second"
)

roc_auc(
  test_results,
  truth = retained,
  predicted_probability,
  event_level = "second"
)


conf_mat(
  test_results,
  truth = retained,
  estimate = predicted_class
)

bind_rows(
  accuracy(
    test_results,
    truth = retained,
    estimate = predicted_class
  ),
  sens(
    test_results,
    truth = retained,
    estimate = predicted_class,
    event_level = "second"
  ),
  spec(
    test_results,
    truth = retained,
    estimate = predicted_class,
    event_level = "second"
  ),
  roc_auc(
    test_results,
    truth = retained,
    predicted_probability,
    event_level = "second"
  )
)


# Predict return probabilities for all customers

customer_data$predicted_return_probability <- predict(
  return_model,
  newdata = customer_data,
  type = "response"
)

# Create the marketing budget table

budget_allocation <- customer_data %>%
  group_by(cluster, segment) %>%
  summarise(
    customers = n(),
    predicted_return_rate = mean(
      predicted_return_probability,
      na.rm = TRUE
    ),
    avg_customer_value = mean(monetary, na.rm = TRUE),
    actual_return_rate = mean(retained, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    marketing_action = case_when(
      segment == "Occasional Lower-Value Customers" ~
        "Low-cost reminders, seasonal offers, and targeted promotions.",
      segment == "High-Value Loyal Customers" ~
        "Personalized rewards and loyalty-protection offers."
    ),
    allocation = case_when(
      segment == "Occasional Lower-Value Customers" ~ 550000,
      segment == "High-Value Loyal Customers" ~ 450000
    ),
    percent_of_budget = allocation / 1000000 * 100,
    justification = case_when(
      segment == "Occasional Lower-Value Customers" ~
        "Largest growth opportunity because engagement and spending can increase.",
      segment == "High-Value Loyal Customers" ~
        "Protects highly valuable customers, but they already return frequently."
    )
  )

# View the completed budget table

print(budget_allocation, width = Inf)

# Confirm the full budget was allocated

sum(budget_allocation$allocation)

glimpse(demographics_clean)


# ============================================================
# Additional required model diagnostics
# ============================================================

# 1. Precision / positive predictive value

precision_result <- ppv(
  test_results,
  truth = retained,
  estimate = predicted_class,
  event_level = "second"
)

precision_result


# 2. Calibration table and probability plot

calibration_data <- test_results %>%
  mutate(
    probability_group = ntile(predicted_probability, 10),
    actual_return = as.numeric(as.character(retained))
  ) %>%
  group_by(probability_group) %>%
  summarise(
    average_predicted_probability = mean(
      predicted_probability,
      na.rm = TRUE
    ),
    actual_return_rate = mean(
      actual_return,
      na.rm = TRUE
    ),
    customers = n(),
    .groups = "drop"
  )

calibration_data

ggplot(
  calibration_data,
  aes(
    x = average_predicted_probability,
    y = actual_return_rate
  )
) +
  geom_point(size = 3) +
  geom_line() +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed"
  ) +
  labs(
    title = "Calibration of Predicted Return Probabilities",
    x = "Average predicted return probability",
    y = "Actual return rate"
  ) +
  theme_minimal()


# 3. Model performance by customer segment

segment_performance <- test_results %>%
  mutate(
    actual_return = as.numeric(as.character(retained)),
    predicted_return = as.numeric(as.character(predicted_class))
  ) %>%
  group_by(segment) %>%
  summarise(
    customers = n(),
    accuracy = mean(
      actual_return == predicted_return,
      na.rm = TRUE
    ),
    actual_return_rate = mean(
      actual_return,
      na.rm = TRUE
    ),
    average_predicted_probability = mean(
      predicted_probability,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

segment_performance


# 4. Compare the model with and without clusters

baseline_model <- glm(
  retained ~
    frequency +
    monetary +
    avg_basket +
    product_diversity +
    total_quantity +
    recency +
    category_count +
    department_count,
  data = train_data,
  family = binomial
)

baseline_probabilities <- predict(
  baseline_model,
  newdata = test_data,
  type = "response"
)

baseline_results <- tibble(
  retained = factor(test_data$retained, levels = c(0, 1)),
  predicted_probability = baseline_probabilities
)

cluster_model_auc <- roc_auc(
  test_results,
  truth = retained,
  predicted_probability,
  event_level = "second"
) %>%
  mutate(model = "Model with cluster")

baseline_model_auc <- roc_auc(
  baseline_results,
  truth = retained,
  predicted_probability,
  event_level = "second"
) %>%
  mutate(model = "Model without cluster")

model_comparison <- bind_rows(
  baseline_model_auc,
  cluster_model_auc
) %>%
  select(model, everything())

model_comparison


# 5. Check multicollinearity using variance inflation factors

vif_data <- train_data %>%
  select(
    frequency,
    monetary,
    avg_basket,
    product_diversity,
    total_quantity,
    recency,
    category_count,
    department_count
  ) %>%
  drop_na()

vif_results <- tibble(
  variable = names(vif_data),
  VIF = sapply(
    seq_along(vif_data),
    function(i) {
      outcome <- vif_data[[i]]
      predictors <- vif_data[-i]
      
      auxiliary_model <- lm(
        outcome ~ .,
        data = predictors
      )
      
      r_squared <- summary(auxiliary_model)$r.squared
      
      1 / (1 - r_squared)
    }
  )
)

vif_results


# 6. Check cluster stability across multiple random starts

cluster_stability <- map_dfr(
  1:10,
  function(run_number) {
    set.seed(100 + run_number)
    
    stability_model <- kmeans(
      pca_scores,
      centers = 2,
      nstart = 25
    )
    
    tibble(
      run = run_number,
      smaller_cluster = min(table(stability_model$cluster)),
      larger_cluster = max(table(stability_model$cluster)),
      total_within_cluster_variation =
        stability_model$tot.withinss
    )
  }
)

cluster_stability


# 7. Add success metrics and causal testing plan to the budget table

budget_allocation <- budget_allocation %>%
  mutate(
    success_metric =
      "Incremental return rate and incremental customer spending",
    causal_test =
      "Randomly assign customers within each segment to a marketing group or control group, then compare return rates and spending."
  )

print(budget_allocation, width = Inf)
