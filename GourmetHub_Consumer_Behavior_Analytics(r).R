# ==========================================================
# Consumer Behavior Analytics - GourmetHub Market Case
# Student Name: Kandula Hari Priya

# ==========================================================

# 1. Project Introduction

# This project examines consumer purchasing behavior,
# spending patterns and marketing campaign responses
# to support GourmetHub Market's business decisions.

# 2. Business and Analytics Goals

# Business problems: uniform promotions may overlook differences in
# customer value; broad campaign targeting may waste contacts; and
# purchasing activity is difficult to estimate from customer records.

# 2.1 Consumer Segmentation

# Identifying meaningful consumer groups to support
# targeted marketing offers. Evaluating the segments
# using silhouette scores, group sizes, average spending
# and campaign acceptance rates.

# 2.2 Campaign Targeting

# Identifying consumers who are more likely to accept
# marketing campaigns. Evaluating predictive performance
# using precision, recall, F1 score, ROC-AUC and comparison
# with the majority-class baseline.
# Measuring actual campaign improvement through acceptance
# rates compared with a control group in future campaigns.

# 2.3 Purchasing Engagement

# Estimating consumer purchasing activity and identifying
# factors associated with purchase volume. Evaluating
# prediction errors using MAE and RMSE against the baseline.
# Measuring actual business improvement through changes
# in purchases per consumer in future marketing trials.

options(repos = c(CRAN = "https://cloud.r-project.org"))

required_packages <- c(
  "cluster", "brglm2", "car", "pROC", "MASS"
)

for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}

# carData is installed automatically if needed by car; it does not
# supply consumer records for this project.

# Importing the original consumer dataset to examine
# consumer characteristics and purchasing behavior.

# The CSV must be in the current R working directory.
if (!file.exists("Consumer_Data.csv")) {
  stop("Consumer_Data.csv was not found. Set the working directory to the folder containing the dataset.")
}

consumer_data <- read.csv("Consumer_Data.csv", stringsAsFactors = FALSE)


# ==========================================================
# 3. Data Preprocessing
# ==========================================================

# 3.1 Dataset Description

# Verifying the size of the original consumer dataset
# before making any preprocessing decisions.

print(dim(consumer_data))


# 3.2 Attribute Description

# Reviewing the available consumer attributes relevant
# to segmentation, campaign targeting and purchasing activity.

print(names(consumer_data))


# 3.3 Initial Data Exploration

# Examining data types and summary statistics to identify
# missing information, unusual observations and potential
# data quality issues.

str(consumer_data)

print(summary(consumer_data))

# 3.4 Missing Value Treatment

# Examining missing values to determine which consumer
# attributes require treatment and how much of the
# dataset is affected.

print(colSums(is.na(consumer_data)))

print(sum(is.na(consumer_data)))

missing_income_percentage <- sum(is.na(consumer_data$Income)) /
  nrow(consumer_data) * 100

print(missing_income_percentage)

# Preserving the original consumer dataset and creating
# a separate copy for preprocessing.

clean_data <- consumer_data

# Using median income to retain consumer records while
# minimizing the influence of extreme income values
# on the replacement value.

median_income <- median(clean_data$Income, na.rm = TRUE)

print(median_income)

clean_data$Income[is.na(clean_data$Income)] <- median_income

# Verifying that missing income values have been treated
# without removing any consumer records.

print(colSums(is.na(clean_data)))

print(sum(is.na(clean_data)))

print(dim(clean_data))

# 3.5 Duplicate Record Analysis

# Checking for repeated consumer records and consumer IDs
# to prevent duplicate observations from influencing
# spending patterns, campaign results and model development.

duplicate_rows <- sum(duplicated(clean_data))

print(duplicate_rows)

duplicate_ids <- sum(duplicated(clean_data$ID))

print(duplicate_ids)

# 3.6 Data Type Conversion

# Converting customer enrollment dates into a consistent
# date format to support customer tenure calculations
# during feature engineering.

clean_data$Dt_Customer <- as.Date(
  clean_data$Dt_Customer,
  format = "%d-%m-%Y"
)

# Verifying the converted data type and checking whether
# any enrollment dates became missing during conversion.

print(class(clean_data$Dt_Customer))

print(head(clean_data$Dt_Customer))

print(sum(is.na(clean_data$Dt_Customer)))

print(dim(clean_data))

# 3.7 Outlier Detection and Treatment

# Preserving the dataset before outlier treatment
# to evaluate how removing unusual observations
# affects the analytical results.

before_outlier_data <- clean_data

# Examining income distribution using the interquartile
# range method to identify unusually low or high values.

income_q1 <- quantile(clean_data$Income, 0.25)

income_q3 <- quantile(clean_data$Income, 0.75)

income_iqr <- income_q3 - income_q1

income_lower_bound <- income_q1 - 1.5 * income_iqr

income_upper_bound <- income_q3 + 1.5 * income_iqr

print(income_q1)

print(income_q3)

print(income_iqr)

print(income_lower_bound)

print(income_upper_bound)

# Identifying income observations outside the calculated
# boundaries for further investigation.

income_outliers <- boxplot.stats(clean_data$Income)$out

print(income_outliers)

print(length(income_outliers))

boxplot(clean_data$Income,
        main = "Income Distribution and Outliers",
        ylab = "Income",
        col = "lightblue")

# Investigating the highest income observation to
# determine whether its purchasing behavior supports
# retaining it in the consumer analysis.

highest_income_record <- clean_data[
  clean_data$Income == max(clean_data$Income),
]

print(highest_income_record)

# Comparing the highest income with the next highest
# income to understand the extent of the unusual value.

sorted_income <- sort(clean_data$Income, decreasing = TRUE)

print(head(sorted_income, 8))

income_ratio <- sorted_income[1] / sorted_income[2]

print(income_ratio)

# Examining the total product spending of the consumer
# with the exceptionally high income.

highest_income_spending <- sum(highest_income_record[, c(
  "MntWines",
  "MntFruits",
  "MntMeatProducts",
  "MntFishProducts",
  "MntSweetProducts",
  "MntGoldProds"
)])

print(highest_income_spending)

# Examining birth year distribution to identify unusual
# consumer ages that may affect demographic analysis
# and model development.

birth_q1 <- quantile(clean_data$Year_Birth, 0.25)

birth_q3 <- quantile(clean_data$Year_Birth, 0.75)

birth_iqr <- birth_q3 - birth_q1

birth_lower_bound <- birth_q1 - 1.5 * birth_iqr

birth_upper_bound <- birth_q3 + 1.5 * birth_iqr

print(birth_q1)

print(birth_q3)

print(birth_iqr)

print(birth_lower_bound)

print(birth_upper_bound)

# Identifying unusual birth years for further investigation.

birth_outliers <- boxplot.stats(clean_data$Year_Birth)$out

print(birth_outliers)

print(length(birth_outliers))

# Reviewing the consumer records associated with
# unusually early birth years.

birth_outlier_records <- clean_data[
  clean_data$Year_Birth %in% birth_outliers,
]

print(birth_outlier_records)

# Using 2014 as a historical reference year to assess
# the approximate ages associated with these birth years.

print(max(clean_data$Dt_Customer))

birth_outlier_ages <- data.frame(
  ID = birth_outlier_records$ID,
  Year_Birth = birth_outlier_records$Year_Birth,
  Approximate_Age = 2014 - birth_outlier_records$Year_Birth
)

print(birth_outlier_ages)

# Preparing alternative datasets to evaluate the influence
# of exceptional income and birth year observations
# before making the final removal decision.

without_income_outlier <- before_outlier_data[
  before_outlier_data$Income != 666666,
]

without_all_outliers <- without_income_outlier[
  !without_income_outlier$Year_Birth %in% birth_outliers,
]

# Comparing the number of consumer records retained
# under each outlier treatment scenario.

print(dim(before_outlier_data))

print(dim(without_income_outlier))

print(dim(without_all_outliers))

# Calculating total product spending consistently across
# all three datasets to assess changes in the relationship
# between consumer income and purchasing behavior.

spending_columns <- c(
  "MntWines",
  "MntFruits",
  "MntMeatProducts",
  "MntFishProducts",
  "MntSweetProducts",
  "MntGoldProds"
)

spending_before <- rowSums(
  before_outlier_data[, spending_columns]
)

spending_without_income <- rowSums(
  without_income_outlier[, spending_columns]
)

spending_without_all <- rowSums(
  without_all_outliers[, spending_columns]
)

# Comparing income distribution, purchasing behavior
# and campaign acceptance to determine whether the
# exceptional records influence the business findings.

outlier_comparison <- data.frame(
  Scenario = c(
    "Before Removal",
    "Without Extreme Income",
    "Without Four Records"
  ),

  Records = c(
    nrow(before_outlier_data),
    nrow(without_income_outlier),
    nrow(without_all_outliers)
  ),

  Mean_Income = c(
    mean(before_outlier_data$Income),
    mean(without_income_outlier$Income),
    mean(without_all_outliers$Income)
  ),

  Median_Income = c(
    median(before_outlier_data$Income),
    median(without_income_outlier$Income),
    median(without_all_outliers$Income)
  ),

  Income_SD = c(
    sd(before_outlier_data$Income),
    sd(without_income_outlier$Income),
    sd(without_all_outliers$Income)
  ),

  Mean_Spending = c(
    mean(spending_before),
    mean(spending_without_income),
    mean(spending_without_all)
  ),

  Income_Spending_Correlation = c(
    cor(before_outlier_data$Income, spending_before),
    cor(without_income_outlier$Income,
        spending_without_income),
    cor(without_all_outliers$Income,
        spending_without_all)
  ),

  Campaign_Response_Percentage = c(
    mean(before_outlier_data$Response) * 100,
    mean(without_income_outlier$Response) * 100,
    mean(without_all_outliers$Response) * 100
  )
)

print(outlier_comparison, digits = 7)

# Retaining the seven other high-income observations
# because their income values are less exceptional
# and there is insufficient evidence to exclude them.

# Excluding the exceptional income record because of
# its substantial influence on income variability
# and the income-spending relationship.

# Excluding three unusual birth year records because
# their approximate ages raise concerns about the
# reliability of demographic information.

clean_data <- without_all_outliers

# Verifying the final dataset and determining the
# proportion of consumer records retained.

removed_records <- nrow(before_outlier_data) -
  nrow(clean_data)

retained_percentage <- nrow(clean_data) /
  nrow(before_outlier_data) * 100

removed_percentage <- removed_records /
  nrow(before_outlier_data) * 100

print(removed_records)

print(retained_percentage)

print(removed_percentage)

print(dim(clean_data))

print(summary(clean_data$Income))

print(range(clean_data$Year_Birth))

print(sum(is.na(clean_data)))

# 3.8 Zero Value Analysis

# Examining zero values in numerical attributes to
# distinguish meaningful consumer behavior from
# potential data quality concerns.

numeric_data <- clean_data[
  sapply(clean_data, is.numeric)
]

zero_counts <- colSums(numeric_data == 0)

print(zero_counts)

# Retaining meaningful zero values because they represent
# actual household characteristics, purchasing behavior
# and campaign participation.

# ==========================================================
# 3.9 Exploratory Data Analysis
# ==========================================================

# 3.9.1 Product Spending

# Examining spending across product categories to identify
# major revenue contributors and opportunities for
# product promotions and targeted marketing.

product_spending <- colSums(
  clean_data[, spending_columns]
)

print(product_spending)

# Comparing the contribution of each product category
# to overall consumer spending.

product_spending_percentage <- product_spending /
  sum(product_spending) * 100

print(round(product_spending_percentage, 2))

# Visualizing product spending to identify categories
# with higher and lower consumer demand.

barplot(
  product_spending,
  names.arg = c("Wine", "Fruits", "Meat",
                "Fish", "Sweets", "Gold"),
  main = "Total Spending by Product Category",
  xlab = "Product Category",
  ylab = "Total Spending",
  col = "steelblue"
)

# 3.9.2 Income and Total Spending

# Combining spending across all six product categories
# to measure overall consumer purchasing expenditure.

total_spending <- rowSums(
  clean_data[, spending_columns]
)

print(summary(total_spending))

# Examining the relationship between consumer income
# and total spending to identify opportunities for
# targeted marketing and consumer segmentation.

income_spending_correlation <- cor(
  clean_data$Income,
  total_spending
)

print(income_spending_correlation)

# Visualizing the relationship between consumer income
# and total product spending.

plot(
  clean_data$Income,
  total_spending,
  main = "Income and Total Consumer Spending",
  xlab = "Consumer Income",
  ylab = "Total Spending",
  pch = 19,
  col = "steelblue"
)

# Identifying consumer income groups using the median
# and upper quartile to support targeted marketing
# recommendations based on purchasing behavior.

income_median <- median(clean_data$Income)

income_upper_quartile <- quantile(clean_data$Income, 0.75)

print(income_median)

print(income_upper_quartile)

income_group <- ifelse(
  clean_data$Income <= income_median,
  "Lower Income",
  ifelse(
    clean_data$Income <= income_upper_quartile,
    "Middle Income",
    "Higher Income"
  )
)

# Examining the number of consumers in each income
# group to understand the size of potential target markets.

print(table(income_group))

# Comparing average spending and campaign acceptance
# across income groups to identify suitable marketing
# opportunities.

income_group_analysis <- aggregate(
  cbind(
    Total_Spending = total_spending,
    Campaign_Response = clean_data$Response
  ) ~ income_group,
  FUN = mean
)

income_group_analysis$Campaign_Response <-
  income_group_analysis$Campaign_Response * 100

print(income_group_analysis)

# 3.9.3 Campaign Acceptance

# Comparing historical campaign acceptance rates to
# identify differences in consumer responsiveness
# and opportunities to improve future campaign targeting.

campaign_rates <- colMeans(
  clean_data[, c(
    "AcceptedCmp1",
    "AcceptedCmp2",
    "AcceptedCmp3",
    "AcceptedCmp4",
    "AcceptedCmp5",
    "Response"
  )]
) * 100

print(round(campaign_rates, 2))

# Visualizing campaign acceptance rates to identify
# campaigns with higher and lower consumer participation.

barplot(
  campaign_rates,
  names.arg = c(
    "Campaign 1",
    "Campaign 2",
    "Campaign 3",
    "Campaign 4",
    "Campaign 5",
    "Latest"
  ),
  main = "Campaign Acceptance Rates",
  xlab = "Marketing Campaign",
  ylab = "Acceptance Rate (%)",
  col = "steelblue",
  ylim = c(0, 20),
  cex.names = 0.8
)

# 3.9.4 Consumer Characteristics and Campaign Acceptance

# Comparing the income of consumers who accepted
# and did not accept the latest campaign to identify
# potential differences in consumer characteristics.

print(aggregate(
  Income ~ Response,
  data = clean_data,
  FUN = mean
))

# Examining differences in total product spending
# to determine whether campaign acceptance is
# associated with historical purchasing expenditure.

print(aggregate(
  total_spending ~ clean_data$Response,
  FUN = mean
))

# Comparing purchase recency to understand whether
# recently active consumers are more responsive
# to marketing campaigns.

print(aggregate(
  Recency ~ Response,
  data = clean_data,
  FUN = mean
))

# 3.9.5 Purchasing Channel Analysis

# Examining purchasing activity across web, catalog
# and store channels to identify consumer preferences
# and opportunities for channel-specific marketing.

channel_purchases <- colSums(
  clean_data[, c(
    "NumWebPurchases",
    "NumCatalogPurchases",
    "NumStorePurchases"
  )]
)

print(channel_purchases)

# Calculating the contribution of each purchasing
# channel to overall consumer purchasing activity.

channel_percentage <- channel_purchases /
  sum(channel_purchases) * 100

print(round(channel_percentage, 2))

# Visualizing purchasing channel usage to support
# channel-specific marketing decisions.

barplot(
  channel_percentage,
  names.arg = c("Web", "Catalog", "Store"),
  main = "Purchase Distribution by Channel",
  xlab = "Purchasing Channel",
  ylab = "Purchase Percentage (%)",
  col = "steelblue",
  ylim = c(0, 50)
)

# ==========================================================
# 4. Predictor Analysis and Relevancy
# ==========================================================

# 4.1 Identification of Constant Variables

# Examining the variation in consumer attributes to
# identify variables that cannot distinguish consumers
# or contribute useful information to model development.

unique_counts <- sapply(
  clean_data,
  function(x) length(unique(x))
)

print(unique_counts)

# Identifying attributes that contain the same value
# across all consumer records.

constant_variables <- unique_counts[unique_counts == 1]

print(constant_variables)

# 4.2 Correlation Analysis of Predictors

# Selecting numerical attributes to examine relationships
# between consumer characteristics and purchasing behavior.

predictor_data <- clean_data[
  sapply(clean_data, is.numeric)
]

# Excluding the consumer identifier, constant variables
# and campaign response outcome to focus on relationships
# between potential predictors.

predictor_data <- predictor_data[
  , !names(predictor_data) %in% c(
    "ID",
    "Z_CostContact",
    "Z_Revenue",
    "Response"
  )
]

# Examining the strength and direction of relationships
# between numerical predictors to identify potential
# redundancy before model development.

correlation_matrix <- cor(predictor_data)

print(round(correlation_matrix, 2))

print(dim(correlation_matrix))

# Visualizing relationships among the core numerical
# predictors to identify patterns in consumer spending,
# purchasing activity and household characteristics.

core_predictors <- clean_data[, c(
  "Income", "Recency",
  "MntWines", "MntFruits",
  "MntMeatProducts", "MntFishProducts",
  "MntSweetProducts", "MntGoldProds",
  "NumDealsPurchases", "NumWebPurchases",
  "NumCatalogPurchases", "NumStorePurchases",
  "NumWebVisitsMonth", "Kidhome", "Teenhome"
)]

colnames(core_predictors) <- c(
  "Income", "Recency", "Wine", "Fruit",
  "Meat", "Fish", "Sweets", "Gold",
  "Deals", "Web buys", "Catalog buys",
  "Store buys", "Web visits", "Kids", "Teens"
)

core_correlation <- cor(core_predictors)

# Presenting the correlation patterns with readable
# variable labels to support predictor interpretation.

original_graph_parameters <- par(no.readonly = TRUE)

par(mar = c(8, 2, 3, 9))

image(
  1:ncol(core_correlation),
  1:nrow(core_correlation),
  core_correlation,
  col = colorRampPalette(
    c("blue", "white", "red")
  )(200),
  zlim = c(-1, 1),
  axes = FALSE,
  xlab = "",
  ylab = "",
  main = "Correlation Heatmap of Numeric Variables",
  cex.main = 1.3
)

axis(
  1,
  at = 1:ncol(core_correlation),
  labels = colnames(core_correlation),
  las = 2,
  tick = FALSE,
  cex.axis = 0.85
)

axis(
  4,
  at = 1:nrow(core_correlation),
  labels = rownames(core_correlation),
  las = 1,
  tick = FALSE,
  cex.axis = 0.85
)

par(original_graph_parameters)
# 4.3 Predictor Relevancy for Campaign Response

# Examining the relationship between potential numerical
# predictors and campaign acceptance to identify consumer
# characteristics and purchasing behaviors relevant
# to campaign response classification.

response_correlation <- cor(
  predictor_data,
  clean_data$Response
)

# Comparing predictor relationships with campaign
# response to support preliminary variable selection.

print(sort(
  round(response_correlation[, 1], 3),
  decreasing = TRUE
))

# 4.4 Predictor Relevancy for Regression

# Combining purchases across web, catalog and store
# channels to measure overall consumer purchasing activity.

total_purchases <- clean_data$NumWebPurchases +
  clean_data$NumCatalogPurchases +
  clean_data$NumStorePurchases

print(summary(total_purchases))

# Examining consumer characteristics and browsing
# behavior to identify potential predictors of
# overall purchasing activity.

regression_predictors <- clean_data[, c(
  "Income",
  "Year_Birth",
  "Kidhome",
  "Teenhome",
  "Recency",
  "NumWebVisitsMonth"
)]

purchase_correlation <- cor(
  regression_predictors,
  total_purchases
)

print(round(purchase_correlation, 3))

# 4.5 Variable Selection for Consumer Segmentation

# Selecting consumer characteristics and purchasing
# behavior measures to identify meaningful consumer
# groups for targeted marketing strategies.

clustering_data <- data.frame(
  Income = clean_data$Income,
  Total_Spending = total_spending,
  Total_Purchases = total_purchases,
  Recency = clean_data$Recency,
  Kidhome = clean_data$Kidhome,
  Teenhome = clean_data$Teenhome,
  Web_Visits = clean_data$NumWebVisitsMonth
)

# Examining the distribution of selected variables
# to understand differences in consumer behavior
# before developing consumer segments.

print(summary(clustering_data))

# Examining relationships between selected variables
# to identify overlapping information that may
# influence consumer segmentation.

print(round(cor(clustering_data), 2))

print(dim(clustering_data))

# ==========================================================
# 5. Dimension Reduction
# ==========================================================

# 5.1 Assessment of Highly Correlated Variables

# Examining the original numerical predictors for
# strong relationships that may indicate redundant
# information during model development.

high_corr <- which(
  abs(correlation_matrix) >= 0.80 &
    upper.tri(correlation_matrix),
  arr.ind = TRUE
)

high_correlation_pairs <- data.frame(
  Variable1 = rownames(correlation_matrix)[high_corr[, 1]],
  Variable2 = colnames(correlation_matrix)[high_corr[, 2]],
  Correlation = correlation_matrix[high_corr]
)

print(high_correlation_pairs)

print(nrow(high_correlation_pairs))

# 5.2 Dimension Reduction and PCA Decision

# Examining relationships between the preliminary
# segmentation variables to identify overlapping
# information introduced through aggregation.

clustering_correlation <- cor(clustering_data)

print(round(clustering_correlation, 2))

high_cluster_corr <- which(
  abs(clustering_correlation) >= 0.80 &
    upper.tri(clustering_correlation),
  arr.ind = TRUE
)

high_clustering_pairs <- data.frame(
  Variable1 = rownames(clustering_correlation)[
    high_cluster_corr[, 1]
  ],
  Variable2 = colnames(clustering_correlation)[
    high_cluster_corr[, 2]
  ],
  Correlation = clustering_correlation[high_cluster_corr]
)

print(high_clustering_pairs)

# Assessing whether a smaller number of principal
# components can retain sufficient information from
# the preliminary consumer segmentation variables.

pca_assessment <- prcomp(
  clustering_data,
  center = TRUE,
  scale. = TRUE
)

# Measuring the information retained by individual
# components and their combined contribution to
# the overall variation in consumer characteristics.

explained_variance <- pca_assessment$sdev^2 /
  sum(pca_assessment$sdev^2)

cumulative_variance <- cumsum(explained_variance)

pca_variance_summary <- data.frame(
  Component = paste0("PC", 1:length(explained_variance)),
  Explained_Variance = round(explained_variance * 100, 2),
  Cumulative_Variance = round(cumulative_variance * 100, 2)
)

print(pca_variance_summary)

# Identifying the number of components required
# to retain 80%, 90% and 95% of the total variation.

print(which(cumulative_variance >= 0.80)[1])

print(which(cumulative_variance >= 0.90)[1])

print(which(cumulative_variance >= 0.95)[1])

# 5.3 Final Dataset Summary

# Verifying the completeness and consistency of the
# cleaned consumer dataset before feature engineering
# and subsequent model development.

print(dim(clean_data))

print(sum(is.na(clean_data)))

print(sum(duplicated(clean_data)))

print(sum(duplicated(clean_data$ID)))

print(class(clean_data$Dt_Customer))

# Summarizing the impact of preprocessing on
# the original consumer dataset.

preprocessing_summary <- data.frame(
  Original_Records = nrow(consumer_data),
  Cleaned_Records = nrow(clean_data),
  Original_Variables = ncol(consumer_data),
  Cleaned_Variables = ncol(clean_data),
  Income_Values_Imputed = sum(is.na(consumer_data$Income)),
  Records_Removed = nrow(consumer_data) - nrow(clean_data),
  Records_Retained_Percentage = round(
    nrow(clean_data) / nrow(consumer_data) * 100, 2
  )
)

print(preprocessing_summary)

# ==========================================================
# 6. Data Engineering and Transformation
# ==========================================================

# 6.1 Verification of Cleaned Dataset

# Confirming that the cleaned consumer dataset is
# complete and suitable for feature engineering.

print(dim(clean_data))

print(sum(is.na(clean_data)))

print(sum(duplicated(clean_data)))

print(class(clean_data$Dt_Customer))

# Examining the distribution of campaign response
# to understand the class imbalance before preparing
# the classification dataset.

print(table(clean_data$Response))

print(round(
  prop.table(table(clean_data$Response)) * 100, 2
))

# 6.2 Feature Engineering

# Creating a separate dataset for model development
# to preserve the original cleaned consumer dataset.

model_data <- clean_data

# 6.2.1 Total Spending

# Combining spending across the six product categories
# to represent overall consumer expenditure and support
# consumer segmentation and campaign targeting.

model_data$Total_Spending <- rowSums(
  model_data[, c(
    "MntWines",
    "MntFruits",
    "MntMeatProducts",
    "MntFishProducts",
    "MntSweetProducts",
    "MntGoldProds"
  )]
)

# Verifying the distribution and completeness of the
# engineered spending feature before model development.

print(summary(model_data$Total_Spending))

print(sum(is.na(model_data$Total_Spending)))

print(dim(model_data))

# 6.2.2 Total Purchases

# Combining purchases across web, catalog and store
# channels to measure overall consumer purchasing
# activity and establish the regression outcome.

model_data$Total_Purchases <- model_data$NumWebPurchases +
  model_data$NumCatalogPurchases +
  model_data$NumStorePurchases

# Verifying the distribution and completeness of the
# engineered purchasing feature before model development.

print(summary(model_data$Total_Purchases))

print(sum(is.na(model_data$Total_Purchases)))

print(dim(model_data))
# 6.2.3 Total Children

# Combining children and teenagers into a single
# household measure to examine how family composition
# relates to consumer spending, purchasing activity
# and campaign acceptance.

model_data$Total_Children <- model_data$Kidhome +
  model_data$Teenhome

# Examining household composition and verifying
# the completeness of the engineered feature.

print(summary(model_data$Total_Children))

print(table(model_data$Total_Children))

print(sum(is.na(model_data$Total_Children)))

print(dim(model_data))

# 6.2.4 Previous Campaign Acceptance

# Combining acceptance across the five previous
# marketing campaigns to represent each consumer's
# historical campaign engagement without including
# the latest campaign response outcome.

model_data$Total_Accepted_Campaigns <- rowSums(
  model_data[, c(
    "AcceptedCmp1",
    "AcceptedCmp2",
    "AcceptedCmp3",
    "AcceptedCmp4",
    "AcceptedCmp5"
  )]
)

# Examining previous campaign engagement and
# verifying the completeness of the engineered
# feature before classification model development.

print(summary(model_data$Total_Accepted_Campaigns))

print(table(model_data$Total_Accepted_Campaigns))

print(sum(is.na(model_data$Total_Accepted_Campaigns)))

print(dim(model_data))

# 6.2.5 Customer Tenure

# Examining the customer enrollment period to
# establish a consistent historical reference date
# for measuring customer tenure.

print(min(model_data$Dt_Customer))

print(max(model_data$Dt_Customer))

print(summary(model_data$Dt_Customer))

reference_date <- max(model_data$Dt_Customer)

# Measuring relative customer tenure in days to
# examine how the length of the customer relationship
# relates to purchasing activity and campaign engagement.

model_data$Customer_Tenure <- as.numeric(
  reference_date - model_data$Dt_Customer
)

# Verifying the distribution and validity of customer
# tenure before using it in model development.

print(summary(model_data$Customer_Tenure))

print(sum(model_data$Customer_Tenure < 0))

print(sum(is.na(model_data$Customer_Tenure)))

print(dim(model_data))

# 6.2.6 Categorical Variable Transformation

# Examining the distribution of education and marital
# status to identify categories with limited observations
# that may affect model stability.

print(table(model_data$Education))

print(table(model_data$Marital_Status))

print(class(model_data$Education))

print(class(model_data$Marital_Status))

# Combining rare marital status categories to reduce
# sparse groups and improve categorical predictor
# stability during model development.

model_data$Marital_Status[
  model_data$Marital_Status %in% c(
    "Absurd", "Alone", "YOLO"
  )
] <- "Other"

# Preparing categorical predictors as factors so that
# the regression and classification models can distinguish
# categories without assigning an artificial numeric order.

model_data$Education <- as.factor(model_data$Education)

model_data$Marital_Status <- as.factor(
  model_data$Marital_Status
)

# Verifying the transformed categories and ensuring
# that no consumer information was lost during preparation.

print(table(model_data$Education))

print(table(model_data$Marital_Status))

print(class(model_data$Education))

print(class(model_data$Marital_Status))

print(levels(model_data$Education))

print(levels(model_data$Marital_Status))

print(sum(is.na(model_data$Education)))

print(sum(is.na(model_data$Marital_Status)))

print(dim(model_data))

# 6.2.7 Final Verification

# Reviewing all five engineered features together
# to confirm that their distributions remain consistent
# before preparing the datasets for model development.

print(summary(model_data[, c(
  "Total_Spending",
  "Total_Purchases",
  "Total_Children",
  "Total_Accepted_Campaigns",
  "Customer_Tenure"
)]))

# Confirming that customer tenure contains no
# invalid negative values.

print(sum(model_data$Customer_Tenure < 0))

# Verifying that all variables are complete after
# feature engineering and categorical transformation.

print(colSums(is.na(model_data)))

print(sum(is.na(model_data)))

# Confirming the final dataset dimensions and
# variable structure before data partitioning.

print(dim(model_data))

str(model_data)

# ==========================================================
# 7. Data Partitioning Methods
# ==========================================================

# 7.1 Preparing Dataset for Partitioning

# Creating a separate dataset for supervised model
# development while preserving the engineered dataset
# for consumer segmentation.

supervised_data <- model_data

# Identifying consumers whose income values were
# originally missing before exploratory preprocessing.

missing_income_ids <- consumer_data$ID[
  is.na(consumer_data$Income)
]

# Restoring the original missing income values before
# partitioning to prevent information from validation
# and testing records influencing income imputation.

supervised_data$Income[
  supervised_data$ID %in% missing_income_ids
] <- NA

# Verifying the restored missing values, dataset size
# and campaign response distribution before partitioning.

print(sum(is.na(supervised_data$Income)))

print(dim(supervised_data))

print(table(supervised_data$Response))

# 7.2 Training, Validation and Testing Partitioning

# Maintaining reproducible data partitions throughout
# classification and regression model development.

set.seed(123)

# Separating consumers by campaign response to preserve
# the minority response class across all partitions.

response_0 <- which(supervised_data$Response == 0)

response_1 <- which(supervised_data$Response == 1)

# Allocating approximately 70% of each response
# category for model training.

train_0 <- sample(
  response_0, floor(0.70 * length(response_0))
)

train_1 <- sample(
  response_1, floor(0.70 * length(response_1))
)

# Reserving the remaining consumers for independent
# validation and testing within the dataset.

remaining_0 <- setdiff(response_0, train_0)

remaining_1 <- setdiff(response_1, train_1)

# Allocating approximately 15% of each response
# category for model and threshold selection.

validation_0 <- sample(
  remaining_0, floor(0.15 * length(response_0))
)

validation_1 <- sample(
  remaining_1, floor(0.15 * length(response_1))
)

# Establishing separate partitions without assigning
# the same consumer to multiple datasets.

train_index <- c(train_0, train_1)

validation_index <- c(validation_0, validation_1)

test_index <- setdiff(
  seq_len(nrow(supervised_data)),
  c(train_index, validation_index)
)

# Preparing the three datasets for supervised
# model fitting, validation and final testing.

train_data <- supervised_data[train_index, ]

validation_data <- supervised_data[validation_index, ]

test_data <- supervised_data[test_index, ]

# Verifying the size of each partition.

print(dim(train_data))

print(dim(validation_data))

print(dim(test_data))

# Confirming that all consumer records are allocated.

print(
  nrow(train_data) +
    nrow(validation_data) +
    nrow(test_data)
)

# Verifying that campaign response proportions remain
# consistent across the three partitions.

print(table(train_data$Response))

print(table(validation_data$Response))

print(table(test_data$Response))

print(round(
  prop.table(table(train_data$Response)) * 100, 2
))

print(round(
  prop.table(table(validation_data$Response)) * 100, 2
))

print(round(
  prop.table(table(test_data$Response)) * 100, 2
))

# Confirming that no consumer appears in more than
# one partition to maintain separate evaluation records.

print(length(intersect(train_index, validation_index)))

print(length(intersect(train_index, test_index)))

print(length(intersect(validation_index, test_index)))

# Summarizing the allocation of consumer records
# across training, validation and testing datasets.

partition_sizes <- c(
  Training = nrow(train_data),
  Validation = nrow(validation_data),
  Testing = nrow(test_data)
)

print(partition_sizes)

partition_percentages <- round(
  partition_sizes / nrow(supervised_data) * 100, 2
)

print(partition_percentages)

# Visualizing the actual distribution of consumer
# records across the three data partitions.

pie(
  partition_sizes,
  labels = paste0(
    names(partition_sizes),
    " (", partition_percentages, "%)"
  ),
  col = c("steelblue", "lightblue", "lightgreen"),
  main = "Data Division"
)

# 7.3 Training-Based Income Imputation

# Examining the distribution of missing income values
# across the three partitions before imputation.

print(sum(is.na(train_data$Income)))

print(sum(is.na(validation_data$Income)))

print(sum(is.na(test_data$Income)))

# Identifying the number of available training income
# observations used to calculate the replacement value.

print(sum(!is.na(train_data$Income)))

# Calculating median income using only training records
# to prevent information from validation and testing
# datasets influencing income imputation.

training_median_income <- median(
  train_data$Income, na.rm = TRUE
)

print(training_median_income)

# Applying the same training-based replacement value
# across all three partitions to maintain consistent
# preprocessing during model development and evaluation.

train_data$Income[
  is.na(train_data$Income)
] <- training_median_income

validation_data$Income[
  is.na(validation_data$Income)
] <- training_median_income

test_data$Income[
  is.na(test_data$Income)
] <- training_median_income

# Confirming that all three datasets are complete
# following training-based income imputation.

print(sum(is.na(train_data)))

print(sum(is.na(validation_data)))

print(sum(is.na(test_data)))

# Verifying that no consumer records or variables
# were removed during income imputation.

print(dim(train_data))

print(dim(validation_data))

print(dim(test_data))

# Confirming the original missing income distribution
# using the preserved supervised dataset.

print(sum(is.na(supervised_data$Income[train_index])))

print(sum(is.na(supervised_data$Income[validation_index])))

print(sum(is.na(supervised_data$Income[test_index])))

# 7.4 Preparing Data for Consumer Segmentation

# Using all available consumer records for descriptive
# segmentation because the business objective is to
# identify meaningful groups among existing consumers
# rather than predict an outcome for unseen consumers.

# Selecting variables that represent financial capacity,
# spending, purchasing activity, household composition,
# digital engagement and customer relationships.

segmentation_data <- model_data[, c(
  "Income",
  "Total_Spending",
  "Total_Purchases",
  "Recency",
  "Total_Children",
  "NumWebVisitsMonth",
  "Customer_Tenure"
)]

# Verifying the selected variables and dataset
# completeness before assessing predictor redundancy.

print(names(segmentation_data))

print(dim(segmentation_data))

print(colSums(is.na(segmentation_data)))

# 7.4.1 Correlation Assessment

# Examining relationships between segmentation
# variables to identify overlapping information
# that may disproportionately influence clustering.

segmentation_correlation <- cor(segmentation_data)

print(round(segmentation_correlation, 3))

# Identifying strongly correlated variable pairs
# using an absolute correlation threshold of 0.80.

high_segmentation_corr <- which(
  abs(segmentation_correlation) >= 0.80 &
    upper.tri(segmentation_correlation),
  arr.ind = TRUE
)

print(data.frame(
  Variable1 = rownames(segmentation_correlation)[
    high_segmentation_corr[, 1]
  ],
  Variable2 = colnames(segmentation_correlation)[
    high_segmentation_corr[, 2]
  ],
  Correlation = segmentation_correlation[
    high_segmentation_corr
  ]
))

# Retaining total spending as a measure of consumer
# value and excluding total purchases to reduce
# the overlapping influence of purchasing behavior.

segmentation_data <- segmentation_data[
  , names(segmentation_data) != "Total_Purchases"
]

# Verifying the retained predictors and examining
# their relationships before standardization.

print(names(segmentation_data))

print(dim(segmentation_data))

print(round(cor(segmentation_data), 3))

# 7.4.2 Standardization

# Examining the original measurement scales to
# understand differences in the magnitude of
# the selected segmentation variables.

print(summary(segmentation_data))

# Standardizing the six selected variables to ensure
# that larger measurement scales do not dominate
# distance calculations during consumer segmentation.

scaled_segmentation_data <- scale(segmentation_data)

# Verifying that the standardized variables have
# approximately zero means and unit standard deviations
# before applying distance-based clustering.

print(round(colMeans(scaled_segmentation_data), 4))

print(round(apply(scaled_segmentation_data, 2, sd), 4))

# Confirming that standardization has not introduced
# missing values or changed the dataset dimensions.

print(sum(is.na(scaled_segmentation_data)))

print(dim(scaled_segmentation_data))

# 7.5 Classification Predictor Preparation

# Selecting consumer characteristics that represent
# demographics, financial capacity, purchasing behavior,
# digital engagement and previous campaign acceptance
# for predicting the latest campaign response.

classification_variables <- c(
  "Response",
  "Year_Birth",
  "Education",
  "Marital_Status",
  "Income",
  "Total_Children",
  "Total_Spending",
  "Total_Purchases",
  "Recency",
  "NumWebVisitsMonth",
  "Total_Accepted_Campaigns",
  "Customer_Tenure"
)

# Maintaining the established training, validation
# and testing partitions for consistent classification
# model development and evaluation.

classification_train <- train_data[
  , classification_variables
]

classification_validation <- validation_data[
  , classification_variables
]

classification_test <- test_data[
  , classification_variables
]

# Verifying the dimensions and completeness of
# the initial classification datasets.

print(dim(classification_train))

print(dim(classification_validation))

print(dim(classification_test))

print(sum(is.na(classification_train)))

print(sum(is.na(classification_validation)))

print(sum(is.na(classification_test)))

# Examining the training dataset structure to confirm
# that numerical and categorical variables are
# appropriately represented for model development.

str(classification_train)

# Examining relationships among numerical training
# predictors to identify redundant information
# without using validation or testing observations.

classification_numeric <- classification_train[
  sapply(classification_train, is.numeric)
]

classification_numeric$Response <- NULL

print(round(cor(classification_numeric), 3))

# Examining categorical representation in training
# records to identify potentially sparse categories
# before fitting the classification model.

print(table(classification_train$Education))

print(table(classification_train$Marital_Status))

# 7.5.1 Correlation Assessment

# Reducing predictor redundancy because total spending
# and total purchases have a strong positive correlation
# of approximately 0.828 in the training dataset.

# Retaining total spending as a measure of consumer
# value for campaign response prediction.

classification_variables <- setdiff(
  classification_variables, "Total_Purchases"
)

# Applying the same predictor selection consistently
# across training, validation and testing datasets.

classification_train <- train_data[
  , classification_variables
]

classification_validation <- validation_data[
  , classification_variables
]

classification_test <- test_data[
  , classification_variables
]

# Verifying the final selected variables before
# classification model development.

print(names(classification_train))

# Confirming that predictor selection has not
# changed the original partition sizes.

print(dim(classification_train))

print(dim(classification_validation))

print(dim(classification_test))

# Confirming that the final classification datasets
# contain no missing values.

print(sum(is.na(classification_train)))

print(sum(is.na(classification_validation)))

print(sum(is.na(classification_test)))

# Verifying consistent education categories across
# all partitions to support reliable model predictions.

print(identical(
  levels(classification_train$Education),
  levels(classification_validation$Education)
))

print(identical(
  levels(classification_train$Education),
  levels(classification_test$Education)
))

# Verifying consistent marital status categories
# across all three classification datasets.

print(identical(
  levels(classification_train$Marital_Status),
  levels(classification_validation$Marital_Status)
))

print(identical(
  levels(classification_train$Marital_Status),
  levels(classification_test$Marital_Status)
))

# 7.6 Regression Predictor Preparation

# Selecting demographic, financial, household and
# engagement characteristics to estimate consumer
# purchasing activity.

# Excluding individual purchase channel counts because
# they directly contribute to the regression target.

# Excluding spending and campaign outcomes to avoid
# direct overlap or uncertain timing of information.

regression_variables <- c(
  "Total_Purchases",
  "Year_Birth",
  "Education",
  "Marital_Status",
  "Income",
  "Total_Children",
  "Recency",
  "NumWebVisitsMonth",
  "Customer_Tenure"
)

# Maintaining the same consumer partitions used for
# classification to provide a consistent structure
# for supervised model development and evaluation.

regression_train <- train_data[
  , regression_variables
]

regression_validation <- validation_data[
  , regression_variables
]

regression_test <- test_data[
  , regression_variables
]

# Verifying the selected regression variables before
# examining the target distribution and correlations.

print(names(regression_train))

# Confirming that predictor selection has preserved
# the original partition sizes.

print(dim(regression_train))

print(dim(regression_validation))

print(dim(regression_test))

# Confirming that all regression datasets are
# complete before model development.

print(sum(is.na(regression_train)))

print(sum(is.na(regression_validation)))

print(sum(is.na(regression_test)))

# 7.6.1 Distribution and Correlation Assessment

# Examining the distribution of total purchases
# in the training dataset to understand consumer
# purchasing activity before selecting a regression model.

print(summary(regression_train$Total_Purchases))

# Examining the variability of purchase counts
# to identify possible overdispersion that may
# affect count-based regression models.

print(var(regression_train$Total_Purchases))

# Confirming that the regression target contains
# no negative purchase counts.

print(sum(regression_train$Total_Purchases < 0))

# Confirming that total purchases represent
# whole-number counts suitable for count regression.

print(all(
  regression_train$Total_Purchases ==
    floor(regression_train$Total_Purchases)
))

# Selecting numerical variables from the training
# dataset to assess linear relationships without
# assigning numerical codes to categorical variables.

regression_numeric <- regression_train[
  sapply(regression_train, is.numeric)
]

# Examining relationships between numerical predictors
# and total purchases while identifying potential
# redundancy among the selected predictors.

print(round(cor(regression_numeric), 3))


# 7.7 Final Verification

# Consolidating the prepared datasets to confirm
# that consumer segmentation, campaign classification
# and purchasing activity regression are ready
# for model development.

dataset_summary <- data.frame(
  Dataset = c(
    "Segmentation",
    "Classification Training",
    "Classification Validation",
    "Classification Testing",
    "Regression Training",
    "Regression Validation",
    "Regression Testing"
  ),

  Records = c(
    nrow(scaled_segmentation_data),
    nrow(classification_train),
    nrow(classification_validation),
    nrow(classification_test),
    nrow(regression_train),
    nrow(regression_validation),
    nrow(regression_test)
  ),

  Predictors = c(
    ncol(scaled_segmentation_data),
    ncol(classification_train) - 1,
    ncol(classification_validation) - 1,
    ncol(classification_test) - 1,
    ncol(regression_train) - 1,
    ncol(regression_validation) - 1,
    ncol(regression_test) - 1
  ),

  Missing_Values = c(
    sum(is.na(scaled_segmentation_data)),
    sum(is.na(classification_train)),
    sum(is.na(classification_validation)),
    sum(is.na(classification_test)),
    sum(is.na(regression_train)),
    sum(is.na(regression_validation)),
    sum(is.na(regression_test))
  )
)

# Reviewing the final dataset preparation results
# before proceeding to model selection.

print(dataset_summary)

# Exploratory analysis, outlier removal and category
# grouping were performed before data partitioning.
# Therefore, supervised model testing represents
# internal holdout evaluation rather than completely
# independent external validation.


# ==========================================================
# 8. Model Selection
# ==========================================================

# 8.1 Model Selection for Consumer Segmentation

# Selecting K-means clustering because consumer groups
# are not predefined and the standardized numerical
# predictors support distance-based segmentation.

# Using multiple random starts to reduce dependence
# on initial cluster centers and a fixed random seed
# to support reproducible results.


# 8.1.1 Elbow Method

set.seed(123)

# Examining cluster solutions from one to ten groups
# to identify a suitable number of consumer segments
# without introducing unnecessary complexity.

wcss <- numeric(10)

for (k in 1:10) {

  kmeans_result <- kmeans(
    scaled_segmentation_data,
    centers = k,
    nstart = 25,
    iter.max = 100
  )

  wcss[k] <- kmeans_result$tot.withinss
}

# Comparing within-cluster variation to determine
# how much improvement is achieved as the number
# of consumer segments increases.

elbow_results <- data.frame(
  Clusters = 1:10,
  WCSS = round(wcss, 2)
)

print(elbow_results)

# Visualizing the reduction in within-cluster
# variation to identify a suitable cluster solution.

plot(
  1:10,
  wcss,
  type = "b",
  pch = 19,
  col = "steelblue",
  lwd = 2,
  xaxt = "n",
  main = "Elbow Method for Consumer Segmentation",
  xlab = "Number of Clusters",
  ylab = "Within-Cluster Sum of Squares"
)

axis(1, at = 1:10)

# 8.1.2 Silhouette Analysis

# Evaluating the quality of consumer segments
# by examining how closely consumers belong to
# their assigned clusters compared with other clusters.

library(cluster)

set.seed(123)

# Using distances between standardized consumer
# records to evaluate cluster cohesion and separation.

segmentation_distance <- dist(scaled_segmentation_data)

# Comparing cluster solutions from two to ten groups
# to identify the most suitable segmentation structure.

silhouette_scores <- numeric(9)

for (k in 2:10) {

  cluster_model <- kmeans(
    scaled_segmentation_data,
    centers = k,
    nstart = 25,
    iter.max = 100
  )

  silhouette_result <- silhouette(
    cluster_model$cluster,
    segmentation_distance
  )

  silhouette_scores[k - 1] <- mean(
    silhouette_result[, 3]
  )
}

# Comparing average silhouette scores to determine
# which solution provides better consumer grouping.

silhouette_summary <- data.frame(
  Clusters = 2:10,
  Average_Silhouette = round(silhouette_scores, 4)
)

print(silhouette_summary)

# Identifying the number of clusters associated
# with the highest average silhouette score.

best_k_silhouette <- which.max(silhouette_scores) + 1

print(best_k_silhouette)

# Visualizing cluster quality across the candidate
# solutions to support the final segmentation decision.

plot(
  2:10,
  silhouette_scores,
  type = "b",
  pch = 19,
  col = "steelblue",
  lwd = 2,
  xaxt = "n",
  main = "Silhouette Analysis for Consumer Segmentation",
  xlab = "Number of Clusters",
  ylab = "Average Silhouette Score"
)

axis(1, at = 2:10)

# Highlighting the cluster solution that provides
# the highest average silhouette score.

points(
  best_k_silhouette,
  max(silhouette_scores),
  col = "red",
  pch = 19,
  cex = 1.5
)

# 8.1.3 Final Number of Clusters

# Combining the elbow and silhouette results
# to identify a suitable number of consumer segments.

selected_k <- best_k_silhouette

print(selected_k)

# Measuring the reduction in within-cluster variation
# achieved by dividing consumers into two groups.

wcss_reduction <- (
  (wcss[1] - wcss[2]) / wcss[1]
) * 100

print(round(wcss_reduction, 2))

# Reviewing the highest average silhouette score
# to understand the quality of consumer separation.

print(round(max(silhouette_scores), 4))


# Additional PCA Assessment

# Reassessing dimension reduction using the final
# six standardized segmentation predictors.

segmentation_pca <- prcomp(
  scaled_segmentation_data,
  center = FALSE,
  scale. = FALSE
)

# Examining how much predictor information is
# retained by each principal component.

segmentation_pca_variance <- (
  segmentation_pca$sdev^2 /
    sum(segmentation_pca$sdev^2)
)

segmentation_pca_cumulative <- cumsum(
  segmentation_pca_variance
)

segmentation_pca_summary <- data.frame(
  Component = paste0(
    "PC", 1:length(segmentation_pca_variance)
  ),
  Explained_Variance = round(
    segmentation_pca_variance * 100, 2
  ),
  Cumulative_Variance = round(
    segmentation_pca_cumulative * 100, 2
  )
)

print(segmentation_pca_summary)

# Identifying the number of components required
# to retain at least 90% of the original variance.

retained_components <- which(
  segmentation_pca_cumulative >= 0.90
)[1]

print(retained_components)

# Preparing the reduced representation to assess
# whether PCA improves consumer segmentation.

pca_segmentation_data <- segmentation_pca$x[
  , 1:retained_components, drop = FALSE
]

print(dim(pca_segmentation_data))

# Comparing two-cluster solutions using the original
# standardized predictors and the PCA representation.

set.seed(123)

original_comparison_model <- kmeans(
  scaled_segmentation_data,
  centers = selected_k,
  nstart = 25,
  iter.max = 100
)

set.seed(123)

pca_comparison_model <- kmeans(
  pca_segmentation_data,
  centers = selected_k,
  nstart = 25,
  iter.max = 100
)

# Evaluating both cluster assignments using the same
# original standardized distances to ensure a
# consistent comparison of segmentation quality.

original_comparison_silhouette <- mean(
  silhouette(
    original_comparison_model$cluster,
    segmentation_distance
  )[, 3]
)

pca_comparison_silhouette <- mean(
  silhouette(
    pca_comparison_model$cluster,
    segmentation_distance
  )[, 3]
)

# Comparing segmentation quality and the number
# of dimensions required by each approach.

pca_comparison_summary <- data.frame(
  Approach = c(
    "Original Predictors",
    "PCA Components"
  ),
  Dimensions = c(
    ncol(scaled_segmentation_data),
    retained_components
  ),
  Average_Silhouette = round(
    c(
      original_comparison_silhouette,
      pca_comparison_silhouette
    ), 4
  )
)

print(pca_comparison_summary)

# Examining consumer group sizes to determine
# whether dimension reduction substantially
# changes the segmentation structure.

print(original_comparison_model$size)

print(pca_comparison_model$size)

# Final Segmentation Model Decision

# PCA reduced the six standardized predictors to
# four principal components. However, the average
# silhouette score increased only slightly from
# 0.2954 to 0.2962.

# Both approaches produced broadly similar cluster
# sizes and relatively weak cluster separation.

# Retaining the original six standardized predictors
# because the marginal improvement from PCA does
# not outweigh the benefit of directly interpreting
# consumer characteristics for marketing decisions.

# Selecting two clusters based on the elbow and
# silhouette analysis while recognizing that the
# resulting consumer segments have overlapping
# characteristics.

selected_k <- 2

print(selected_k)

print(segmentation_pca_summary)

print(retained_components)


# 8.2 Model Selection for Campaign Response Classification

# Selecting binary logistic regression because
# the campaign response has two possible outcomes:
# acceptance and non-acceptance.

# Using predicted probabilities to identify consumers
# who are more likely to accept marketing campaigns
# and support targeted promotional decisions.

# Examining the training response distribution
# to understand the level of class imbalance.

print(table(classification_train$Response))

print(round(
  prop.table(table(classification_train$Response)) * 100,
  2
))

# Establishing majority-class accuracy as a baseline
# for evaluating classification performance.

classification_baseline_accuracy <- max(
  prop.table(table(classification_train$Response))
) * 100

print(round(classification_baseline_accuracy, 2))

# Evaluating classification performance using accuracy,
# precision, recall, specificity, F1-score and ROC-AUC
# because accuracy alone may be misleading when
# campaign acceptance is less frequent.

# Using validation data to select a suitable
# classification threshold before evaluating
# the final model on the testing dataset.
print(round(wcss_reduction, 2))

# 8.3 Model Selection for Consumer Purchasing Activity

# Selecting Poisson regression as the initial model
# because total purchases represent nonnegative
# whole-number counts.

# Comparing the training target mean and variance
# to identify possible overdispersion before
# fitting the regression model.

purchase_mean <- mean(
  regression_train$Total_Purchases
)

purchase_variance <- var(
  regression_train$Total_Purchases
)

print(round(purchase_mean, 4))

print(round(purchase_variance, 4))

# Examining the variance-to-mean ratio as an initial
# indication of variability in purchasing activity.

purchase_variance_mean_ratio <- (
  purchase_variance / purchase_mean
)

print(round(purchase_variance_mean_ratio, 4))

# Considering Negative Binomial regression as an
# alternative if conditional overdispersion is
# identified after fitting the Poisson model.

# Establishing the average training purchase count
# as a baseline for evaluating regression predictions.

baseline_purchase_mean <- purchase_mean

print(round(baseline_purchase_mean, 4))

# Comparing regression models using validation MAE
# and RMSE to determine whether the selected model
# improves prediction accuracy over the baseline.

# Reserving the testing dataset for evaluating
# the final selected regression model.

# 8.4 Summary of Model Selection

# Consolidating the selected analytical approaches
# to ensure that each model addresses its corresponding
# business and analytics goal.

model_selection_summary <- data.frame(
  Analytical_Goal = c(
    "Consumer segmentation",
    "Campaign response",
    "Purchasing activity"
  ),

  Model_Approach = c(
    "K-means, two clusters",
    "Binary logistic regression",
    "Poisson and negative binomial comparison"
  )
)

# Reviewing the selected analytical approaches
# before proceeding to model fitting, validation
# and testing.

print(model_selection_summary)

# ==========================================================
# 9. Model Fitting, Validation and Testing
# ==========================================================

# 9.1 Consumer Segmentation

# 9.1.1 Fitting Final K-means

# Maintaining the same random seed and model settings
# used during model selection to reproduce the
# selected two-cluster solution.

set.seed(123)

# Grouping consumers using the six standardized
# predictors retained after correlation assessment
# and PCA comparison.

final_kmeans <- kmeans(
  scaled_segmentation_data,
  centers = 2,
  nstart = 25,
  iter.max = 100
)

# Reviewing the fitted segmentation model before
# examining the characteristics of each group.

print(final_kmeans)

# Examining the number of consumers assigned to
# each segment to understand the group distribution.

print(final_kmeans$size)

# Examining standardized cluster centers to identify
# differences in consumer characteristics between
# the two segments.

print(round(final_kmeans$centers, 3))

# Assessing variation within each consumer segment
# to understand the compactness of the groups.

print(final_kmeans$withinss)

# Reviewing the total within-cluster variation
# achieved by the selected two-cluster solution.

print(final_kmeans$tot.withinss)

# Measuring the proportion of total variation
# accounted for by differences between the
# two consumer segments.

print(round(
  final_kmeans$betweenss /
    final_kmeans$totss * 100,
  2
))

# Confirming that every consumer has received
# a cluster assignment without missing values.

print(length(final_kmeans$cluster))

print(sum(is.na(final_kmeans$cluster)))

# 9.1.2 Cluster Profiling

# Linking the cluster assignments to the original
# modeling dataset to interpret consumer
# characteristics in their original measurement units.

cluster_profile_data <- model_data

cluster_profile_data$Cluster <- factor(
  final_kmeans$cluster
)

# Examining the number and proportion of consumers
# in each segment to understand their relative size.

print(table(cluster_profile_data$Cluster))

print(round(
  prop.table(table(cluster_profile_data$Cluster)) * 100,
  2
))

# Comparing financial, household, purchasing and
# engagement characteristics across the two segments
# to identify meaningful differences for marketing.

cluster_profiles <- aggregate(
  cbind(
    Income,
    Total_Spending,
    Total_Purchases,
    Recency,
    Total_Children,
    NumWebVisitsMonth,
    Customer_Tenure,
    Total_Accepted_Campaigns
  ) ~ Cluster,
  data = cluster_profile_data,
  FUN = mean
)

print(cluster_profiles, digits = 5)

# Examining latest campaign acceptance within each
# segment to identify differences in responsiveness
# and support targeted marketing strategies.

cluster_response <- aggregate(
  Response ~ Cluster,
  data = cluster_profile_data,
  FUN = mean
)

# Expressing campaign acceptance as percentages
# to support direct comparison between segments.

cluster_response$Response <- round(
  cluster_response$Response * 100,
  2
)

names(cluster_response)[2] <- "Acceptance_Rate"

print(cluster_response)

# Comparing purchasing channel activity within each segment.
# These averages describe channel usage, not causal promotional effectiveness.
segment_channel_profiles <- aggregate(
  cbind(NumWebPurchases, NumCatalogPurchases, NumStorePurchases) ~ Cluster,
  data = cluster_profile_data,
  FUN = mean
)
print(segment_channel_profiles, digits = 5)

# Comparing acceptance of the five earlier campaigns by segment.
segment_campaign_profiles <- aggregate(
  cbind(AcceptedCmp1, AcceptedCmp2, AcceptedCmp3, AcceptedCmp4, AcceptedCmp5) ~ Cluster,
  data = cluster_profile_data,
  FUN = mean
)
segment_campaign_profiles[, -1] <- round(segment_campaign_profiles[, -1] * 100, 2)
print(segment_campaign_profiles)

# 9.1.3 Internal Validation

# Reviewing the distribution of consumers across
# the final segments to confirm that both groups
# contain sufficient observations for interpretation.

cluster_sizes <- table(cluster_profile_data$Cluster)

print(cluster_sizes)

print(round(
  prop.table(cluster_sizes) * 100,
  2
))

# Evaluating the final consumer segmentation using
# the standardized distances to examine cohesion
# within clusters and separation between clusters.

final_silhouette <- silhouette(
  final_kmeans$cluster,
  segmentation_distance
)

# Assessing the overall quality of the final
# two-cluster segmentation solution.

print(round(mean(final_silhouette[, 3]), 4))

# Comparing the average silhouette scores of
# individual segments to examine their relative
# clustering quality.

print(aggregate(
  final_silhouette[, 3],
  by = list(Cluster = final_silhouette[, 1]),
  FUN = mean
))

# Identifying consumers whose negative silhouette
# scores suggest that they may fit more closely
# within another cluster.

print(sum(final_silhouette[, 3] < 0))

# Measuring the proportion of consumers with
# potentially unsuitable cluster assignments.

print(round(
  mean(final_silhouette[, 3] < 0) * 100,
  2
))

# Recognizing that the overall silhouette score
# indicates overlapping consumer characteristics.

# Treating the segments as broad behavioral groups
# rather than completely separated populations.

# This assessment represents internal validation
# using the observed consumer dataset rather than
# independent validation on new consumers.

# ==========================================================
# 9.2 Campaign Response Classification
# ==========================================================

# 9.2.1 Initial Logistic Regression

# Fitting binary logistic regression using the
# training dataset to estimate the probability
# of consumer campaign acceptance.

# Including the ten predictors retained after
# correlation assessment and categorical preparation.

logistic_model <- glm(
  Response ~ .,
  data = classification_train,
  family = binomial(link = "logit")
)

# Examining the estimated predictor coefficients,
# standard errors and statistical significance
# to identify potential estimation problems.

print(summary(logistic_model))

# Confirming that the model fitting process
# reached convergence.

print(logistic_model$converged)

# Verifying that all training consumers were
# included during model development.

print(nobs(logistic_model))

# Examining model fit while accounting for
# the number of estimated parameters.

print(AIC(logistic_model))

# Checking whether any predictor coefficients
# could not be estimated.

print(sum(is.na(coef(logistic_model))))

# 9.2.2 Categorical Predictor Stability

# Examining campaign acceptance across education
# categories to investigate the unstable coefficient
# identified in the initial logistic regression model.

education_response <- table(
  classification_train$Education,
  classification_train$Response
)

print(education_response)

# Comparing response percentages within each
# education category to identify differences
# in campaign acceptance.

print(round(
  prop.table(education_response, margin = 1) * 100,
  2
))

# Examining campaign acceptance across marital
# status categories to identify potentially
# sparse consumer groups.

marital_response <- table(
  classification_train$Marital_Status,
  classification_train$Response
)

print(marital_response)

# Comparing campaign acceptance percentages
# within each marital status category.

print(round(
  prop.table(marital_response, margin = 1) * 100,
  2
))

# Reviewing the categorical levels to understand
# the reference categories used during model fitting.

print(levels(classification_train$Education))

print(levels(classification_train$Marital_Status))

# Identifying education categories that contain
# no responders or no non-responders, which may
# cause separation during logistic regression.

print(education_response[
  apply(education_response, 1, function(x) any(x == 0)),
  ,
  drop = FALSE
])

# Examining whether any marital status category
# contains a zero response cell that could affect
# the stability of coefficient estimation.

print(marital_response[
  apply(marital_response, 1, function(x) any(x == 0)),
  ,
  drop = FALSE
])

# 9.2.3 Addressing Separation

# Using mean bias-reduced logistic regression to
# address the separation problem identified in
# the Basic education category.

library(brglm2)

# Retaining all selected predictors and training
# observations while obtaining finite and more
# stable coefficient estimates.

logistic_model_adjusted <- glm(
  Response ~ .,
  data = classification_train,
  family = binomial(link = "logit"),
  method = brglm2::brglmFit,
  type = "AS_mean"
)

# Examining the adjusted coefficient estimates
# and standard errors to assess improvements
# in estimation stability.

print(summary(logistic_model_adjusted))

# Confirming that the adjusted model has
# successfully reached convergence.

print(logistic_model_adjusted$converged)

# Verifying that all training observations
# have been retained in the adjusted model.

print(nobs(logistic_model_adjusted))

# Checking whether any coefficient estimates
# are unavailable after addressing separation.

print(sum(is.na(coef(logistic_model_adjusted))))

# Comparing the Basic education coefficient
# and standard error before and after applying
# mean bias reduction.

coefficient_comparison <- rbind(
  Initial_Model = coef(summary(logistic_model))[
    "EducationBasic", 1:2
  ],
  Adjusted_Model = coef(summary(logistic_model_adjusted))[
    "EducationBasic", 1:2
  ]
)

print(coefficient_comparison)

# 9.2.4 Multicollinearity Assessment

# Examining multicollinearity among the selected
# predictors to identify whether relationships
# between predictors affect coefficient stability.

library(car)

# Assessing generalized variance inflation factors
# because the classification model includes both
# numerical and categorical predictors.

vif_results <- car::vif(logistic_model_adjusted)

print(round(vif_results, 3))

# Reviewing adjusted GVIF values to compare
# predictors with different degrees of freedom.

adjusted_gvif <- vif_results[, "GVIF^(1/(2*Df))"]

print(round(adjusted_gvif, 3))

# Identifying predictors exceeding the selected
# threshold equivalent to a conventional VIF
# threshold of five for single-degree predictors.

print(adjusted_gvif[adjusted_gvif > sqrt(5)])

# 9.2.5 Validation of Campaign Response Classification

# 9.2.5.1 Initial Validation

# Applying the adjusted logistic regression model
# to the validation dataset to estimate campaign
# acceptance probabilities for unseen consumers.

validation_probabilities <- predict(
  logistic_model_adjusted,
  newdata = classification_validation,
  type = "response"
)

# Examining the distribution of predicted campaign
# acceptance probabilities.

print(summary(validation_probabilities))

# Verifying that predictions are generated for
# all validation consumers.

print(length(validation_probabilities))

# Checking whether any validation consumers
# have missing predicted probabilities.

print(sum(is.na(validation_probabilities)))

# Using an initial probability threshold of 0.50
# to classify consumers as campaign responders
# or non-responders.

validation_predictions <- ifelse(
  validation_probabilities >= 0.50,
  1,
  0
)

# Examining the distribution of predicted
# campaign response categories.

print(table(validation_predictions))

# Comparing actual and predicted campaign responses
# to identify correct classifications and errors.

validation_confusion <- table(
  Actual = factor(
    classification_validation$Response,
    levels = c(0, 1)
  ),
  Predicted = factor(
    validation_predictions,
    levels = c(0, 1)
  )
)

print(validation_confusion)

# 9.2.5.2 Initial Validation Performance

# Extracting classification outcomes to evaluate
# the performance of the adjusted logistic
# regression model at the initial threshold.

TN <- validation_confusion["0", "0"]
FP <- validation_confusion["0", "1"]
FN <- validation_confusion["1", "0"]
TP <- validation_confusion["1", "1"]

# Evaluating overall classification accuracy
# across all validation consumers.

accuracy <- (TP + TN) / sum(validation_confusion)

# Evaluating how many predicted campaign
# responders actually accepted the campaign.

precision <- TP / (TP + FP)

# Evaluating how successfully the model
# identifies actual campaign responders.

recall <- TP / (TP + FN)

# Evaluating how successfully the model
# identifies actual non-responders.

specificity <- TN / (TN + FP)

# Assessing the balance between precision
# and recall for campaign targeting.

f1_score <- 2 * precision * recall /
  (precision + recall)

# Summarizing the initial validation performance
# to identify strengths and limitations of
# the selected classification threshold.

validation_metrics <- data.frame(
  Metric = c(
    "Accuracy",
    "Precision",
    "Recall",
    "Specificity",
    "F1_Score"
  ),
  Percentage = round(
    c(
      accuracy,
      precision,
      recall,
      specificity,
      f1_score
    ) * 100,
    2
  )
)

print(validation_metrics)

# Comparing model accuracy with a majority-class
# baseline that classifies every validation
# consumer as a non-responder.

baseline_accuracy <- mean(
  classification_validation$Response == 0
)

print(round(baseline_accuracy * 100, 2))


# 9.2.5.3 ROC-AUC

# Evaluating the ability of the adjusted logistic
# regression model to distinguish campaign
# responders from non-responders across
# different classification thresholds.

library(pROC)

validation_roc <- pROC::roc(
  response = classification_validation$Response,
  predictor = validation_probabilities,
  levels = c(0, 1),
  direction = "<",
  quiet = TRUE
)

# Measuring the overall discrimination ability
# of the classification model using the area
# under the ROC curve.

validation_auc <- pROC::auc(validation_roc)

print(validation_auc)

print(round(as.numeric(validation_auc), 4))

# Visualizing the relationship between true
# positive and false positive rates to assess
# classification performance across thresholds.

plot(
  validation_roc,
  col = "steelblue",
  lwd = 2,
  main = "ROC Curve - Campaign Response Validation",
  legacy.axes = TRUE,
  xlab = "False Positive Rate",
  ylab = "True Positive Rate",
  xlim = c(1, 0),
  ylim = c(0, 1),
  asp = NA,
  xaxs = "i",
  yaxs = "i",
  print.auc = TRUE,
  print.auc.x = 0.60,
  print.auc.y = 0.20
)

# 9.2.5.4 Classification Threshold Optimization

# Evaluating alternative classification thresholds
# to improve the identification of potential
# campaign responders.

thresholds <- seq(0.05, 0.95, by = 0.01)

# Evaluating classification performance at each
# threshold using the validation dataset.

evaluate_threshold <- function(threshold) {

  predictions <- ifelse(
    validation_probabilities >= threshold,
    1,
    0
  )

  actual <- classification_validation$Response

  # Identifying correct classifications and
  # classification errors at each threshold.

  TP <- sum(predictions == 1 & actual == 1)
  TN <- sum(predictions == 0 & actual == 0)
  FP <- sum(predictions == 1 & actual == 0)
  FN <- sum(predictions == 0 & actual == 1)

  # Assessing classification performance while
  # avoiding undefined precision and F1 values
  # when no positive predictions are generated.

  accuracy <- (TP + TN) / length(actual)

  precision <- ifelse(
    TP + FP == 0,
    0,
    TP / (TP + FP)
  )

  recall <- TP / (TP + FN)

  specificity <- TN / (TN + FP)

  f1 <- ifelse(
    precision + recall == 0,
    0,
    2 * precision * recall /
      (precision + recall)
  )

  data.frame(
    Threshold = threshold,
    Accuracy = accuracy,
    Precision = precision,
    Recall = recall,
    Specificity = specificity,
    F1_Score = f1
  )
}

# Comparing classification performance across
# all selected thresholds to identify a suitable
# balance between precision and recall.

threshold_results <- do.call(
  rbind,
  lapply(thresholds, evaluate_threshold)
)

# Selecting the threshold that produces the
# highest F1-score on the validation dataset.

best_threshold_result <- threshold_results[
  which.max(threshold_results$F1_Score),
]

print(round(best_threshold_result, 4))

# Retaining the selected threshold for subsequent
# validation and independent testing.

best_threshold <- best_threshold_result$Threshold

print(best_threshold)

# Reviewing the five highest-performing thresholds
# to compare alternative classification decisions.

top_thresholds <- head(
  threshold_results[
    order(-threshold_results$F1_Score),
  ],
  5
)

print(round(top_thresholds, 4))

# Confirming classification performance at
# the selected threshold.

print(round(evaluate_threshold(best_threshold), 4))

# 9.2.5.5 Optimized Validation Results

# Applying the selected classification threshold
# to identify potential campaign responders
# using the validation probabilities.

optimized_validation_predictions <- ifelse(
  validation_probabilities >= best_threshold,
  1,
  0
)

# Comparing actual and predicted campaign responses
# to assess classification outcomes after
# threshold optimization.

optimized_validation_confusion <- table(
  Actual = factor(
    classification_validation$Response,
    levels = c(0, 1)
  ),
  Predicted = factor(
    optimized_validation_predictions,
    levels = c(0, 1)
  )
)

print(optimized_validation_confusion)

# Comparing the initial and optimized classification
# outcomes to assess improvements and trade-offs
# in campaign targeting.

print(validation_confusion)

print(optimized_validation_confusion)

# Examining the number of consumers classified
# as responders and non-responders after
# threshold optimization.

print(table(optimized_validation_predictions))

# Confirming the selected threshold before
# proceeding to independent model testing.

print(best_threshold)


# 9.2.6 Final Classification Testing

# 9.2.6.1 Generating Test Predictions

# Applying the adjusted logistic regression model
# to the reserved testing dataset to evaluate
# performance on unseen consumer records.

test_probabilities <- predict(
  logistic_model_adjusted,
  newdata = classification_test,
  type = "response"
)

# Examining the distribution of predicted
# campaign acceptance probabilities.

print(summary(test_probabilities))

# Verifying that predictions are generated
# for all testing consumers.

print(length(test_probabilities))

# Checking for missing predictions before
# evaluating final classification performance.

print(sum(is.na(test_probabilities)))

# Applying the threshold selected during
# validation without further optimization
# using the testing dataset.

test_predictions <- ifelse(
  test_probabilities >= best_threshold,
  1,
  0
)

# Examining the distribution of predicted
# campaign responders and non-responders.

print(table(test_predictions))

# Comparing actual and predicted campaign
# responses to evaluate classification outcomes
# on the independent testing dataset.

test_confusion <- table(
  Actual = factor(
    classification_test$Response,
    levels = c(0, 1)
  ),
  Predicted = factor(
    test_predictions,
    levels = c(0, 1)
  )
)

print(test_confusion)

# Confirming that all reserved testing
# observations are included in the evaluation.

print(sum(test_confusion))

# Verifying that the classification threshold
# selected during validation remains unchanged.

print(best_threshold)

# 9.2.6.2 Final Testing Performance

# Extracting classification outcomes to evaluate
# the final model on the reserved testing dataset.

test_TN <- test_confusion["0", "0"]
test_FP <- test_confusion["0", "1"]
test_FN <- test_confusion["1", "0"]
test_TP <- test_confusion["1", "1"]

# Evaluating overall classification accuracy
# on unseen consumer records.

test_accuracy <- (test_TP + test_TN) /
  sum(test_confusion)

# Evaluating the reliability of predicted
# campaign responders.

test_precision <- test_TP /
  (test_TP + test_FP)

# Evaluating the ability of the final model
# to identify actual campaign responders.

test_recall <- test_TP /
  (test_TP + test_FN)

# Evaluating the ability of the final model
# to identify actual non-responders.

test_specificity <- test_TN /
  (test_TN + test_FP)

# Assessing the balance between precision
# and recall on the reserved testing dataset.

test_f1 <- 2 * test_precision * test_recall /
  (test_precision + test_recall)

# Summarizing the final classification performance
# to evaluate the campaign targeting objective.

test_metrics <- data.frame(
  Metric = c(
    "Accuracy",
    "Precision",
    "Recall",
    "Specificity",
    "F1_Score"
  ),
  Percentage = round(
    c(
      test_accuracy,
      test_precision,
      test_recall,
      test_specificity,
      test_f1
    ) * 100,
    2
  )
)

print(test_metrics)

# Comparing final model accuracy with a
# majority-class baseline to assess whether
# the model improves classification performance.

test_baseline_accuracy <- mean(
  classification_test$Response == 0
)

print(round(test_baseline_accuracy * 100, 2))

# Evaluating the discrimination ability of the
# final classification model independently
# of the selected classification threshold.

test_roc <- pROC::roc(
  response = classification_test$Response,
  predictor = test_probabilities,
  levels = c(0, 1),
  direction = "<",
  quiet = TRUE
)

# Measuring the final discrimination performance
# using the area under the testing ROC curve.

test_auc <- pROC::auc(test_roc)

print(round(as.numeric(test_auc), 4))

# 9.3 Consumer Purchasing Activity Regression

# 9.3.1 Initial Poisson Regression

# Fitting a Poisson regression model to estimate
# consumer purchasing activity because the
# target variable represents purchase counts.

poisson_model <- glm(
  Total_Purchases ~ .,
  data = regression_train,
  family = poisson(link = "log")
)

# Examining the fitted model and coefficient
# estimates to understand the relationships
# between consumer characteristics and
# purchasing activity.

print(summary(poisson_model))

# Confirming that the regression model
# successfully reached convergence.

print(poisson_model$converged)

# Verifying that all selected training
# observations are included in model fitting.

print(nobs(poisson_model))

# Recording the model fit measure for
# comparison with an alternative count
# regression model.

print(AIC(poisson_model))

# Checking whether any coefficient estimates
# are unavailable after model fitting.

print(sum(is.na(coef(poisson_model))))

# Assessing Pearson dispersion to determine
# whether the observed variability is
# adequately represented by the Poisson model.

poisson_dispersion <- sum(
  residuals(poisson_model, type = "pearson")^2
) / df.residual(poisson_model)

print(poisson_dispersion)

# 9.3.2 Negative Binomial Regression

# Fitting negative binomial regression to account
# for the overdispersion identified in the
# initial Poisson regression model.

negative_binomial_model <- MASS::glm.nb(
  Total_Purchases ~ .,
  data = regression_train,
  link = log
)

# Examining the fitted model and coefficient
# estimates using the same selected predictors
# and training observations.

print(summary(negative_binomial_model))

# Confirming that the alternative regression
# model successfully reached convergence.

print(negative_binomial_model$converged)

# Verifying that all training observations
# are retained for a consistent comparison.

print(nobs(negative_binomial_model))

# Recording the model fit measure for
# comparison with Poisson regression.

print(AIC(negative_binomial_model))

# Checking whether any coefficient estimates
# are unavailable after model fitting.

print(sum(is.na(coef(negative_binomial_model))))

# Examining the estimated dispersion parameter
# that allows the negative binomial model to
# accommodate additional variability.

print(negative_binomial_model$theta)

# Assessing whether negative binomial regression
# provides a better representation of the
# variability in consumer purchasing activity.

negative_binomial_dispersion <- sum(
  residuals(
    negative_binomial_model,
    type = "pearson"
  )^2
) / df.residual(negative_binomial_model)

print(negative_binomial_dispersion)

# Comparing both regression models using
# training fit and dispersion measures before
# evaluating their predictive performance.

regression_model_comparison <- data.frame(
  Model = c(
    "Poisson Regression",
    "Negative Binomial Regression"
  ),
  AIC = c(
    AIC(poisson_model),
    AIC(negative_binomial_model)
  ),
  Pearson_Dispersion = c(
    poisson_dispersion,
    negative_binomial_dispersion
  )
)

print(regression_model_comparison)


# 9.3.3 Regression Validation

# Generating purchase count predictions using
# Poisson regression to evaluate performance
# on unseen validation consumers.

poisson_validation_predictions <- predict(
  poisson_model,
  newdata = regression_validation,
  type = "response"
)

# Generating purchase count predictions using
# negative binomial regression for comparison
# on the same validation dataset.

nb_validation_predictions <- predict(
  negative_binomial_model,
  newdata = regression_validation,
  type = "response"
)

# Retrieving actual purchase counts to evaluate
# the prediction errors of both models.

actual_validation_purchases <-
  regression_validation$Total_Purchases

# Examining the distribution of predicted
# purchase counts from both regression models.

print(summary(poisson_validation_predictions))

print(summary(nb_validation_predictions))

# Confirming that both models generate
# predictions for all validation consumers.

print(length(poisson_validation_predictions))

print(length(nb_validation_predictions))

# Checking for missing predictions before
# calculating regression performance measures.

print(sum(is.na(poisson_validation_predictions)))

print(sum(is.na(nb_validation_predictions)))

# Establishing a baseline using the average
# purchase count from the training dataset
# without using validation information.

baseline_purchase_mean <- mean(
  regression_train$Total_Purchases
)

baseline_validation_predictions <- rep(
  baseline_purchase_mean,
  nrow(regression_validation)
)

# Evaluating prediction errors using MAE
# and RMSE to compare typical prediction
# errors and the influence of larger errors.

calculate_regression_metrics <- function(actual, predicted) {

  MAE <- mean(abs(actual - predicted))

  RMSE <- sqrt(mean((actual - predicted)^2))

  return(c(MAE = MAE, RMSE = RMSE))
}

# Comparing both regression models against
# the baseline using the same validation
# observations and performance measures.

regression_validation_results <- rbind(

  Baseline = calculate_regression_metrics(
    actual_validation_purchases,
    baseline_validation_predictions
  ),

  Poisson = calculate_regression_metrics(
    actual_validation_purchases,
    poisson_validation_predictions
  ),

  Negative_Binomial = calculate_regression_metrics(
    actual_validation_purchases,
    nb_validation_predictions
  )
)

print(round(regression_validation_results, 4))

# 9.3.4 Investigation of Unusually High Predictions

# Examining the actual validation purchase counts
# to establish a reference for investigating
# unusually high predicted purchase counts.

print(summary(actual_validation_purchases))

print(max(actual_validation_purchases))

# Identifying the highest purchase count observed
# during training to assess predictions outside
# the observed training purchase range.

maximum_training_purchases <- max(
  regression_train$Total_Purchases
)

print(maximum_training_purchases)

# Combining consumer characteristics with actual
# and predicted purchase counts to investigate
# the reasons for large prediction errors.

regression_prediction_review <- regression_validation

regression_prediction_review$Poisson_Predicted <-
  poisson_validation_predictions

regression_prediction_review$NB_Predicted <-
  nb_validation_predictions

# Measuring individual prediction errors to
# identify consumers whose purchasing activity
# is substantially overestimated.

regression_prediction_review$Poisson_Error <- abs(
  actual_validation_purchases -
    poisson_validation_predictions
)

regression_prediction_review$NB_Error <- abs(
  actual_validation_purchases -
    nb_validation_predictions
)

# Identifying how frequently each model predicts
# purchase counts above the maximum observed
# during training.

print(sum(
  poisson_validation_predictions >
    maximum_training_purchases
))

print(sum(
  nb_validation_predictions >
    maximum_training_purchases
))

# Investigating the consumer characteristics
# associated with the five highest Poisson
# regression predictions.

print(head(
  regression_prediction_review[
    order(
      -regression_prediction_review$Poisson_Predicted
    ),
  ],
  5
))

# Investigating the consumer characteristics
# associated with the five highest negative
# binomial regression predictions.

print(head(
  regression_prediction_review[
    order(
      -regression_prediction_review$NB_Predicted
    ),
  ],
  5
))

# Comparing the income of consumers with unusually
# high predictions against the training income
# distribution to assess potential extrapolation.

print(summary(regression_train$Income))

# Retaining all validation observations and
# original predictions to avoid artificially
# improving model performance by removing
# difficult-to-predict consumers.


# 9.3.5 Final Regression Model Selection

# Selecting Poisson regression as the final model
# because it achieves lower validation MAE and
# RMSE than negative binomial regression and
# the training-mean baseline.

# Prioritizing predictive performance on unseen
# validation consumers rather than selecting
# a model solely based on training AIC.

final_regression_model <- poisson_model

# Acknowledging that the selected model still
# has overdispersion and unusually high
# predictions for certain consumers.

# Retaining the fitted model without further
# adjustments before independent testing.

print(final_regression_model$family$family)

# 9.3.6 Final Regression Model Testing

# 9.3.6.1 Generating Test Predictions

# Applying the selected Poisson regression model
# to the reserved testing dataset to evaluate
# purchasing activity on unseen consumer records.

regression_test_predictions <- predict(
  final_regression_model,
  newdata = regression_test,
  type = "response"
)

# Retrieving actual purchase counts for
# independent evaluation of model performance.

actual_test_purchases <- regression_test$Total_Purchases

# Examining the actual purchasing activity
# of consumers in the testing dataset.

print(summary(actual_test_purchases))

# Examining the distribution of predicted
# purchase counts for comparison with
# actual purchasing activity.

print(summary(regression_test_predictions))

# Confirming that predictions are generated
# for all reserved testing consumers.

print(length(regression_test_predictions))

# Checking for missing predictions before
# calculating final performance measures.

print(sum(is.na(regression_test_predictions)))

# Checking whether all predicted purchase
# counts are finite and suitable for evaluation.

print(sum(!is.finite(regression_test_predictions)))

# Verifying that predicted purchase counts
# satisfy the non-negative count requirement.

print(sum(regression_test_predictions < 0))

# Identifying predictions exceeding the maximum
# purchase count observed during training.

print(sum(
  regression_test_predictions >
    maximum_training_purchases
))

# Retaining all original testing predictions
# to ensure an unbiased evaluation without
# removing or capping unusually high predictions.


# 9.3.6.2 Final Regression Testing Performance

# Establishing a testing baseline using the
# average purchase count from the training
# dataset without using testing information.

baseline_test_predictions <- rep(
  baseline_purchase_mean,
  nrow(regression_test)
)

# Evaluating the predictive performance of
# the selected Poisson regression model
# against the training-mean baseline.

regression_test_results <- rbind(

  Baseline = calculate_regression_metrics(
    actual_test_purchases,
    baseline_test_predictions
  ),

  Poisson = calculate_regression_metrics(
    actual_test_purchases,
    regression_test_predictions
  )
)

print(round(regression_test_results, 4))

# Comparing validation and testing performance
# to assess the predictive performance of
# the selected regression model across
# separate consumer datasets.

final_regression_comparison <- rbind(

  Validation = regression_validation_results["Poisson", ],

  Testing = regression_test_results["Poisson", ]
)

print(round(final_regression_comparison, 4))

# Measuring the percentage reduction in
# average absolute prediction error compared
# with the testing baseline.

mae_improvement <- (
  regression_test_results["Baseline", "MAE"] -
    regression_test_results["Poisson", "MAE"]
) / regression_test_results["Baseline", "MAE"] * 100

print(round(mae_improvement, 2))

# Measuring the percentage reduction in RMSE
# to evaluate improvement when larger
# prediction errors receive greater weight.

rmse_improvement <- (
  regression_test_results["Baseline", "RMSE"] -
    regression_test_results["Poisson", "RMSE"]
) / regression_test_results["Baseline", "RMSE"] * 100

print(round(rmse_improvement, 2))

# Assessing whether the selected model
# generally overestimates or underestimates
# consumer purchasing activity.

mean_prediction_error <- mean(
  regression_test_predictions - actual_test_purchases
)

print(round(mean_prediction_error, 4))

print(round(regression_test_results, 4))


# 9.3.7 Analysis of Final Regression Predictors

# Adjusting coefficient standard errors using
# the estimated Pearson dispersion to account
# for overdispersion in the selected model.

adjusted_poisson_summary <- summary(
  final_regression_model,
  dispersion = poisson_dispersion
)

print(adjusted_poisson_summary)

# Examining the adjusted coefficient estimates,
# standard errors and significance results
# without changing the fitted model predictions.

adjusted_poisson_coefficients <-
  coef(adjusted_poisson_summary)

print(round(adjusted_poisson_coefficients, 6))

# Identifying statistically significant
# coefficients at the 0.05 significance level
# to understand consumer purchasing activity.

significant_regression_coefficients <-
  adjusted_poisson_coefficients[
    adjusted_poisson_coefficients[, 4] < 0.05,
    ,
    drop = FALSE
  ]

print(round(significant_regression_coefficients, 6))

# Calculating purchase count ratios to interpret
# the direction and magnitude of associations
# between predictors and expected purchases.

purchase_count_ratios <- exp(
  coef(final_regression_model)
)

# Combining coefficient estimates, adjusted
# standard errors, p-values and purchase count
# ratios for consistent predictor interpretation.

regression_coefficient_results <- data.frame(
  Predictor = rownames(adjusted_poisson_coefficients),
  Estimate = adjusted_poisson_coefficients[, 1],
  Adjusted_SE = adjusted_poisson_coefficients[, 2],
  P_Value = adjusted_poisson_coefficients[, 4],
  Purchase_Count_Ratio = purchase_count_ratios
)

print(
  regression_coefficient_results,
  digits = 6,
  row.names = FALSE
)

# Examining the estimated association between
# an income increase of 10,000 units and
# expected consumer purchasing activity.

income_effect <- exp(
  coef(final_regression_model)["Income"] * 10000
)

print(income_effect)

# Expressing the estimated income association
# as a percentage change in expected purchases
# while holding other predictors constant.

income_percentage_change <- (income_effect - 1) * 100

print(round(income_percentage_change, 2))


# =====================================================================#
# 10. Report Models Performance

# 10.1 Consumer Segmentation Performance

# Consolidating the final segmentation results
# to evaluate cluster separation, consumer
# coverage and within-cluster variation.

segmentation_performance <- data.frame(
  Measure = c(
    "Number of consumers",
    "Number of predictors",
    "Number of clusters",
    "Average silhouette score",
    "Between-cluster variation (%)",
    "Total within-cluster sum of squares",
    "Negative silhouette observations",
    "Negative silhouette percentage"
  ),
  Value = c(
    length(final_kmeans$cluster),
    ncol(scaled_segmentation_data),
    length(final_kmeans$size),
    round(mean(final_silhouette[, 3]), 4),
    round(
      final_kmeans$betweenss /
        final_kmeans$totss * 100, 2
    ),
    round(final_kmeans$tot.withinss, 2),
    sum(final_silhouette[, 3] < 0),
    round(mean(final_silhouette[, 3] < 0) * 100, 2)
  )
)

print(segmentation_performance, row.names = FALSE)

# Summarizing the size and representation
# of each identified consumer segment.

segment_performance_summary <- data.frame(
  Cluster = c(1, 2),
  Consumers = final_kmeans$size,
  Percentage = round(
    final_kmeans$size /
      sum(final_kmeans$size) * 100, 2
  ),
  Average_Silhouette = round(
    as.numeric(tapply(
      final_silhouette[, 3],
      final_silhouette[, 1],
      mean
    )), 4
  )
)

print(segment_performance_summary)


# 10.2 Campaign Response Classification Performance

# Consolidating classification performance
# across initial validation, optimized validation
# and independent testing to assess the selected
# model's campaign targeting ability.

classification_performance <- data.frame(
  Metric = c(
    "Accuracy (%)",
    "Precision (%)",
    "Recall (%)",
    "Specificity (%)",
    "F1 Score (%)"
  ),

  Initial_Validation = validation_metrics$Percentage,

  Optimized_Validation = round(
    c(
      best_threshold_result$Accuracy,
      best_threshold_result$Precision,
      best_threshold_result$Recall,
      best_threshold_result$Specificity,
      best_threshold_result$F1_Score
    ) * 100, 2
  ),

  Final_Testing = test_metrics$Percentage
)

print(classification_performance, row.names = FALSE)

# Comparing the classification thresholds,
# discrimination performance and majority-class
# baselines across validation and testing.

classification_evaluation_summary <- data.frame(
  Measure = c(
    "Number of consumers",
    "Selected threshold",
    "ROC AUC",
    "Baseline accuracy (%)",
    "Model accuracy (%)"
  ),

  Validation = c(
    nrow(classification_validation),
    best_threshold,
    round(as.numeric(validation_auc), 4),
    round(baseline_accuracy * 100, 2),
    round(best_threshold_result$Accuracy * 100, 2)
  ),

  Testing = c(
    nrow(classification_test),
    best_threshold,
    round(as.numeric(test_auc), 4),
    round(test_baseline_accuracy * 100, 2),
    test_metrics$Percentage[1]
  )
)

print(
  classification_evaluation_summary,
  row.names = FALSE
)

# Measuring the improvement in responder
# identification after threshold optimization.

recall_improvement <- (
  best_threshold_result$Recall * 100
) - validation_metrics$Percentage[3]

print(round(recall_improvement, 2))

# Measuring the improvement in the balance
# between precision and recall after
# threshold optimization.

f1_improvement <- (
  best_threshold_result$F1_Score * 100
) - validation_metrics$Percentage[5]

print(round(f1_improvement, 2))

# Comparing final testing accuracy against
# the majority-class baseline.

test_accuracy_improvement <-
  test_metrics$Percentage[1] -
  (test_baseline_accuracy * 100)

print(round(test_accuracy_improvement, 2))

#--------------------------------------------------------------#
# 10.3 Consumer Purchasing Activity Regression Performance

# Comparing the training performance of both
# regression models to assess model fit and
# their ability to represent purchase variability.

print(regression_model_comparison, row.names = FALSE)

# Summarizing validation performance to justify
# the selection of Poisson regression based
# on prediction errors for unseen consumers.

print(round(regression_validation_results, 4))

# Comparing the selected regression model
# against the baseline across validation
# and independent testing datasets.

regression_performance_summary <- data.frame(
  Model = c(
    "Baseline",
    "Poisson Regression"
  ),

  Validation_MAE = c(
    regression_validation_results["Baseline", "MAE"],
    regression_validation_results["Poisson", "MAE"]
  ),

  Validation_RMSE = c(
    regression_validation_results["Baseline", "RMSE"],
    regression_validation_results["Poisson", "RMSE"]
  ),

  Testing_MAE = c(
    regression_test_results["Baseline", "MAE"],
    regression_test_results["Poisson", "MAE"]
  ),

  Testing_RMSE = c(
    regression_test_results["Baseline", "RMSE"],
    regression_test_results["Poisson", "RMSE"]
  )
)

print(
  regression_performance_summary,
  digits = 5,
  row.names = FALSE
)

# Summarizing measurable improvements and
# remaining limitations of the selected
# consumer purchasing activity model.

regression_evaluation_summary <- data.frame(
  Measure = c(
    "Training consumers",
    "Validation consumers",
    "Testing consumers",
    "Pearson dispersion",
    "Testing MAE improvement (%)",
    "Testing RMSE improvement (%)",
    "Mean prediction error",
    "Testing predictions above training maximum"
  ),

  Value = c(
    nrow(regression_train),
    nrow(regression_validation),
    nrow(regression_test),
    round(poisson_dispersion, 4),
    round(mae_improvement, 2),
    round(rmse_improvement, 2),
    round(mean_prediction_error, 4),
    sum(
      regression_test_predictions >
        maximum_training_purchases
    )
  )
)

print(regression_evaluation_summary, row.names = FALSE)



# ==========================================================
# 11. Model Evaluation
# ==========================================================

# 11.1 Consumer Segmentation Model Evaluation

# Evaluating whether the selected two-cluster
# solution provides meaningful consumer groups
# with sufficient representation.

print(cluster_profiles)

print(cluster_response)

# Assessing the difference in average spending
# between the identified consumer segments.

segment_spending_ratio <-
  cluster_profiles$Total_Spending[2] /
  cluster_profiles$Total_Spending[1]

print(round(segment_spending_ratio, 2))

# Evaluating differences in campaign acceptance
# to determine whether the identified segments
# support differentiated marketing strategies.

segment_response_difference <-
  cluster_response$Acceptance_Rate[2] -
  cluster_response$Acceptance_Rate[1]

print(round(segment_response_difference, 2))

# The selected segmentation model identifies
# two consumer groups with meaningful differences
# in spending, purchasing activity, web browsing
# and campaign acceptance.

# Retaining the original six predictors supports
# direct interpretation of consumer characteristics
# for business decision-making.

# The average silhouette score indicates weak
# cluster separation, suggesting that some
# consumer characteristics overlap between
# the identified segments.

# The segmentation results support differentiated
# marketing strategies but do not establish
# that the identified groups will remain stable
# over time.

# Future campaign testing is required to assess
# whether segment-specific marketing strategies
# improve consumer engagement and revenue.


# 11.2 Campaign Response Classification Model Evaluation

# Evaluating the number of correctly identified
# campaign responders and the remaining
# classification errors in the testing dataset.

classification_error_summary <- data.frame(
  Measure = c(
    "Correctly identified responders",
    "Correctly identified non-responders",
    "Incorrectly targeted non-responders",
    "Missed campaign responders"
  ),
  Consumers = c(
    test_TP,
    test_TN,
    test_FP,
    test_FN
  )
)

print(classification_error_summary, row.names = FALSE)

# Assessing the percentage of actual campaign
# responders missed by the selected model.

missed_response_rate <-
  test_FN / (test_TP + test_FN) * 100

print(round(missed_response_rate, 2))

# Evaluating the percentage of selected consumers
# who did not accept the campaign.

incorrect_targeting_rate <-
  test_FP / (test_TP + test_FP) * 100

print(round(incorrect_targeting_rate, 2))

# Comparing the observed campaign acceptance rate
# among selected consumers against the overall
# campaign acceptance rate in the testing dataset.

overall_test_response_rate <-
  mean(classification_test$Response == 1)

campaign_targeting_lift <-
  test_precision / overall_test_response_rate

print(round(overall_test_response_rate * 100, 2))

print(round(campaign_targeting_lift, 2))

# The adjusted logistic regression model addresses
# the separation issue identified during initial
# model fitting.

# Threshold optimization improves the identification
# of campaign responders while accepting additional
# false positive predictions during validation.

# The selected model provides better testing
# accuracy than the majority-class baseline.

# Some actual responders remain unidentified,
# while some selected consumers do not respond.

# The model supports campaign prioritization,
# but historical prediction performance does
# not establish future campaign profitability.

# A controlled marketing trial is required to
# measure actual improvements in campaign
# acceptance and consumer engagement.



# 11.3 Consumer Purchasing Activity Regression Model Evaluation

# Comparing average actual and predicted purchasing
# activity to assess whether the selected model
# systematically overestimates or underestimates
# consumer purchase counts.

regression_prediction_summary <- data.frame(
  Measure = c(
    "Average actual purchases",
    "Average predicted purchases",
    "Mean prediction error"
  ),
  Value = c(
    mean(actual_test_purchases),
    mean(regression_test_predictions),
    mean_prediction_error
  )
)

print(
  regression_prediction_summary,
  digits = 6,
  row.names = FALSE
)

# Evaluating the overall underestimation relative
# to the observed average purchasing activity.

relative_prediction_bias <-
  mean_prediction_error /
  mean(actual_test_purchases) * 100

print(round(relative_prediction_bias, 2))

# Assessing the percentage of testing predictions
# exceeding the maximum observed training
# purchase count.

high_prediction_percentage <-
  mean(
    regression_test_predictions >
      maximum_training_purchases
  ) * 100

print(round(high_prediction_percentage, 2))

# The selected Poisson regression model provides
# lower validation and testing prediction errors
# than the baseline model.

# Although negative binomial regression provides
# better training fit and dispersion results,
# Poisson regression produces lower validation
# prediction errors.

# The selected model slightly underestimates
# average purchasing activity in the testing data.

# Overdispersion and unusually high predictions
# remain limitations of the selected model.

# Dispersion-adjusted standard errors for the
# coefficients support more appropriate statistical
# interpretation but do not correct prediction errors.

# The model supports purchasing activity estimation
# and consumer prioritization, but future purchasing
# behavior requires additional temporal validation.

# The identified predictor relationships represent
# statistical associations rather than causal effects.

# 11.4 Outlier Sensitivity Assessment

# 11.4.1 Preparing Excluded Consumer Records

# Recovering the excluded consumer records to
# evaluate whether retaining them affects the
# selected analytical models.

sensitivity_data <- before_outlier_data[
  !before_outlier_data$ID %in% clean_data$ID,
]

print(dim(sensitivity_data))

print(
  sensitivity_data[, c("ID", "Year_Birth", "Income")]
)

# Applying the same feature engineering process
# to maintain consistency with the existing
# analytical datasets.

sensitivity_data$Total_Spending <-
  rowSums(sensitivity_data[, spending_columns])

sensitivity_data$Total_Purchases <-
  sensitivity_data$NumWebPurchases +
  sensitivity_data$NumCatalogPurchases +
  sensitivity_data$NumStorePurchases

sensitivity_data$Total_Children <-
  sensitivity_data$Kidhome +
  sensitivity_data$Teenhome

sensitivity_data$Total_Accepted_Campaigns <-
  sensitivity_data$AcceptedCmp1 +
  sensitivity_data$AcceptedCmp2 +
  sensitivity_data$AcceptedCmp3 +
  sensitivity_data$AcceptedCmp4 +
  sensitivity_data$AcceptedCmp5

sensitivity_data$Customer_Tenure <-
  as.numeric(
    reference_date - sensitivity_data$Dt_Customer
  )

# Maintaining consistent categorical groups
# and factor levels for model comparison.

sensitivity_data$Marital_Status[
  sensitivity_data$Marital_Status %in%
    c("Absurd", "Alone", "YOLO")
] <- "Other"

sensitivity_data$Education <- factor(
  sensitivity_data$Education,
  levels = levels(train_data$Education)
)

sensitivity_data$Marital_Status <- factor(
  sensitivity_data$Marital_Status,
  levels = levels(train_data$Marital_Status)
)

# Verifying that the recovered records are
# prepared consistently before model evaluation.

print(dim(sensitivity_data))

print(sum(is.na(sensitivity_data)))

print(
  sensitivity_data[, c(
    "ID",
    "Total_Spending",
    "Total_Purchases",
    "Total_Children",
    "Total_Accepted_Campaigns",
    "Customer_Tenure"
  )]
)

# 11.4.2 Consumer Segmentation Sensitivity Assessment

# Restoring the excluded consumer records to
# assess their influence on consumer segmentation.

sensitivity_segmentation_data <- rbind(
  segmentation_data,
  sensitivity_data[, names(segmentation_data)]
)

print(dim(sensitivity_segmentation_data))

# Standardizing the combined consumer records
# to maintain consistency with the original
# segmentation approach.

sensitivity_scaled_data <-
  scale(sensitivity_segmentation_data)

# Applying the same clustering settings to
# evaluate the influence of the excluded records.

set.seed(123)

sensitivity_kmeans <- kmeans(
  sensitivity_scaled_data,
  centers = 2,
  nstart = 25,
  iter.max = 100
)

# Assessing cluster separation after retaining
# the previously excluded consumer records.

sensitivity_distance <-
  dist(sensitivity_scaled_data)

sensitivity_silhouette <- cluster::silhouette(
  sensitivity_kmeans$cluster,
  sensitivity_distance
)

# Comparing segmentation quality before and
# after restoring the excluded consumer records.

segmentation_sensitivity_comparison <- data.frame(
  Measure = c(
    "Number of consumers",
    "Number of predictors",
    "Number of clusters",
    "Average silhouette score",
    "Between-cluster variation (%)",
    "Negative silhouette percentage"
  ),

  Without_Outliers = c(
    nrow(segmentation_data),
    ncol(segmentation_data),
    length(final_kmeans$size),
    round(mean(final_silhouette[, 3]), 4),
    round(
      final_kmeans$betweenss /
        final_kmeans$totss * 100, 2
    ),
    round(
      mean(final_silhouette[, 3] < 0) * 100, 2
    )
  ),

  With_Outliers = c(
    nrow(sensitivity_segmentation_data),
    ncol(sensitivity_segmentation_data),
    length(sensitivity_kmeans$size),
    round(mean(sensitivity_silhouette[, 3]), 4),
    round(
      sensitivity_kmeans$betweenss /
        sensitivity_kmeans$totss * 100, 2
    ),
    round(
      mean(sensitivity_silhouette[, 3] < 0) * 100, 2
    )
  )
)

print(
  segmentation_sensitivity_comparison,
  row.names = FALSE
)

# Reviewing the distribution of consumers
# across the clusters after restoring the
# excluded records.

print(sensitivity_kmeans$size)

print(
  round(
    sensitivity_kmeans$size /
      sum(sensitivity_kmeans$size) * 100, 2
  )
)


# 11.4.3 Campaign Response Classification Sensitivity Assessment

# Restoring the excluded consumer records to a
# separate training dataset to assess their
# influence on campaign response classification.

sensitivity_classification_train <- rbind(
  classification_train,
  sensitivity_data[, names(classification_train)]
)

print(dim(sensitivity_classification_train))

print(sum(is.na(sensitivity_classification_train)))

print(table(sensitivity_classification_train$Response))

# Applying the same adjusted logistic regression
# approach to maintain consistency with the
# selected classification model.

sensitivity_logistic_model <- glm(
  Response ~ .,
  data = sensitivity_classification_train,
  family = binomial(link = "logit"),
  method = brglm2::brglmFit,
  type = "AS_mean"
)

print(sensitivity_logistic_model$converged)

# Evaluating the influence of the excluded records
# using the unchanged validation dataset and
# previously selected classification threshold.

sensitivity_validation_probabilities <- predict(
  sensitivity_logistic_model,
  newdata = classification_validation,
  type = "response"
)

sensitivity_validation_predictions <- ifelse(
  sensitivity_validation_probabilities >= best_threshold,
  1,
  0
)

sensitivity_validation_confusion <- table(
  Actual = factor(
    classification_validation$Response,
    levels = c(0, 1)
  ),
  Predicted = factor(
    sensitivity_validation_predictions,
    levels = c(0, 1)
  )
)

print(sensitivity_validation_confusion)

# Assessing classification performance after
# retaining the previously excluded records.

sensitivity_TN <- sensitivity_validation_confusion["0", "0"]
sensitivity_FP <- sensitivity_validation_confusion["0", "1"]
sensitivity_FN <- sensitivity_validation_confusion["1", "0"]
sensitivity_TP <- sensitivity_validation_confusion["1", "1"]

sensitivity_accuracy <-
  (sensitivity_TP + sensitivity_TN) /
  sum(sensitivity_validation_confusion)

sensitivity_precision <- ifelse(
  sensitivity_TP + sensitivity_FP == 0,
  0,
  sensitivity_TP / (sensitivity_TP + sensitivity_FP)
)

sensitivity_recall <-
  sensitivity_TP / (sensitivity_TP + sensitivity_FN)

sensitivity_f1 <- ifelse(
  sensitivity_precision + sensitivity_recall == 0,
  0,
  2 * sensitivity_precision * sensitivity_recall /
    (sensitivity_precision + sensitivity_recall)
)

# Evaluating discrimination performance using
# the same validation consumers.

sensitivity_validation_roc <- pROC::roc(
  response = classification_validation$Response,
  predictor = sensitivity_validation_probabilities,
  levels = c(0, 1),
  direction = "<",
  quiet = TRUE
)

sensitivity_validation_auc <-
  pROC::auc(sensitivity_validation_roc)

# Comparing classification performance before
# and after restoring the excluded records.

classification_sensitivity_comparison <- data.frame(
  Measure = c(
    "Accuracy (%)",
    "Precision (%)",
    "Recall (%)",
    "F1 Score (%)",
    "ROC AUC"
  ),

  Without_Outliers = c(
    round(best_threshold_result$Accuracy * 100, 2),
    round(best_threshold_result$Precision * 100, 2),
    round(best_threshold_result$Recall * 100, 2),
    round(best_threshold_result$F1_Score * 100, 2),
    round(as.numeric(validation_auc), 4)
  ),

  With_Outliers = c(
    round(sensitivity_accuracy * 100, 2),
    round(sensitivity_precision * 100, 2),
    round(sensitivity_recall * 100, 2),
    round(sensitivity_f1 * 100, 2),
    round(as.numeric(sensitivity_validation_auc), 4)
  )
)

print(
  classification_sensitivity_comparison,
  row.names = FALSE
)

print(dim(sensitivity_classification_train))

print(sum(is.na(sensitivity_classification_train)))

print(table(sensitivity_classification_train$Response))

print(sensitivity_logistic_model$converged)

# 11.4.4 Consumer Purchasing Activity Regression Sensitivity Assessment

# Restoring the excluded consumer records to
# a separate training dataset to assess their
# influence on purchasing activity predictions.

sensitivity_regression_train <- rbind(
  regression_train,
  sensitivity_data[, names(regression_train)]
)

print(dim(sensitivity_regression_train))

print(sum(is.na(sensitivity_regression_train)))

# Applying the same Poisson regression approach
# to maintain consistency with the selected
# purchasing activity model.

sensitivity_poisson_model <- glm(
  Total_Purchases ~ .,
  data = sensitivity_regression_train,
  family = poisson(link = "log")
)

print(sensitivity_poisson_model$converged)

# Evaluating whether retaining the excluded
# records affects the dispersion of the
# purchasing activity model.

sensitivity_poisson_dispersion <-
  sum(
    residuals(
      sensitivity_poisson_model,
      type = "pearson"
    )^2
  ) / df.residual(sensitivity_poisson_model)

print(round(sensitivity_poisson_dispersion, 4))

# Generating purchasing activity predictions
# using the unchanged validation dataset.

sensitivity_regression_predictions <- predict(
  sensitivity_poisson_model,
  newdata = regression_validation,
  type = "response"
)

print(length(sensitivity_regression_predictions))

print(sum(is.na(sensitivity_regression_predictions)))

print(sum(!is.finite(sensitivity_regression_predictions)))

# Measuring prediction errors after retaining
# the previously excluded consumer records.

sensitivity_regression_metrics <-
  calculate_regression_metrics(
    actual_validation_purchases,
    sensitivity_regression_predictions
  )

print(round(sensitivity_regression_metrics, 4))

# Comparing model performance before and after
# restoring the excluded consumer records.

regression_sensitivity_comparison <- data.frame(
  Measure = c(
    "Training consumers",
    "Validation consumers",
    "Pearson dispersion",
    "Validation MAE",
    "Validation RMSE"
  ),

  Without_Outliers = c(
    nrow(regression_train),
    nrow(regression_validation),
    round(poisson_dispersion, 4),
    round(regression_validation_results["Poisson", "MAE"], 4),
    round(regression_validation_results["Poisson", "RMSE"], 4)
  ),

  With_Outliers = c(
    nrow(sensitivity_regression_train),
    nrow(regression_validation),
    round(sensitivity_poisson_dispersion, 4),
    round(sensitivity_regression_metrics["MAE"], 4),
    round(sensitivity_regression_metrics["RMSE"], 4)
  )
)

print(
  regression_sensitivity_comparison,
  row.names = FALSE
)

print(dim(sensitivity_regression_train))

print(sum(is.na(sensitivity_regression_train)))

print(sensitivity_poisson_model$converged)


# 11.5 Overall Model Evaluation

# Summarizing the performance of the selected
# analytical models in relation to the three
# analytical goals.

overall_model_evaluation <- data.frame(
  Analytical_Goal = c(
    "Consumer segmentation",
    "Campaign response classification",
    "Consumer purchasing activity"
  ),

  Selected_Model = c(
    "K-means clustering",
    "Adjusted logistic regression",
    "Poisson regression"
  ),

  Evaluation_Measure = c(
    "Average silhouette score",
    "Test ROC AUC",
    "Test MAE"
  ),

  Performance = c(
    round(mean(final_silhouette[, 3]), 4),
    round(as.numeric(test_auc), 4),
    round(regression_test_results["Poisson", "MAE"], 4)
  )
)

print(overall_model_evaluation, row.names = FALSE)

# Consumer Segmentation Evaluation:
# The two-cluster solution identifies consumer
# groups with different spending patterns and
# campaign acceptance rates. However, the low
# silhouette score indicates limited separation
# between the groups.

# Campaign Response Classification Evaluation:
# The adjusted logistic regression model provides
# useful discrimination between campaign responders
# and non-responders. The selected threshold improves
# responder identification, although some responders
# are still missed.

# Consumer Purchasing Activity Evaluation:
# The Poisson regression model produces lower
# testing prediction errors than the baseline.
# However, overdispersion and occasional large
# prediction errors remain limitations.

# Outlier Sensitivity Evaluation:
# Removing the four excluded records slightly
# improves segmentation quality and has minimal
# influence on classification performance.

# For purchasing activity regression, removing
# the excluded records reduces validation MAE
# and dispersion but increases validation RMSE.

# The original selected models are retained,
# while acknowledging the limitations identified
# through the sensitivity assessment.

# ==========================================================
# 12. Observation and Conclusion
# ==========================================================

# Consumer segmentation supports differentiated offers:
# lower-spending consumers with more children and frequent
# website visits can be considered for value-oriented offers;
# higher-spending consumers can be considered for premium
# or loyalty offers. Channel-use profiles help choose channels
# for trials, but purchase counts do not measure channel uplift.
# Weak silhouette separation limits confidence in the segments.

# Campaign classification supports prioritizing consumers whose
# predicted response probability exceeds the validation-selected
# threshold. The observed targeting lift describes historical
# holdout performance, not a proven increase in campaign response.

# Purchasing activity estimates can guide engagement planning.
# Income, household composition and tenure are associated with
# expected purchasing activity. Overdispersion and large errors
# limit individual forecasts; historical counts do not establish
# future purchasing behavior.

# Actual business improvements should be evaluated through
# controlled marketing trials, comparing acceptance, purchases
# per consumer and revenue with a suitable control group.
