# GourmetHub | Consumer Behavior Analytics

## Project Overview
An end-to-end data analytics project focused on understanding consumer purchasing behavior, identifying valuable customer segments, and improving marketing campaign targeting using R.

## Business Objectives
- Identify meaningful customer segments.
- Predict customer responses to marketing campaigns.
- Estimate purchasing activity and support customer engagement strategies.

## Tools and Techniques
- R and RStudio
- Data Cleaning and Preprocessing
- Exploratory Data Analysis
- Feature Engineering
- K-Means Clustering
- Bias-Reduced Logistic Regression
- Poisson and Negative Binomial Regression
- Model Validation and Performance Evaluation

## Key Results

| Evaluation Measure | Result |
|---|---:|
| Customer Records Analyzed | 2,236 |
| Customer Segments | 2 |
| Classification Test Accuracy | 89.02% |
| Classification Test ROC AUC | 0.9075 |
| Classification Test Recall | 68.63% |
| Purchase Prediction MAE | 3.5979 |
| MAE Reduction vs. Baseline | 41.84% |

## Analytical Visualizations

### Customer Purchasing Behavior
![Product Spending](visualizations/02-product-spending.png)

### Campaign Acceptance
![Campaign Acceptance](visualizations/04-campaign-acceptance.png)

### Customer Segmentation
![Silhouette Analysis](visualizations/08-silhouette-analysis.png)

### Classification Model Performance
![Validation ROC Curve](visualizations/09-validation-roc-curve.png)

[View all project visualizations](visualizations/)

## Business Recommendations
- Develop personalized promotions for different customer segments.
- Prioritize likely campaign responders to improve targeting efficiency.
- Test relevant offers to re-engage customers with lower purchasing activity.
- Validate proposed marketing strategies through controlled pilot campaigns.

## How to Run the Project

### Requirements
- R and RStudio
- Consumer_Data.csv (authorized copy)

### R Packages
- cluster
- brglm2
- car
- pROC
- MASS

### Execution Steps
1. Download or clone the repository.
2. Place Consumer_Data.csv in the project directory.
3. Set the working directory in RStudio.
4. Open the GourmetHub R script.
5. Run the complete script using Source.

The script installs missing required packages and performs
data preparation, exploratory analysis, model development,
validation, testing, and sensitivity analysis.

## Project Limitations
The customer segments overlap, and predictive performance on historical data does not guarantee future campaign results. Further business testing is recommended.

## Data Availability
The original coursework dataset is subject to its applicable sharing restrictions.

## Academic Achievement
Completed as a Master's in Data Analytics practicum project at Webster University, earning 91.6% overall and 100% on the final presentation.

## Author
Kandula Hari Priya
