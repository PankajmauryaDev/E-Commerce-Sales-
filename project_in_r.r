# =========================================================
# E-COMMERCE SALES PROJECT IN R
# PHASE 1 → DATA CLEANING
# =========================================================

# -------------------------------
# STEP 1 : LOAD LIBRARIES
# -------------------------------

library(dplyr)
library(ggplot2)
library(lubridate)
library(corrplot)

# -------------------------------
# STEP 2 : IMPORT DATASET
# -------------------------------

df <- read.csv("C:/Users/ACER/OneDrive/Desktop/r/data/data.csv/data.csv")


# View first rows
head(df)

# Structure of dataset
str(df)

# =========================================================
# 1. CHECK NULL VALUES AND DUPLICATES
# =========================================================

# Check null values in each column
colSums(is.na(df))

# Total null values
sum(is.na(df))

# Check duplicate rows
sum(duplicated(df))

# Remove duplicate rows
df <- distinct(df)

# =========================================================
# 2. CONVERT COLUMNS TO APPROPRIATE DATA TYPES
# =========================================================

# Convert Date column into Date type
df$Date <- as.Date(df$Date, format = "%d-%m-%Y")

# Convert Holiday column into factor
df$Holiday_Flag <- as.factor(df$Holiday_Flag)

# Check updated structure
str(df)

# =========================================================
# 3. ADD TEMPERATURE COLUMN IN CELSIUS
# =========================================================

# Formula:
# Celsius = (Fahrenheit - 32) * 5/9

df$Temperature_Celsius <- (df$Temperature - 32) * 5/9

# View new column
head(df$Temperature_Celsius)

# =========================================================
# 4. DETECT AND HANDLE OUTLIERS IN SALES COLUMN
# =========================================================

# Boxplot to visually detect outliers
boxplot(df$Weekly_Sales,
        main = "Weekly Sales Outliers",
        col = "lightblue")

# Calculate IQR
Q1 <- quantile(df$Weekly_Sales, 0.25)
Q3 <- quantile(df$Weekly_Sales, 0.75)

IQR_value <- IQR(df$Weekly_Sales)

# Lower and Upper limits
lower_limit <- Q1 - 1.5 * IQR_value
upper_limit <- Q3 + 1.5 * IQR_value

# Detect outliers
outliers <- df %>%
  filter(Weekly_Sales < lower_limit |
           Weekly_Sales > upper_limit)

# View outliers
outliers

# Handle outliers using capping
df$Weekly_Sales <- ifelse(df$Weekly_Sales > upper_limit,
                          upper_limit,
                          df$Weekly_Sales)

df$Weekly_Sales <- ifelse(df$Weekly_Sales < lower_limit,
                          lower_limit,
                          df$Weekly_Sales)

# =========================================================
# 5. CREATE HIGH SALES FLAG COLUMN
# =========================================================

# High sales means sales above average

average_sales <- mean(df$Weekly_Sales)

df$High_Sales_Flag <- ifelse(df$Weekly_Sales > average_sales,
                             "High",
                             "Normal")

# Convert into factor
df$High_Sales_Flag <- as.factor(df$High_Sales_Flag)

# View data
head(df)

# =========================================================
# PHASE 2 → EXPLORATORY DATA ANALYSIS (EDA)
# =========================================================

# =========================================================
# 1. BASIC STATISTICS FOR WEEKLY SALES
# =========================================================

mean_sales <- mean(df$Weekly_Sales)
min_sales  <- min(df$Weekly_Sales)
max_sales  <- max(df$Weekly_Sales)

mean_sales
min_sales
max_sales

# Complete summary
summary(df$Weekly_Sales)

# =========================================================
# 2. STORE WITH HIGHEST TOTAL & AVERAGE SALES
# =========================================================

store_sales <- df %>%
  group_by(Store) %>%
  summarise(
    Total_Sales = sum(Weekly_Sales),
    Average_Sales = mean(Weekly_Sales)
  )

# View result
store_sales

# Store with highest total sales
store_sales %>%
  arrange(desc(Total_Sales)) %>%
  head(1)

# Store with highest average sales
store_sales %>%
  arrange(desc(Average_Sales)) %>%
  head(1)

# =========================================================
# 3. PROPORTION OF HOLIDAY WEEKS
# =========================================================

holiday_prop <- prop.table(table(df$Holiday_Flag))

holiday_prop

# Percentage
holiday_prop * 100

# =========================================================
# 4. FUEL PRICE AND CPI CHANGES OVER TIME
# =========================================================

# Fuel Price Trend
ggplot(df, aes(x = Date, y = Fuel_Price)) +
  geom_line(color = "blue") +
  labs(title = "Fuel Price Trend")

# CPI Trend
ggplot(df, aes(x = Date, y = CPI)) +
  geom_line(color = "red") +
  labs(title = "CPI Trend")

# =========================================================
# 5. BEST PERFORMING WEEK
# =========================================================

best_week <- df %>%
  arrange(desc(Weekly_Sales)) %>%
  head(1)

best_week

# =========================================================
# 6. AVERAGE SALES PERFORMANCE BY STORE
# =========================================================

avg_sales_store <- df %>%
  group_by(Store) %>%
  summarise(Average_Sales = mean(Weekly_Sales))

avg_sales_store

# =========================================================
# PHASE 3 → GRAPHICAL REPORTS
# =========================================================

# =========================================================
# 1. SALES TREND OVER TIME
# =========================================================

ggplot(df, aes(x = Date, y = Weekly_Sales)) +
  geom_line(color = "darkgreen") +
  labs(title = "Weekly Sales Trend",
       x = "Date",
       y = "Sales")

# =========================================================
# 2. HOLIDAY VS REGULAR WEEK SALES
# =========================================================

ggplot(df,
       aes(x = Holiday_Flag,
           y = Weekly_Sales,
           fill = Holiday_Flag)) +
  geom_boxplot() +
  labs(title = "Holiday vs Regular Week Sales")

# =========================================================
# 3. CORRELATION BETWEEN FACTORS AND SALES
# =========================================================

# Select numerical columns
numeric_data <- df %>%
  select(Weekly_Sales,
         Temperature,
         Fuel_Price,
         CPI,
         Unemployment)

# Correlation matrix
cor_matrix <- cor(numeric_data)

# View matrix
cor_matrix

# Visualize correlation
corrplot(cor_matrix,
         method = "color",
         type = "upper")

# =========================================================
# 4. RANK STORES BY PERFORMANCE
# =========================================================

store_rank <- df %>%
  group_by(Store) %>%
  summarise(Total_Sales = sum(Weekly_Sales)) %>%
  arrange(desc(Total_Sales))

store_rank

# Bar chart
ggplot(store_rank,
       aes(x = reorder(Store, Total_Sales),
           y = Total_Sales)) +
  geom_bar(stat = "identity",
           fill = "steelblue") +
  coord_flip() +
  labs(title = "Store Ranking by Sales",
       x = "Store",
       y = "Total Sales")

# =========================================================
# PHASE 4 → BUSINESS DECISIONS
# =========================================================

# =========================================================
# 1. UNDERPERFORMING STORES
# =========================================================

# Find stores below overall average

overall_avg <- mean(store_rank$Total_Sales)

underperforming <- store_rank %>%
  filter(Total_Sales < overall_avg)

underperforming

# BUSINESS INSIGHT:
# Stores consistently below average may need:
# - marketing improvement
# - inventory optimization
# - restructuring
# - possible closure if losses continue

# =========================================================
# 2. INVENTORY PLANNING FOR HOLIDAYS
# =========================================================

holiday_sales <- df %>%
  group_by(Holiday_Flag) %>%
  summarise(Average_Sales = mean(Weekly_Sales))

holiday_sales

# BUSINESS INSIGHT:
# If holiday sales are higher,
# company should:
# - increase stock before holidays
# - improve staffing
# - run promotional campaigns

# =========================================================
# 3. EFFECT OF ECONOMIC FACTORS
# =========================================================

# Correlation with Weekly Sales

cor(df$Weekly_Sales, df$Fuel_Price)

cor(df$Weekly_Sales, df$CPI)

cor(df$Weekly_Sales, df$Unemployment)

# BUSINESS INSIGHT:
# Strong positive/negative correlation means
# economic factors affect sales.
# Weak correlation means little impact.

# =========================================================
# FINAL DATA VIEW
# =========================================================

head(df)

# Save cleaned dataset
write.csv(df,
          "Cleaned_Ecommerce_Data.csv",
          row.names = FALSE)
