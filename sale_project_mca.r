library(dplyr)
library(ggplot2)
library(lubridate)
library(tidyr)


# load data from csv in r.

df <- read.csv("C:/Users/ACER/OneDrive/Desktop/r/data/data.csv/data.csv")

# View Dataset
head(df)
tail(df)
str(df)
summary(df)
dim(df)
names(df)

#Check Missing Values
colSums(is.na(df))


# Remove Missing Values
df <- na.omit(df)

colSums(is.na(df))  # check after deleting null value.

# Check Duplicate Rows
sum(duplicated(df))  # number of duplicate.


#Remove Duplicates
df <- df %>%
     distinct()

sum(duplicated(df)) # check duplicate.



# Remove Invalid Values
#Remove zero/negative price
df <- df %>%
  filter(Quantity > 0)

df <- df %>%
  filter(UnitPrice > 0)

View(df)


# create col of totalAmount.
df <- df %>%
  mutate(TotalAmount = Quantity * UnitPrice)


# Detect Outliers
boxplot(df$TotalAmount)


Q1 <- quantile(df$TotalAmount, 0.25)
Q3 <- quantile(df$TotalAmount, 0.75)

IQR_value <- Q3 - Q1

lower <- Q1 - 1.5 * IQR_value
upper <- Q3 + 1.5 * IQR_value

boxplot(clean_df$TotalAmount)


# eda
# Sales Distribution

hist(log(df$TotalAmount))

# Top Selling Countries
df %>%
  group_by(Country) %>%
  summarise(TotalSales = sum(TotalAmount)) %>%
  arrange(desc(TotalSales))

# Top Customers
df %>%
  group_by(CustomerID) %>%
  summarise(TotalSpent = sum(TotalAmount)) %>%
  arrange(desc(TotalSpent))

# Most Sold Products
df %>%
  group_by(Description) %>%
  summarise(TotalQuantity = sum(Quantity)) %>%
  arrange(desc(TotalQuantity))

#Monthly Sales Trend
# First extract month:
df$Month <- format(df$InvoiceDate, "%m")

monthly_sales <- df %>%
  group_by(Month) %>%
  summarise(Sales = sum(TotalAmount))

monthly_sales


# Visualize Monthly Sales
ggplot(monthly_sales,
       aes(x = Month, y = Sales)) +
  geom_line() +
  geom_point()

# Correlation Analysis

cor(df$Quantity,
    df$UnitPrice)

#  Scatter Plot
ggplot(df,
       aes(x = Quantity,
           y = TotalAmount)) +
  geom_point()

# Top 10 Products Visualization
top_products <- df %>%
  group_by(Description) %>%
  summarise(TotalSales = sum(TotalAmount)) %>%
  arrange(desc(TotalSales)) %>%
  head(10)

ggplot(top_products,
       aes(x = reorder(Description, TotalSales),
           y = TotalSales)) +
  geom_bar(stat = "identity") +
  coord_flip()


# Phase 3 — Graphical Report / Data Visualization

library(ggplot2)
library(dplyr)

#1. Histogram
#Sales Distribution

ggplot(df,
       aes(x = log(TotalAmount))) +
  geom_histogram()

#2. Boxplot
#Detect Outliers

ggplot(df,
       aes(y = TotalAmount)) +
  geom_boxplot()


ggplot(df,
       aes(x = "",
           y = TotalAmount)) +
  geom_boxplot() +
  coord_flip()

# 3. Bar Chart
# Top 10 Countries by Sales

top_country <- df %>%
  group_by(Country) %>%
  summarise(Sales = sum(TotalAmount)) %>%
  arrange(desc(Sales)) %>%
  head(10)

ggplot(top_country,
       aes(x = reorder(Country, Sales),
           y = Sales)) +
  geom_bar(stat = "identity") +
  coord_flip()

# Scatter Plot
# Quantity vs TotalAmount

ggplot(df,
       aes(x = Quantity,
           y = TotalAmount)) +
  geom_point(alpha = 0.3)


ggplot(df,
       aes(x = Quantity,
           y = TotalAmount)) +
  geom_point(alpha = 0.3) +
  scale_x_log10() +
  scale_y_log10()


# Monthly Sales Trend
# Create Monthly Data

monthly_sales <- df %>%
  group_by(Month) %>%
  summarise(Sales = sum(TotalAmount))

# monthly sale by  Line Chart
ggplot(monthly_sales,
       aes(x = Month,
           y = Sales,
           group = 1)) +
  geom_line() +
  geom_point()


