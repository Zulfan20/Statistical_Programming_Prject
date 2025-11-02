# Install packages if you haven't already
install.packages("dplyr")
install.packages("tidyr")
install.packages("lubridate")
# Load packages
library(dplyr)
library(tidyr)
library(lubridate)

#--------------------------------------------------------------------------
# Question 1.i: Import all four datasets and filter sales for 2017 and 2018.
#--------------------------------------------------------------------------
print("--- Answering Question 1.i ---") 

sales <- read.csv("sales.csv")
products <- read.csv("products.csv")
inventory <- read.csv("inventory.csv")
stores <- read.csv("stores.csv")


sales$Year <- year(ymd(sales$Date))
sales_2017 <- sales %>% filter(Year == 2017)
sales_2018 <- sales %>% filter(Year == 2018)


num_transactions_2017 <- nrow(sales_2017)
num_transactions_2018 <- nrow(sales_2018)

print(paste("Total Transactions in 2017:", num_transactions_2017))
print(paste("Total Transactions in 2018:", num_transactions_2018))


#--------------------------------------------------------------------------
# Question 1.ii: Calculate the total revenue for each product in the sales data. Which ProductId has the highest 
# total revenue? Filter the ProductName of that ProductId from products data and filter the 
# StoreId of that product in inventory data.  
#--------------------------------------------------------------------------
print("--- Answering Question 1.ii ---")

sales$Date <- as.Date(sales$Date, format="%Y-%m-%d")
sales$Month <- month(sales$Date, label = TRUE) 
# Change the product_price to numeric datatype
products$Product_Price <- gsub("\\$", "", products$Product_Price)
products$Product_Price <- as.numeric(products$Product_Price)
products$Product_Cost <- gsub("\\$", "", products$Product_Cost)
products$Product_Cost <- as.numeric(products$Product_Cost)
# Create a lookup table for product prices
product_price_lookup <- products %>%
  select(Product_ID, Product_Price)

# Use the lookup to assign correct prices to each sale transaction
sales$Product_Price <- product_price_lookup$Product_Price[match(sales$Product_ID, product_price_lookup$Product_ID)]

# Now calculate total revenue correctly
total_revenue <- sales %>%
  group_by(Product_ID) %>%
  summarize(TotalRevenue = sum(Product_Price * Units, na.rm = TRUE))

print(total_revenue)

# Identify the highest revenue ProductId
highest_revenue_product <- total_revenue %>%
  filter(TotalRevenue == max(TotalRevenue)) %>%
  select(Product_ID)
print(highest_revenue_product)

# Identify the highest revenue Product name from products
highest_product_name <- products %>%
  filter(Product_ID == highest_revenue_product$Product_ID) %>%
  select(Product_Name)
print(highest_product_name)

# Identify the store_id of highest product revenue
highest_store_id <- inventory %>%
  filter(Product_ID == highest_revenue_product$Product_ID) %>%
  select(Store_ID)
print(highest_store_id)

#--------------------------------------------------------------------------
# Question 1.iii: In how many cities and distribution locations are the stores operating? Identify the total 
# quantity of each product distributed in each city 
#--------------------------------------------------------------------------
print("--- Answering Question 1.iii ---")

# Identify how many cities
num_cities <- stores %>%
  distinct(Store_City) %>%
  nrow()

# Identify how many location
num_locations <- stores %>%
  distinct(Store_Location) %>%
  nrow()

print(paste("Total Cities:", num_cities))
print(paste("Total Distribution Locations:", num_locations))

# Product Quantities by City
# Merge inventory with store data based on Store_ID
product_city_distribution <- inventory %>%
  left_join(stores, by = "Store_ID") %>%
  group_by(Store_City, Product_ID) %>%
  summarize(TotalStock = sum(Stock_On_Hand, na.rm = TRUE))

# View the result of Product Quantities by City
print(product_city_distribution)

#--------------------------------------------------------------------------
# Question 1.iv: Group  the  inventory  data  by  StoreId  and  summarize  the  average QuantityAvailable across 
# all products. Which StoreId has the lowest average quantity available?   
#--------------------------------------------------------------------------
print("--- Answering Question 1.iv ---")

# Summarize average quantity available per Store_ID
average_quantity <- inventory %>%
  group_by(Store_ID) %>%
  summarize(AverageQuantityAvailable = mean(Stock_On_Hand, na.rm = TRUE))

# Identify the Store_ID with the lowest average quantity
lowest_avg_store <- average_quantity %>%
  filter(AverageQuantityAvailable == min(AverageQuantityAvailable)) %>%
  select(Store_ID)

# View the results
print(average_quantity)
print(paste("Store_ID with the lowest average quantity available:", lowest_avg_store$Store_ID))

#--------------------------------------------------------------------------
# Question 1.v: Identify the total sales/profit by month. Identify the store and location that had the highest and 
# lowest total sales and profit. Which city had the highest/lowest sales and profit?  
#--------------------------------------------------------------------------
print("--- Answering Question 1.v  ---")


# sales monthly for year 2017
# Convert Date to a proper format
print("showing per month only for year 2017")
sales_2017$Date <- as.Date(sales_2017$Date, format="%Y-%m-%d")
# sales_2017$Product_Cost <- as.numeric(gsub("\\$", "", sales_2017$Product_Cost))
# sales_2017$Product_Price <- as.numeric(gsub("\\$", "", sales_2017$Product_Price))

# Extract the Month from Date
sales_2017$Month <- month(sales_2017$Date, label = TRUE)  # 'label = TRUE' gives abbreviated month names
product_cost_lookup <- products %>%
  select(Product_ID, Product_Price, Product_Cost)

# Lookup product price and cost in sales_2017 dataset
sales$Product_Price <- product_cost_lookup$Product_Price[match(sales$Product_ID, product_cost_lookup$Product_ID)]
sales$Product_Cost <- product_cost_lookup$Product_Cost[match(sales$Product_ID, product_cost_lookup$Product_ID)]

sales_by_month <- sales %>%
  group_by(Month) %>%
  summarize(TotalSales = sum(Product_Price * Units, na.rm = TRUE),
            TotalProfit = sum((Product_Price - Product_Cost) * Units, na.rm = TRUE))
print(sales_by_month)

# Identify highest and lowest storeID and location sales
store_sales <- sales %>%
  left_join(stores, by = "Store_ID") %>%
  group_by(Store_ID, Store_Name, Store_Location) %>%
  summarize(TotalSales = sum(Product_Price * Units, na.rm = TRUE),
            TotalProfit = sum((Product_Price - Product_Cost) * Units, na.rm = TRUE)) %>%
  ungroup() # IMPORTANT: Remove grouping after summarizing

# Identify the highest sales store (now with assured numeric sorting)
highest_sales_store <- store_sales %>%
  arrange(desc(TotalSales)) %>% # Sort the entire dataframe by TotalSales in descending order
  slice(1)                    # Take only the first row (the highest)
lowest_sales_store <- store_sales %>%
  arrange(TotalSales) %>%
  slice(1)

# Print the highest and lowest sales store
print(highest_sales_store)
print(lowest_sales_store)

# Identify highest and lowest city sales
city_sales <- sales %>%
  left_join(stores, by = "Store_ID") %>%
  group_by(Store_City) %>%
  summarize(TotalSales = sum(Product_Price * Units, na.rm = TRUE),
            TotalProfit = sum((Product_Price - Product_Cost) * Units, na.rm = TRUE))

# Identify the highest and lowest performing cities
highest_sales_city <- city_sales %>% arrange(desc(TotalSales)) %>% slice(1)
lowest_sales_city <- city_sales %>% arrange(TotalSales) %>% slice(1)

print(highest_sales_city)
print(lowest_sales_city)

#--------------------------------------------------------------------------
# Question 1.vi: Arrange the product information dataset in descending order of ProductCost. Then  use tidyr to 
# separate the ProductName into two  columns: Product  and Brand, where the Brand is the 
# substring following the '-' character. What is the Brand of the third most expensive product?    
#--------------------------------------------------------------------------
print("--- Answering Question 1.vi ---")

library(tidyr)
sorted_products <- products %>%
  arrange(desc(Product_Cost))
sorted_products <- sorted_products %>%
  extract(Product_Name, into = c("Product", "Brand"), regex = "(.+)\\s+(\\S+)", remove = FALSE)
sorted_products <- sorted_products %>%
  mutate(Brand = ifelse(is.na(Brand), Product_Name, Brand),
         Product = ifelse(is.na(Product), Product_Name, Product))
third_most_expensive_brand <- sorted_products$Brand[3]
print(third_most_expensive_brand)

#--------------------------------------------------------------------------
# Question 1.vii: Using the dplyr package, analyze the price elasticity of demand for products in the  retail chain.  
# For this,  you  will  need  to create  a metric  that measures the percentage  change  in  quantity  
# sold  (Quantity)  in  response  to  a  percentage change in UnitPrice. To do this, first, calculate 
# the average price and quantity sold for each product. Then, find the percentage changes
# between consecutive time  periods.  Discuss  which  products  are  most  and  least  sensitive  to  
# price changes and how this could influence future pricing strategies.   
#--------------------------------------------------------------------------
print("--- Answering Question 1.vii ---")

monthly_product_stats <- sales %>%
  group_by(Product_ID, Month) %>%
  summarise(
    AvgPrice = mean(Product_Price, na.rm = TRUE),
    TotalQuantity = sum(Units),
    .groups = 'drop'
  ) %>%
  arrange(Product_ID, Month)

# Group by "Product_ID"
elasticity_data <- monthly_product_stats %>%
  group_by(Product_ID) %>%
  mutate(
    Pct_Change_Price = (AvgPrice - lag(AvgPrice, 1)) / lag(AvgPrice, 1),
    Pct_Change_Quantity = (TotalQuantity - lag(TotalQuantity, 1)) / lag(TotalQuantity, 1)
  ) %>%
  filter(!is.na(Pct_Change_Price) & !is.na(Pct_Change_Quantity))

elasticity_data <- elasticity_data %>%
  mutate(Elasticity = Pct_Change_Quantity / (Pct_Change_Price + 1e-9))


# Group by "Product_ID"
product_elasticity_summary <- elasticity_data %>%
  group_by(Product_ID) %>%
  summarise(AverageElasticity = mean(Elasticity, na.rm = TRUE)) %>%
  filter(!is.nan(AverageElasticity))

print("Top 5 Most Price-Sensitive Products (most elastic):")
print(head(product_elasticity_summary %>% arrange(AverageElasticity)))
print("Top 5 Least Price-Sensitive Products (most inelastic):")
print(head(product_elasticity_summary %>% arrange(desc(AverageElasticity))))



