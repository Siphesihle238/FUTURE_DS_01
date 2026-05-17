library(tidyverse)
library(lubridate)
library(scales)
library(DBI)
library(RSQLite)
df<-data
head(df)
colnames(df)
nrow(df)
str(df)
#Check for missing values
colSums(is.na(df))
df_clean <- df
# Remove missing values
df_clean <- df_clean %>% drop_na(CustomerID, Description)
# Remove cancelled orders
df_clean <- df_clean %>% filter(!grepl("^C", as.character(InvoiceNo)))
# Remove negative/zero values
df_clean <- df_clean %>% filter(Quantity > 0, UnitPrice > 0)
# Fix date column
df_clean$InvoiceDate <- mdy_hm(df_clean$InvoiceDate)
# Add Revenue column
df_clean$Revenue <- df_clean$Quantity * df_clean$UnitPrice
# Add Month column
df_clean$Month <- format(df_clean$InvoiceDate, "%Y-%m")
cat("✅ Data Cleaned!\n")
cat("Clean rows:", nrow(df_clean), "\n")
head(df_clean)
colSums(is.na(df_clean))
conn <- dbConnect(RSQLite::SQLite(), "sales.db")
dbWriteTable(conn, "sales", df_clean, overwrite = TRUE)
revenue_trend <- dbGetQuery(conn, "SELECT Month, ROUND(SUM(Revenue), 2) AS Total_Revenue FROM sales
GROUP BY Month ORDER BY Month")
ggplot(revenue_trend, aes(x = Month, y = Total_Revenue, group = 1)) + geom_line(color = "steelblue", linewidth = 1.2) +
  geom_point(color = "steelblue", size = 2.5) +
  scale_y_continuous(labels = comma) +
  labs(title = "Monthly Revenue Trend",
       x = "Month", y = "Revenue (£)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave("revenue_trend.png", width = 12, height = 5)
top_products <- dbGetQuery(conn, "SELECT Description,SUM(Quantity) AS Units_Sold,ROUND(SUM(Revenue), 2) AS Total_Revenue
FROM sales GROUP BY Description ORDER BY Total_Revenue DESC LIMIT 10")
ggplot(top_products, aes(x = Total_Revenue, y = reorder(Description, Total_Revenue))) +
  geom_bar(stat = "identity", fill = "darkorange") +
  scale_x_continuous(labels = comma) +
  labs(title = "Top 10 Products by Revenue",
       x = "Revenue (£)", y = "Product") + theme_minimal()
by_country <- dbGetQuery(conn, "SELECT Country,ROUND(SUM(Revenue), 2) AS Total_Revenue FROM sales
GROUP BY Country ORDER BY Total_Revenue DESC LIMIT 10")
ggsave("top_products.png", width = 12, height = 6)
ggplot(by_country, aes(x = Total_Revenue, y = reorder(Country, Total_Revenue))) +
  geom_bar(stat = "identity", fill = "red") +
  scale_x_continuous(labels = comma) +
  labs(title = "Revenue by Country",
       x = "Revenue (£)", y = "Country") + theme_minimal()
ggsave("revenue_by_country.png", width = 10, height = 6)
summary <- dbGetQuery(conn, "SELECT COUNT(DISTINCT InvoiceNo) AS Total_Orders,COUNT(DISTINCT CustomerID) AS Total_Customers,
COUNT(DISTINCT Description) AS Total_Products,ROUND(SUM(Revenue), 2) AS Total_Revenue,ROUND(AVG(Revenue), 2) AS Avg_Order_Value
FROM sales")
cat("📊 Business Summary:\n")
print(summary)
