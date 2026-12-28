
# 1. Install packages if not already installed (uncomment the line below if needed)
# install.packages(c("dplyr", "lubridate", "randomForest"))

library(dplyr)
library(lubridate)
library(randomForest)

# 2. Load and clean the data
my_data <- read.csv("C:/Users/Anish/Downloads/Clean_Data.csv", na.strings = c("", "NA"))

rating_data <- my_data %>%
  select(-X, -Order_ID, -Customer_ID, -ends_with("_Scaled")) %>%
  filter(Quantity > 0, Order_Status == "Delivered") %>%
  mutate(
    Order_Date = parse_date_time(Order_Date, orders = c("ymd", "mdy", "dmy")),
    Order_Month = factor(month(Order_Date, label = TRUE)),
    Total_Spend = Quantity * Unit_Price_USD * (1 - Discount_Percent / 100)
  ) %>%
  mutate(across(c(Product_Category, Product_Name, Payment_Method, 
                  Shipping_City, Country), as.factor))

# 3. Split into 80% Train and 20% Test sets
set.seed(123)
train_idx <- sample(1:nrow(rating_data), 0.8 * nrow(rating_data))
train_rating <- rating_data[train_idx, ]
test_rating  <- rating_data[-train_idx, ]

# 4. Run Linear Regression (lm)
lm_rating <- lm(Customer_Rating ~ Product_Name + Unit_Price_USD + Discount_Percent + 
                  Quantity + Total_Spend + Payment_Method + Country, 
                data = train_rating)

lm_preds <- predict(lm_rating, newdata = test_rating)
lm_rmse <- sqrt(mean((test_rating$Customer_Rating - lm_preds)^2))

# 5. Run Random Forest
rf_rating <- randomForest(Customer_Rating ~ Product_Name + Unit_Price_USD + Discount_Percent + 
                            Quantity + Total_Spend + Payment_Method + Country + Order_Month,
                          data = train_rating,
                          ntree = 100,
                          na.action = na.omit)

rf_preds <- predict(rf_rating, newdata = test_rating)
rf_rmse <- sqrt(mean((test_rating$Customer_Rating - rf_preds)^2, na.rm = TRUE))

# 6. Print Results
cat("Linear Regression RMSE:", round(lm_rmse, 4), "\n")
cat("Random Forest RMSE:    ", round(rf_rmse, 4), "\n")
cat("Linear Regression Exact Star Accuracy:", round(mean(round(lm_preds) == test_rating$Customer_Rating) * 100, 2), "%\n")
cat("Random Forest Exact Star Accuracy:    ", round(mean(round(rf_preds) == test_rating$Customer_Rating, na.rm = TRUE) * 100, 2), "%\n")