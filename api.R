library(plumber)
library(dplyr)

# 1. Load data and train model
my_data <- read.csv("C:/Users/Anish/Downloads/Clean_Data.csv", na.strings = c("", "NA"))

rating_data <- my_data %>%
  select(-X, -Order_ID, -Customer_ID, -ends_with("_Scaled")) %>%
  filter(Quantity > 0, Order_Status == "Delivered") %>%
  mutate(Satisfied = ifelse(Customer_Rating >= 4, 1, 0)) %>%
  mutate(across(c(Product_Category, Country), as.factor))

logit_model <- glm(Satisfied ~ Product_Category + Unit_Price_USD + Discount_Percent + Quantity + Country,
                   data = rating_data, family = binomial)

# 2. Prediction Endpoint
#* @param category
#* @param price:numeric
#* @param discount:numeric
#* @param quantity:numeric
#* @param country
#* @get /predict
function(category, price, discount, quantity, country) {
  new_data <- data.frame(
    Product_Category = factor(category, levels = levels(rating_data$Product_Category)),
    Unit_Price_USD = as.numeric(price),
    Discount_Percent = as.numeric(discount),
    Quantity = as.numeric(quantity),
    Country = factor(country, levels = levels(rating_data$Country))
  )
  
  prob <- predict(logit_model, newdata = new_data, type = "response")
  
  list(
    probability = round(as.numeric(prob) * 100, 1),
    status = ifelse(prob >= 0.5, "Likely Satisfied (4-5 Stars)", "Risk of Low Rating (1-3 Stars)")
  )
}

# 3. Serve index.html directly from your folder
#* @assets C:/Users/Anish/OneDrive/Documents/mymodel /
list()
