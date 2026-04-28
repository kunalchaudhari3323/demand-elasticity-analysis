#Packages
library(tidyverse)
library(readxl)
library(lubridate)
library(car)
library(ggplot2)
library(lmtest)
library(sandwich)
library(scales)
library(gridExtra)
# 1. LOAD DATA 

# Adjust path as needed
SFF <- read_excel("E:/POA/FINAL/Main.xlsx")

glimpse(SFF)
summary(SFF)
# 2. DATA PREPARATION FOR EDA 

SFF <- SFF %>%
  mutate(
    # Clean product type and BYO markup
    Product_type_clean = tolower(Product_type),
    BYO_Markup = case_when(
      Product_type_clean == "base"        ~ `BYO-Base`,
      Product_type_clean == "enhanced"    ~ `BYO-Enhanced`,
      Product_type_clean == "workstation" ~ `BYO-Workstation`
    ),
    # Effective price: list price * (1 - discount) * promo factor
    Effective_Price = Total_price,
    # Logs for demand model
    log_Quantity = log(Quantity),
    log_Price    = log(Effective_Price),
    log_Income   = log(Household_Income),
    
    # Ensure factors
    Product_type = factor(Product_type),
    Sector       = factor(Sector),
    Country      = factor(Country),
    Month_name   = factor(Month_name, levels = month.name),
    Promotion    = factor(Promotion),
    MSP_usage    = factor(MSP_usage),
    Criticality  = factor(Criticality)
  )

# 2A. DISTRIBUTIONS

# Histogram/density: Quantity

q_mean <- mean(SFF$Quantity, na.rm = TRUE)
q_median <- median(SFF$Quantity, na.rm = TRUE)
p1 <- ggplot(SFF, aes(x = Quantity)) +
  geom_histogram(bins = 30, fill = "gold", color = "black", alpha = 0.7) +
  geom_vline(aes(xintercept = q_mean), color = "red", linewidth = 1) +
  geom_vline(aes(xintercept = q_median), color = "blue", linetype = "dashed", linewidth = 1) +
  labs(title = "Distribution of Quantity ",
       x = "Quantity (Units)", y = "Frequency") +
  theme_minimal()

p2 <- ggplot(SFF, aes(x = log(Quantity))) +
  geom_histogram(bins = 30, fill = "darkgreen", color = "black", alpha = 0.7) +
  labs(title = "Distribution of Log(Quantity)",
       x = "Log(Quantity)", y = "Frequency") +
  theme_minimal()

grid.arrange(p1, p2, ncol = 2)

# Final Unit Price Distribution by Product
ggplot(SFF, aes(x = Product_type, y = Total_price, fill = Product_type)) +
  geom_boxplot(alpha = 0.7) +
  labs(title = "Price Distribution by Product Type",
       x = "Product Type", y = "Final Unit Price ") +
  theme_minimal() +
  theme(legend.position = "none")

ggplot(SFF, aes(x = Household_Income), ) +
  geom_histogram(bins = 30, fill = "seagreen", color = "white") +
  labs(title = "Household Income Distribution", x = "Income", y = "Count") +
  theme_minimal()

ggplot(SFF, aes(x = Sentiment)) +
  geom_histogram(bins = 30, fill = "purple", color = "white") +
  labs(title = "Sentiment Distribution", x = "Sentiment score", y = "Count") +
  theme_minimal()
#Quantity by Promotion
ggplot(SFF, aes(x = Promotion, y = Quantity, fill = Promotion)) +
  geom_boxplot(alpha = 0.7) +
  labs(title = "Effect of Promotion on Quantity",
       x = "Promotion Active", y = "Quantity") +
  theme_minimal()

# 2. CATEGORICAL PROFILES

ggplot(SFF, aes(x = Product_type)) +
  geom_bar(fill = "steelblue") +
  labs(title = "Transactions by Product Type", x = "Product type", y = "Count") +
  theme_minimal()

ggplot(SFF, aes(x = Sector, y = Quantity, fill = Sector)) +
  geom_boxplot(alpha = 0.7) +
  labs(title = "Quantity Distribution by Sector",
       x = "Sector", y = "Quantity") +
  theme_minimal() +
  theme(legend.position = "none")

ggplot(SFF, aes(x = Country)) +
  geom_bar(fill = "seagreen") +
  labs(title = "Transactions by Country", x = "Country", y = "Count") +
  theme_minimal()

# 2C. KEY SCATTERPLOTS 

# Quantity vs Effective price (raw)
ggplot(SFF, aes(x = Effective_Price, y = Quantity, color = Product_type)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  labs(title = "Quantity vs Effective Price", x = "Effective Price", y = "Quantity") +
  theme_minimal()

# log-log demand by product type
ggplot(SFF, aes(x = log_Price, y = log_Quantity, color = Product_type)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", color = "red", se = FALSE) +
  facet_wrap(~ Product_type) +
  labs(title = "log(Quantity) vs log(Price) by Product Type",
       x = "log(Effective Price)", y = "log(Quantity)") +
  theme_minimal()

# Quantity vs Income and Sentiment
ggplot(SFF, aes(x = Household_Income, y = Quantity, color = Country)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", color = "red", se = FALSE) +
  labs(title = "Quantity vs Household Income", x = "Income", y = "Quantity") +
  theme_minimal()

ggplot(SFF, aes(x = Sentiment, y = Quantity, color = Country)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", color = "red", se = FALSE) +
  labs(title = "Quantity vs Sentiment", x = "Sentiment", y = "Quantity") +
  theme_minimal()

#CORRELATION

str(SFF)
# Select numeric variables for correlation
numeric_vars <- SFF %>%
  select(Quantity, log_Price, Sales_Discount, Promotion_Binary,
         Household_Income, Sentiment,  BYO_Markup, Warranty,
         Warranty_discount, MSP_Usage_Binary)

# Correlation matrix
cor_matrix <- cor(numeric_vars, use = "complete.obs")
corrplot(cor_matrix, method = "color",type = "lower", 
         addCoef.col = "black", number.cex = 0.9,
         tl.col = "black", tl.srt = 90,
         title = "Correlation Matrix of Key Variables",
         mar = c(0,0,2,0))



# 3. MAIN LOG-LOG DEMAND MODEL

# Use binary versions where appropriate
SFF <- SFF %>%
  mutate(
    Promotion_Binary  = as.numeric(Promotion_Binary),
    MSP_Usage_Binary  = as.numeric(MSP_Usage_Binary),
    Warranty          = as.numeric(Warranty)
  )

model_main <- lm(
  log_Quantity ~ log_Price+ Product_type+ Sector +
    BYO_Markup +
    log_Income + 
    Sentiment +
    MSP_Usage_Binary + 
    Warranty,
  data = SFF
)

summary(model_main)

# 3A. MULTICOLLINEARITY CHECK

vif_main <- car::vif(model_main)
vif_main

# 3B. PRICE ELASTICITY OF DEMAND 

price_elast  <- coef(model_main)["log_Price"]
price_se     <- summary(model_main)$coefficients["log_Price", "Std. Error"]
price_t      <- summary(model_main)$coefficients["log_Price", "t value"]
price_p      <- summary(model_main)$coefficients["log_Price", "Pr(>|t|)"]

ci_lower     <- price_elast - 1.96 * price_se
ci_upper     <- price_elast + 1.96 * price_se

cat("\n=== MAIN MODEL: PRICE ELASTICITY ===\n")
cat(sprintf("Elasticity (log_Quantity wrt log_Price): %.4f\n", price_elast))
cat(sprintf("Std. Error: %.4f | t: %.2f | p: %.4f\n", price_se, price_t, price_p))
cat(sprintf("95%% CI: [%.4f, %.4f]\n", ci_lower, ci_upper))
cat(sprintf("Interpretation: 1%% increase in price -> %.3f%% change in quantity.\n",
            1 * price_elast))

# 3C. MAIN DRIVERS OF DEMAND 

coef_table <- summary(model_main)$coefficients
sig_vars   <- coef_table[coef_table[, "Pr(>|t|)"] < 0.05, , drop = FALSE]
sig_ranked <- sig_vars[order(-abs(sig_vars[, "t value"])), ]

cat("\n=== MAIN MODEL: SIGNIFICANT DRIVERS (p < 0.05) ===\n")
print(sig_ranked)

# 3D. CATEGORY DIFFERENCES (SECTOR, PRODUCT TYPE) 

# Sector differences (joint test)
sector_terms <- grep("^Sector", names(coef(model_main)), value = TRUE)
if (length(sector_terms) > 0) {
  sector_hyp <- paste0(sector_terms, " = 0")
  cat("\n=== JOINT TEST: SECTOR EFFECTS ===\n")
  print(car::linearHypothesis(model_main, sector_hyp))
}

# Product_type differences (joint test)
ptype_terms <- grep("^Product_type", names(coef(model_main)), value = TRUE)
if (length(ptype_terms) > 0) {
  ptype_hyp <- paste0(ptype_terms, " = 0")
  cat("\n=== JOINT TEST: PRODUCT TYPE EFFECTS ===\n")
  print(car::linearHypothesis(model_main, ptype_hyp))
}


#SEASONAL ADJUSTMENT - TEMPORAL PATTERNS



monthly_summary <- SFF %>%
  group_by(Month) %>%
  summarise(
    Total_Quantity = sum(Quantity),
    Total_Revenue = sum(Revenue),
    .groups = "drop"
  )

ggplot(monthly_summary, aes(x = Month, y = Total_Quantity)) +
  geom_line(size = 1, color = "steelblue") +
  geom_point(size = 3, color = "darkblue") +
  scale_x_continuous(breaks = 1:12, labels = unique(monthly_summary$Month)) +
  labs(title = "Monthly Sales Volume throughout year",
       x = "Month", y = "Total Units Sold") +
  theme_minimal() 


sector_monthly <- SFF %>%
  group_by(Month, Sector) %>%
  summarise(Total_Quantity = sum(Quantity), .groups = "drop")

ggplot(sector_monthly, aes(x = Month, y =  Total_Quantity, color = Sector)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = 1:12) +
  labs(title = "Monthly Sales by Sector",
       x = "Month", y = "Total Units Sold") +
  theme_minimal()




SFF <- SFF %>%
  mutate(
    Seasonal_Adjustment = case_when(
      Sector == "Retail"    & Month_name %in% c("September", "December") ~ 2.0,
      Sector == "Retail"    & Month_name == "January"                    ~ 0.5,
      Sector == "Education" & Month_name %in% c("July", "August")        ~ 2.0,
      TRUE ~ 1.0
    ),
    Adjusted_Quantity = Quantity / Seasonal_Adjustment,
    log_Adj_Quantity  = log(Adjusted_Quantity)
  )


# 4A. SEASONAL MODEL 
model_seasonal <- lm(
  
    log_Adj_Quantity ~ log_Price + Product_type + Sector +
    
    Promotion_Binary + Warranty +
    
    log_Income + Sentiment + MSP_Usage_Binary,
  
  data = SFF
)

summary(model_seasonal)

# 4B. ELASTICITY IN SEASONAL MODEL

price_elast_season  <- coef(model_seasonal)["log_Price"]
price_se_season     <- summary(model_seasonal)$coefficients["log_Price", "Std. Error"]
price_t_season      <- summary(model_seasonal)$coefficients["log_Price", "t value"]
price_p_season      <- summary(model_seasonal)$coefficients["log_Price", "Pr(>|t|)"]

ci_lower_season     <- price_elast_season - 1.96 * price_se_season
ci_upper_season     <- price_elast_season + 1.96 * price_se_season

cat("\n=== SEASONAL MODEL: PRICE ELASTICITY ===\n")
cat(sprintf("Elasticity (log_Adj_Quantity wrt log_Price): %.4f\n", price_elast_season))
cat(sprintf("Std. Error: %.4f | t: %.2f | p: %.4f\n",
            price_se_season, price_t_season, price_p_season))
cat(sprintf("95%% CI: [%.4f, %.4f]\n", ci_lower_season, ci_upper_season))

# 4C. COMPARE MAIN VS SEASONAL MODELS ------------------------------------

comp <- data.frame(
  Coefficient = c("Price Elasticity", "R-squared", "Adj. R-squared", "F-statistic"),
  Main_Model = c(
    price_elast,
    summary(model_main)$r.squared,
    summary(model_main)$adj.r.squared,
    summary(model_main)$fstatistic[1]
  ),
  Seasonal_Model = c(
    price_elast_season,
    summary(model_seasonal)$r.squared,
    summary(model_seasonal)$adj.r.squared,
    summary(model_seasonal)$fstatistic[1]
  )
)

comp$Change     <- comp$Seasonal_Model - comp$Main_Model
comp$Pct_Change <- (comp$Change / abs(comp$Main_Model)) * 100

cat("\n=== MODEL COMPARISON: MAIN vs SEASONAL ===\n")
print(comp)
