# ================================================
# PROJECT: ADVANCED FEATURE ENGINEERING ON SALES DATA
# ================================================

# --------- 0. Load necessary packages ---------
library(readxl)
library(dplyr)
library(lubridate)
library(ggplot2)
library(janitor)
library(caret)
library(tidyr)

# --------- 1. Locate and load the Excel file ---------
path <- "sales_dataset_wide.xlsx"

if (!file.exists(path)) {
  xlsx_files <- list.files(pattern = "\\.xlsx$", full.names = TRUE)
  if (length(xlsx_files) == 1) {
    path <- xlsx_files[1]
    cat("Using Excel file found in the folder: ", path, "\n")
  } else {
    stop(
      "File not found. Put the Excel file in the working directory ",
      "or rename it to 'sales_dataset_wide.xlsx'."
    )
  }
}

df <- read_excel("C:/Users/DELL/Desktop/projet ADA/sales_dataset_wide (1).xlsx") %>% clean_names()

required_cols <- c(
  "order_id", "order_date", "ship_date", "ship_mode",
  "customer_id", "customer_name", "segment", "region",
  "category", "sales", "quantity"
)

missing_cols <- setdiff(required_cols, names(df))
if (length(missing_cols) > 0) {
  stop("Missing required columns: ", paste(missing_cols, collapse = ", "))
}

cat("Initial dataset dimensions:\n")
print(dim(df))

# --------- 2. Handle missing values and parse dates ---------
df <- df %>%
  drop_na(
    order_id, order_date, ship_date, ship_mode,
    customer_id, customer_name, segment, region,
    category, sales, quantity
  ) %>%
  mutate(
    order_date = dmy(order_date),
    ship_date  = dmy(ship_date)
  ) %>%
  filter(!is.na(order_date), !is.na(ship_date))

# --------- 3. Date processing and numerical features ---------
df <- df %>%
  mutate(
    order_month = month(order_date, label = TRUE, abbr = FALSE),
    order_day = day(order_date),
    order_weekday = wday(order_date, label = TRUE, week_start = 1),
    shipping_duration = as.numeric(difftime(ship_date, order_date, units = "days")),
    price_per_unit = if_else(quantity > 0, sales / quantity, NA_real_),
    log_sales = log1p(sales),
    sales_category = case_when(
      sales < 100  ~ "Low",
      sales < 500  ~ "Medium",
      sales < 1000 ~ "High",
      TRUE         ~ "Very High"
    ),
    sales_category = factor(
      sales_category,
      levels = c("Low", "Medium", "High", "Very High")
    )
  )

# --------- 4. RFM analysis ---------
cat("\n-- Calcul RFM...\n")

reference_date <- max(df$order_date, na.rm = TRUE) + days(1)

rfm <- df %>%
  group_by(customer_id, customer_name, segment) %>%
  summarise(
    Recency   = as.numeric(reference_date - max(order_date, na.rm = TRUE)),
    Frequency = n_distinct(order_id),
    Monetary  = sum(sales, na.rm = TRUE),
    .groups   = "drop"
  ) %>%
  mutate(
    R_score = ntile(-Recency, 5),
    F_score = ntile(Frequency, 5),
    M_score = ntile(Monetary, 5),
    RFM_score = R_score * 100 + F_score * 10 + M_score,
    RFM_sum   = R_score + F_score + M_score,
    rfm_segment = case_when(
      R_score >= 4 & F_score >= 4 & M_score >= 4 ~ "Champions",
      R_score >= 3 & F_score >= 3                ~ "Clients Fidèles",
      R_score >= 4 & F_score <= 2                ~ "Nouveaux Clients",
      R_score >= 3 & F_score >= 2 & M_score >= 3 ~ "Clients Potentiels",
      R_score <= 2 & F_score >= 3                ~ "À Risque",
      R_score <= 2 & F_score >= 2                ~ "Ne Pas Perdre",
      R_score <= 1 & F_score <= 1                ~ "Inactifs",
      TRUE                                       ~ "Autres"
    ),
    rfm_segment = factor(
      rfm_segment,
      levels = c(
        "Champions", "Clients Fidèles", "Clients Potentiels",
        "Nouveaux Clients", "À Risque", "Ne Pas Perdre", "Inactifs", "Autres"
      )
    )
  )

cat("Distribution des segments RFM :\n")
print(table(rfm$rfm_segment))

# --------- 6. Categorical encoding ---------
df <- df %>%
  mutate(across(c(ship_mode, segment, category, sales_category), as.factor))

dummy_model <- dummyVars(~ ship_mode + segment + category + sales_category, data = df, fullRank = TRUE)
dummy_df <- as.data.frame(predict(dummy_model, newdata = df))
dummy_df <- clean_names(dummy_df)

df_final <- bind_cols(df, dummy_df) %>%
  select(-all_of(c("ship_mode", "segment", "category", "sales_category")))

# --------- 7. Normalization ---------
scale_cols <- c(
  "quantity", "price_per_unit", "shipping_duration",
  "recency", "total_orders", "total_spent", "avg_basket"
)

df_final <- df_final %>%
  mutate(across(
    any_of(scale_cols),
    ~ as.numeric(scale(.)),
    .names = "scaled_{.col}"
  )) %>%
  drop_na(starts_with("scaled_"))

# --------- 8. Save processed dataset ---------
write.csv(df_final, "final_sales_data_processed.csv", row.names = FALSE)

# --------- 9. Final plots ---------

# Chart 1: Sales trends by month
sales_by_month <- df %>%
  group_by(order_month) %>%
  summarise(total_sales = sum(sales, na.rm = TRUE), .groups = "drop")

plot1 <- ggplot(sales_by_month, aes(x = order_month, y = total_sales, fill = order_month)) +
  geom_col() +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Total Sales by Month", x = "Month", y = "Total Sales")
print(plot1)

# Chart 2: Shipping efficiency
plot2 <- ggplot(df, aes(x = region, y = shipping_duration, fill = region)) +
  geom_boxplot() +
  theme_light() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Shipping Lag by Region", x = "Region", y = "Days to Ship")
print(plot2)

# Chart 3: Sales vs unit price
plot3 <- ggplot(df, aes(x = sales, y = price_per_unit)) +
  geom_point(alpha = 0.4) +
  theme_minimal() +
  labs(title = "Sales vs Unit Price Correlation", x = "Sales Amount", y = "Price per Unit")
print(plot3)

# Chart 4: Order distribution by sales category
plot4 <- ggplot(df, aes(x = sales_category, fill = sales_category)) +
  geom_bar() +
  theme_light() +
  labs(title = "Order Distribution by Sales Category", x = "Sales Tier", y = "Number of Orders")
print(plot4)
