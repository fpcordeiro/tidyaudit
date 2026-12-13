# Step 1: read what the provider delivered and save tidy copies.

library(dplyr)
library(readr)

customers_raw <- read.csv("data/raw/customers.csv")
orders_raw    <- read_csv("data/raw/orders.csv")
regions       <- read_csv("data/raw/regions.csv", col_types = "cc")

customers <- customers_raw %>%
  mutate(state = toupper(state),
         signup_date = as.Date(signup_date)) %>%
  distinct(customer_id, .keep_all = TRUE)

orders <- orders_raw %>%
  mutate(amount = as.numeric(amount),
         order_date = as.Date(order_date)) %>%
  filter(status != "cancelled")

write_rds(customers, "data/clean/customers.rds")
write_rds(orders, "data/clean/orders.rds")
write_rds(regions, "data/clean/regions.rds")
