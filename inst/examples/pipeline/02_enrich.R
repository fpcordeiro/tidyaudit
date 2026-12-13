# Step 2: attach customer and region information to every order.

library(dplyr)
library(readr)

customers <- read_rds("data/clean/customers.rds")
orders    <- read_rds("data/clean/orders.rds")
regions   <- read_rds("data/clean/regions.rds")

customers_geo <- customers %>%
  left_join(regions, by = "state")

orders_enriched <- orders %>%
  left_join(customers_geo, by = "customer_id") %>%
  mutate(revenue = amount * quantity)

orders_enriched$big_order <- orders_enriched$revenue > 1000

write_rds(orders_enriched, "data/clean/orders_enriched.rds")
