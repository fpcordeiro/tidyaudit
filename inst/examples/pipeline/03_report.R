# Step 3: the numbers that leave the building.

library(dplyr)
library(readr)

orders_enriched <- read_rds("data/clean/orders_enriched.rds")

by_region <- orders_enriched %>%
  group_by(region, segment) %>%
  summarise(orders = n(),
            revenue = sum(revenue),
            avg_quantity = mean(quantity, na.rm = TRUE))

top_customers <- orders_enriched %>%
  filter(!is.na(name)) %>%
  count(customer_id, name, wt = revenue, name = "revenue", sort = TRUE) %>%
  slice_head(n = 20)

write_csv(by_region, "output/revenue_by_region.csv")
write_csv(top_customers, "output/top_customers.csv")

# Save the de-duplicated customer list for next time.
customers <- read_rds("data/clean/customers.rds")
write_csv(customers, "data/raw/customers.csv")
