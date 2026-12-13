# Creates the raw files the demo pipeline starts from: a small, deliberately
# messy "delivery from the data provider". Run once, in the folder that holds
# the pipeline scripts. Not part of the audited pipeline.

set.seed(1848)
dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)
dir.create("data/clean", recursive = TRUE, showWarnings = FALSE)
dir.create("output", showWarnings = FALSE)

n_customers <- 600L
states <- c("CA", "NY", "TX", "FL", "WA", "IL", "MA", "PR")

customers <- data.frame(
  customer_id = sprintf("C%04d", seq_len(n_customers)),
  name = paste("Customer", seq_len(n_customers)),
  segment = sample(c("Consumer", "Corporate", "Small Business", "consumer ", "CORPORATE"),
                   n_customers, TRUE, prob = c(0.45, 0.25, 0.2, 0.06, 0.04)),
  state = sample(c(states, tolower(states[1:3])), n_customers, TRUE),
  # ZIP codes in Massachusetts and Puerto Rico start with a zero.
  zip = sprintf("%05d", sample(c(600:999, 1000:2799, 10000:99950), n_customers, TRUE)),
  signup_date = as.character(as.Date("2021-01-01") + sample(0:1500, n_customers, TRUE)),
  stringsAsFactors = FALSE
)
customers$signup_date[sample(n_customers, 4)] <- "2031-06-30"
customers$signup_date[sample(n_customers, 3)] <- "1899-12-31"
# The provider sent a few customers twice.
customers <- rbind(customers, customers[sample(n_customers, 14), ])
write.csv(customers, "data/raw/customers.csv", row.names = FALSE)

n_orders <- 4000L
orders <- data.frame(
  order_id = seq_len(n_orders) + 100000L,
  customer_id = sample(customers$customer_id, n_orders, TRUE),
  order_date = as.character(as.Date("2025-01-01") + sample(0:364, n_orders, TRUE)),
  amount = format(round(rlnorm(n_orders, log(60), 0.7), 2), nsmall = 2, trim = TRUE),
  quantity = sample(1:6, n_orders, TRUE),
  status = sample(c("paid", "refunded", "cancelled", NA), n_orders, TRUE,
                  prob = c(0.82, 0.07, 0.06, 0.05)),
  stringsAsFactors = FALSE
)
# Keys typed by hand at a call centre: stray spaces and lower case.
typed <- sample(n_orders, 260)
orders$customer_id[typed] <- paste0(" ", tolower(orders$customer_id[typed]), " ")
orders$customer_id[sample(n_orders, 40)] <- "C9999"
orders$amount[sample(n_orders, 55)] <- "N/A"
orders$quantity[sample(n_orders, 9)] <- 999L
orders$quantity[sample(n_orders, 12)] <- -1L
write.csv(orders, "data/raw/orders.csv", row.names = FALSE)

regions <- data.frame(
  state = c("CA", "NY", "TX", "TX", "FL", "WA", "IL"),
  region = c("West", "East", "South", "Southwest", "South", "West", "Midwest"),
  stringsAsFactors = FALSE
)
write.csv(regions, "data/raw/regions.csv", row.names = FALSE)
