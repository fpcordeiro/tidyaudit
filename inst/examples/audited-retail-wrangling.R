# Realistic audited-execution example: retail order wrangling.
#
# Run it from an installed package or source checkout with:
#
# script <- system.file(
#   "examples", "audited-retail-wrangling.R", package = "tidyaudit"
# )
# trail <- tidyaudit::audit_source(
#   script,
#   name = "retail_wrangling",
#   level = "column_hash",
#   keys = list(
#     customers_clean = "customer_id",
#     products_clean = "product_id",
#     orders_clean = "order_id",
#     order_lines_clean = "line_id",
#     shipments_clean = "order_id"
#   )
# )
# print(trail)
# tidyaudit::audit_export(trail, "retail-wrangling-audit.html")
#
# The script uses top-level assignments deliberately. audit_source() records one
# lineage step per top-level statement, so splitting validation, cleaning,
# joins, pivots, and grouped outputs into named objects makes the audit useful.

if (!requireNamespace("dplyr", quietly = TRUE)) {
  stop("This example requires the dplyr package.", call. = FALSE)
}
if (!requireNamespace("tidyr", quietly = TRUE)) {
  stop("This example requires the tidyr package.", call. = FALSE)
}

set.seed(20260227)

state_levels <- c("CA", "NY", "TX", "FL", "WA", "IL", "GA", "NC", "AZ", "MA")
channels <- c("web", "store", "app", "marketplace")
months <- seq(as.Date("2024-01-01"), by = "month", length.out = 12L)

n_customers <- 5000L
n_products <- 600L
n_orders <- 12000L
n_order_lines <- 32000L
n_shipments <- 10500L

state_variants <- c(
  state_levels,
  paste0(" ", state_levels, " "),
  tolower(state_levels),
  "",
  NA_character_
)

customers_raw <- data.frame(
  customer_id = sprintf("C%05d", seq_len(n_customers)),
  email = paste0("customer", seq_len(n_customers), "@example.com"),
  signup_date = as.Date("2022-01-01") + sample(0:820, n_customers, TRUE),
  segment = sample(
    c("Consumer", "Corporate", "Small Business", " consumer ", "CORPORATE", NA),
    n_customers, TRUE,
    prob = c(0.48, 0.27, 0.16, 0.04, 0.03, 0.02)
  ),
  state = sample(
    state_variants, n_customers, TRUE,
    prob = c(rep(0.075, length(state_levels)),
             rep(0.010, length(state_levels)),
             rep(0.010, length(state_levels)),
             0.030, 0.020)
  ),
  marketing_opt_in = sample(c(TRUE, FALSE, NA), n_customers, TRUE,
                            prob = c(0.42, 0.53, 0.05)),
  stringsAsFactors = FALSE
)

customers_raw <- dplyr::bind_rows(
  customers_raw,
  customers_raw[sample(seq_len(n_customers), 120L), ]
)

customers_raw$email[sample(seq_len(nrow(customers_raw)), 180L)] <- NA_character_

messy_email_rows <- sample(which(!is.na(customers_raw$email)), 220L)

customers_raw$email[messy_email_rows] <- paste0(
  " ",
  toupper(customers_raw$email[messy_email_rows]),
  " "
)

products_raw <- data.frame(
  product_id = sprintf("P%04d", seq_len(n_products)),
  category = sample(
    c("Hardware", "Accessories", "Home", "Office", "Outdoor", "Service"),
    n_products, TRUE
  ),
  brand = sample(
    c("Acme", "Northstar", "Umbra", "Zenith", "Meridian", ""),
    n_products, TRUE,
    prob = c(0.22, 0.20, 0.18, 0.18, 0.18, 0.04)
  ),
  unit_price = round(stats::rlnorm(n_products, log(45), 0.55), 2),
  active = sample(c(TRUE, FALSE), n_products, TRUE, prob = c(0.88, 0.12)),
  updated_at = as.Date("2023-01-01") + sample(0:500, n_products, TRUE),
  stringsAsFactors = FALSE
)

products_raw$category[sample(seq_len(n_products), 35L)] <- NA_character_

products_raw$unit_price[sample(seq_len(n_products), 42L)] <- NA_real_

products_raw <- dplyr::bind_rows(
  products_raw,
  products_raw[sample(seq_len(n_products), 45L), ]
)

messy_brand_rows <- sample(seq_len(nrow(products_raw)), 70L)

products_raw$brand[messy_brand_rows] <- paste0(
  " ",
  tolower(products_raw$brand[messy_brand_rows]),
  " "
)

orders_raw <- data.frame(
  order_id = sprintf("O%06d", seq_len(n_orders)),
  customer_id = sample(customers_raw$customer_id, n_orders, TRUE),
  order_date = as.Date("2024-01-01") + sample(0:364, n_orders, TRUE),
  channel = sample(
    c("web", "WEB", " website ", "store", "STORE", "app", "mobile app",
      "marketplace", "", NA),
    n_orders, TRUE,
    prob = c(0.36, 0.04, 0.02, 0.24, 0.03, 0.18, 0.04, 0.06, 0.02, 0.01)
  ),
  payment_status = sample(
    c("paid", "authorized", "failed", "refunded", "chargeback", NA),
    n_orders, TRUE,
    prob = c(0.72, 0.10, 0.07, 0.06, 0.03, 0.02)
  ),
  stringsAsFactors = FALSE
)

bad_customer_ids <- sprintf("C%05d", n_customers + seq_len(200L))

bad_customer_rows <- sample(seq_len(n_orders), 240L)

orders_raw$customer_id[bad_customer_rows] <- sample(
  bad_customer_ids, length(bad_customer_rows), TRUE
)

missing_customer_rows <- sample(setdiff(seq_len(n_orders), bad_customer_rows), 120L)

orders_raw$customer_id[missing_customer_rows] <- NA_character_

orders_raw <- dplyr::bind_rows(
  orders_raw,
  orders_raw[sample(seq_len(n_orders), 180L), ]
)

orders_raw$payment_status[sample(seq_len(nrow(orders_raw)), 80L)] <- "PAID "

order_lines_raw <- data.frame(
  line_id = sprintf("L%07d", seq_len(n_order_lines)),
  order_id = sample(orders_raw$order_id, n_order_lines, TRUE),
  product_id = sample(products_raw$product_id, n_order_lines, TRUE),
  quantity = sample(1:6, n_order_lines, TRUE,
                    prob = c(0.42, 0.25, 0.14, 0.09, 0.06, 0.04)),
  unit_price_observed = round(stats::rlnorm(n_order_lines, log(45), 0.70), 2),
  discount_rate = sample(
    c(0, 0.05, 0.10, 0.15, 0.25, NA),
    n_order_lines, TRUE,
    prob = c(0.66, 0.11, 0.09, 0.06, 0.03, 0.05)
  ),
  return_flag = sample(c(TRUE, FALSE, NA), n_order_lines, TRUE,
                       prob = c(0.06, 0.91, 0.03)),
  stringsAsFactors = FALSE
)

orphan_order_rows <- sample(seq_len(n_order_lines), 500L)

order_lines_raw$order_id[orphan_order_rows] <- sprintf(
  "O%06d", n_orders + seq_along(orphan_order_rows)
)

bad_product_rows <- sample(seq_len(n_order_lines), 700L)

order_lines_raw$product_id[bad_product_rows] <- sprintf(
  "P%04d", n_products + sample(seq_len(90L), length(bad_product_rows), TRUE)
)

missing_product_rows <- sample(setdiff(seq_len(n_order_lines), bad_product_rows), 260L)

order_lines_raw$product_id[missing_product_rows] <- NA_character_

order_lines_raw$unit_price_observed[sample(seq_len(n_order_lines), 450L)] <- NA_real_

bad_quantity_rows <- sample(seq_len(n_order_lines), 180L)

order_lines_raw$quantity[bad_quantity_rows] <- -order_lines_raw$quantity[bad_quantity_rows]

order_lines_raw <- dplyr::bind_rows(
  order_lines_raw,
  order_lines_raw[sample(seq_len(n_order_lines), 300L), ]
)

order_lines_raw$line_amount <- round(
  order_lines_raw$quantity *
    order_lines_raw$unit_price_observed *
    (1 - dplyr::coalesce(order_lines_raw$discount_rate, 0)),
  2
)

shipment_order_ids <- sample(unique(orders_raw$order_id), n_shipments, FALSE)

shipped_at_raw <- as.Date("2024-01-01") + sample(0:368, n_shipments, TRUE)

delivery_lag_raw <- sample(c(1:12, NA_integer_), n_shipments, TRUE,
                           prob = c(rep(0.078, 12L), 0.064))

shipments_raw <- data.frame(
  shipment_id = sprintf("S%06d", seq_len(n_shipments)),
  order_id = shipment_order_ids,
  carrier = sample(
    c("UPS", "ups ", "FedEx", "FEDEX", "USPS", "", NA),
    n_shipments, TRUE,
    prob = c(0.31, 0.04, 0.27, 0.05, 0.25, 0.04, 0.04)
  ),
  shipped_at = shipped_at_raw,
  delivered_at = shipped_at_raw + delivery_lag_raw,
  delivery_status = sample(
    c("delivered", "in_transit", "exception", "returned"),
    n_shipments, TRUE,
    prob = c(0.82, 0.10, 0.04, 0.04)
  ),
  stringsAsFactors = FALSE
)

shipments_raw <- dplyr::bind_rows(
  shipments_raw,
  shipments_raw[sample(seq_len(n_shipments), 120L), ]
)

monthly_targets_wide <- expand.grid(
  state = state_levels,
  channel = channels,
  stringsAsFactors = FALSE
)

for (month_index in seq_along(months)) {
  month_label <- format(months[month_index], "%Y_%m")
  monthly_targets_wide[[paste0("target_", month_label)]] <-
    round(stats::runif(nrow(monthly_targets_wide), 45000, 180000), 0)
}

audit_start("retail_test")

raw_na_profile <- dplyr::bind_rows(
  dplyr::mutate(tidyaudit::diagnose_nas(customers_raw)$table,
                table = "customers_raw"),
  dplyr::mutate(tidyaudit::diagnose_nas(products_raw)$table,
                table = "products_raw"),
  dplyr::mutate(tidyaudit::diagnose_nas(orders_raw)$table,
                table = "orders_raw"),
  dplyr::mutate(tidyaudit::diagnose_nas(order_lines_raw)$table,
                table = "order_lines_raw"),
  dplyr::mutate(tidyaudit::diagnose_nas(shipments_raw)$table,
                table = "shipments_raw")
)

customer_pk_raw <- tidyaudit::validate_primary_keys(customers_raw, "customer_id")

product_pk_raw <- tidyaudit::validate_primary_keys(products_raw, "product_id")

order_pk_raw <- tidyaudit::validate_primary_keys(orders_raw, "order_id")

line_pk_raw <- tidyaudit::validate_primary_keys(order_lines_raw, "line_id")

shipment_pk_raw <- tidyaudit::validate_primary_keys(shipments_raw, "order_id")

raw_duplicate_keys <- dplyr::bind_rows(
  dplyr::mutate(customer_pk_raw$duplicate_keys, table = "customers_raw"),
  dplyr::mutate(product_pk_raw$duplicate_keys, table = "products_raw"),
  dplyr::mutate(order_pk_raw$duplicate_keys, table = "orders_raw"),
  dplyr::mutate(line_pk_raw$duplicate_keys, table = "order_lines_raw"),
  dplyr::mutate(shipment_pk_raw$duplicate_keys, table = "shipments_raw")
)

customers_clean <- customers_raw |>
  dplyr::mutate(
    customer_id = trimws(customer_id),
    email = dplyr::na_if(tolower(trimws(email)), ""),
    state = toupper(trimws(state)),
    state = dplyr::if_else(state %in% state_levels, state, NA_character_),
    segment = dplyr::case_when(
      is.na(segment) ~ "Unknown",
      grepl("consumer", segment, ignore.case = TRUE) ~ "Consumer",
      grepl("corporate", segment, ignore.case = TRUE) ~ "Corporate",
      grepl("small", segment, ignore.case = TRUE) ~ "Small Business",
      TRUE ~ "Unknown"
    ),
    marketing_opt_in = dplyr::coalesce(marketing_opt_in, FALSE)
  ) |>
  dplyr::arrange(customer_id, dplyr::desc(!is.na(email)),
                 dplyr::desc(signup_date)) |>
  dplyr::distinct(customer_id, .keep_all = TRUE)

products_clean <- products_raw |>
  dplyr::mutate(
    category = trimws(category),
    category = dplyr::if_else(is.na(category) | category == "",
                              "Unknown", category),
    brand = trimws(brand),
    brand = dplyr::if_else(is.na(brand) | brand == "", "Unknown", tools::toTitleCase(brand)),
    unit_price = dplyr::coalesce(unit_price, stats::median(unit_price, na.rm = TRUE))
  ) |>
  dplyr::arrange(product_id, dplyr::desc(active), dplyr::desc(updated_at)) |>
  dplyr::distinct(product_id, .keep_all = TRUE)

orders_clean <- orders_raw |>
  dplyr::mutate(
    order_id = trimws(order_id),
    customer_id = trimws(customer_id),
    customer_id = dplyr::na_if(customer_id, ""),
    channel = trimws(tolower(channel)),
    channel = dplyr::case_when(
      channel %in% c("web", "website") ~ "web",
      channel %in% c("store") ~ "store",
      channel %in% c("app", "mobile app") ~ "app",
      channel %in% c("marketplace") ~ "marketplace",
      TRUE ~ "unknown"
    ),
    payment_status = trimws(tolower(payment_status)),
    payment_status = dplyr::case_when(
      payment_status %in% c("paid", "authorized", "refunded") ~ payment_status,
      TRUE ~ "not_booked"
    ),
    order_month = as.Date(format(order_date, "%Y-%m-01"))
  ) |>
  dplyr::filter(payment_status %in% c("paid", "authorized", "refunded")) |>
  dplyr::arrange(order_id, dplyr::desc(payment_status == "paid"),
                 dplyr::desc(order_date)) |>
  dplyr::distinct(order_id, .keep_all = TRUE)

order_lines_clean <- order_lines_raw |>
  dplyr::mutate(
    quantity = dplyr::if_else(is.na(quantity) | quantity <= 0L,
                              1L, as.integer(quantity)),
    discount_rate = pmin(pmax(dplyr::coalesce(discount_rate, 0), 0), 0.90),
    line_amount = round(quantity * unit_price_observed * (1 - discount_rate), 2)
  ) |>
  dplyr::filter(!is.na(order_id), !is.na(product_id),
                !is.na(unit_price_observed), !is.na(line_amount)) |>
  dplyr::arrange(line_id) |>
  dplyr::distinct(line_id, .keep_all = TRUE)

shipments_clean <- shipments_raw |>
  dplyr::mutate(
    carrier = toupper(trimws(carrier)),
    carrier = dplyr::na_if(carrier, ""),
    delivered_at = dplyr::if_else(
      delivery_status == "delivered" & is.na(delivered_at),
      shipped_at + 7L,
      delivered_at
    ),
    days_to_deliver = as.integer(delivered_at - shipped_at),
    delivery_status = dplyr::case_when(
      is.na(delivered_at) & delivery_status == "delivered" ~ "unknown",
      TRUE ~ delivery_status
    )
  ) |>
  dplyr::arrange(order_id, dplyr::desc(delivery_status == "delivered"),
                 shipped_at) |>
  dplyr::distinct(order_id, .keep_all = TRUE)

monthly_targets_long <- monthly_targets_wide |>
  tidyr::pivot_longer(
    cols = dplyr::starts_with("target_"),
    names_to = "month_key",
    values_to = "monthly_target"
  ) |>
  dplyr::mutate(
    order_month = as.Date(paste0(
      gsub("_", "-", sub("^target_", "", month_key)),
      "-01"
    ))
  ) |>
  dplyr::select(-month_key)

customer_pk_clean <- tidyaudit::validate_primary_keys(customers_clean, "customer_id")

product_pk_clean <- tidyaudit::validate_primary_keys(products_clean, "product_id")

order_pk_clean <- tidyaudit::validate_primary_keys(orders_clean, "order_id")

line_pk_clean <- tidyaudit::validate_primary_keys(order_lines_clean, "line_id")

shipment_pk_clean <- tidyaudit::validate_primary_keys(shipments_clean, "order_id")

clean_key_status <- data.frame(
  table = c("customers_clean", "products_clean", "orders_clean",
            "order_lines_clean", "shipments_clean"),
  is_primary_key = c(customer_pk_clean$is_primary_key,
                     product_pk_clean$is_primary_key,
                     order_pk_clean$is_primary_key,
                     line_pk_clean$is_primary_key,
                     shipment_pk_clean$is_primary_key),
  duplicate_key_count = c(customer_pk_clean$n_duplicate_keys,
                          product_pk_clean$n_duplicate_keys,
                          order_pk_clean$n_duplicate_keys,
                          line_pk_clean$n_duplicate_keys,
                          shipment_pk_clean$n_duplicate_keys),
  stringsAsFactors = FALSE
)

order_customer_validation <- tidyaudit::validate_join(
  orders_clean, customers_clean, by = "customer_id"
)

line_product_validation <- tidyaudit::validate_join(
  order_lines_clean, products_clean, by = "product_id",
  stat_x = "line_amount", stat_y = "unit_price"
)

line_order_validation <- tidyaudit::validate_join(
  order_lines_clean, orders_clean, by = "order_id", stat_x = "line_amount"
)

join_validation_summary <- dplyr::bind_rows(
  dplyr::mutate(order_customer_validation$summary_table,
                join = "orders_to_customers"),
  dplyr::mutate(line_product_validation$summary_table,
                join = "lines_to_products"),
  dplyr::mutate(line_order_validation$summary_table,
                join = "lines_to_orders")
)

orders_with_customers <- dplyr::left_join(
  orders_clean,
  customers_clean,
  by = "customer_id",
  suffix = c("_order", "_customer")
)

lines_with_products <- dplyr::left_join(
  order_lines_clean,
  products_clean,
  by = "product_id",
  suffix = c("_line", "_product")
)

facts_joined <- dplyr::left_join(
  lines_with_products,
  orders_with_customers,
  by = "order_id"
)

facts_shipped <- dplyr::left_join(
  facts_joined,
  shipments_clean,
  by = "order_id"
)

sales_fact <- facts_shipped |>
  dplyr::mutate(
    expected_amount = round(quantity * unit_price * (1 - discount_rate), 2),
    price_gap = line_amount - expected_amount,
    order_month = as.Date(format(order_date, "%Y-%m-01")),
    has_customer = !is.na(segment) | !is.na(email) | !is.na(state),
    has_product = !is.na(category),
    has_shipment = !is.na(shipment_id),
    late_delivery = !is.na(days_to_deliver) & days_to_deliver > 7L
  )

sales_with_targets <- dplyr::left_join(
  sales_fact,
  monthly_targets_long,
  by = c("state", "channel", "order_month")
)

sales_target_validation <- tidyaudit::validate_join(
  sales_fact, monthly_targets_long,
  by = c("state", "channel", "order_month"),
  stat_x = "line_amount", stat_y = "monthly_target"
)

sales_target_join_summary <- sales_target_validation$summary_table

monthly_state_channel <- sales_with_targets |>
  dplyr::group_by(order_month, state, channel) |>
  dplyr::summarise(
    orders = dplyr::n_distinct(order_id),
    lines = dplyr::n(),
    revenue = sum(line_amount, na.rm = TRUE),
    units = sum(quantity, na.rm = TRUE),
    target = dplyr::first(monthly_target),
    target_attainment = revenue / target,
    missing_products = sum(!has_product, na.rm = TRUE),
    missing_shipments = sum(!has_shipment, na.rm = TRUE),
    late_deliveries = sum(late_delivery, na.rm = TRUE),
    .groups = "drop"
  )

category_revenue_long <- sales_with_targets |>
  dplyr::filter(!is.na(category)) |>
  dplyr::group_by(order_month, state, category) |>
  dplyr::summarise(
    revenue = sum(line_amount, na.rm = TRUE),
    units = sum(quantity, na.rm = TRUE),
    .groups = "drop"
  )

category_revenue_wide <- category_revenue_long |>
  tidyr::pivot_wider(
    names_from = category,
    values_from = revenue,
    values_fill = 0
  )

customer_lifetime_value <- sales_with_targets |>
  dplyr::filter(!is.na(customer_id)) |>
  dplyr::group_by(customer_id, segment, state) |>
  dplyr::summarise(
    orders = dplyr::n_distinct(order_id),
    lines = dplyr::n(),
    revenue = sum(line_amount, na.rm = TRUE),
    returned_lines = sum(return_flag %in% TRUE, na.rm = TRUE),
    first_order = min(order_date, na.rm = TRUE),
    last_order = max(order_date, na.rm = TRUE),
    .groups = "drop"
  )

final_quality_summary <- data.frame(
  metric = c(
    "raw_customer_rows",
    "clean_customer_rows",
    "raw_product_rows",
    "clean_product_rows",
    "raw_order_rows",
    "clean_order_rows",
    "raw_line_rows",
    "clean_line_rows",
    "fact_rows",
    "fact_missing_customer_rows",
    "fact_missing_product_rows",
    "fact_missing_shipment_rows",
    "monthly_summary_rows",
    "category_pivot_rows"
  ),
  value = c(
    nrow(customers_raw),
    nrow(customers_clean),
    nrow(products_raw),
    nrow(products_clean),
    nrow(orders_raw),
    nrow(orders_clean),
    nrow(order_lines_raw),
    nrow(order_lines_clean),
    nrow(sales_with_targets),
    sum(!sales_with_targets$has_customer, na.rm = TRUE),
    sum(!sales_with_targets$has_product, na.rm = TRUE),
    sum(!sales_with_targets$has_shipment, na.rm = TRUE),
    nrow(monthly_state_channel),
    nrow(category_revenue_wide)
  ),
  stringsAsFactors = FALSE
)

retail_trail <- audit_stop()

audit_export(retail_trail, "./retail-test-trail.html")