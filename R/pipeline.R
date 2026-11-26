# End to end: clean, check, segment, test, write tables and figures.

# Every analysis step on in-memory tables; no files are read or written here.
analyse_sales <- function(tx_raw, customers, bulk_min_qty = 100) {
  tx_raw <- tidy_transactions(tx_raw)
  cleaned <- clean_transactions(tx_raw, bulk_min_qty)
  tx <- add_product_features(cleaned$data)
  daily <- daily_transactions(tx)
  dt <- merge_customers(tx, customers)

  pack_aff <- affinity(dt, "PACK_SIZE")
  brands_in_size <- function(size) sort(unique(dt[PACK_SIZE == size, BRAND]))
  top_pack <- pack_aff$PACK_SIZE[1]
  top_pack_brands <- brands_in_size(top_pack)
  pack_note <- if (length(top_pack_brands) == 1) {
    sprintf("The %dg pack size is sold only as %s.", top_pack, top_pack_brands)
  }
  leading_pack_brands <- lapply(leading_group(pack_aff)$PACK_SIZE, brands_in_size)

  list(
    raw_rows = nrow(tx_raw),
    raw_stores = data.table::uniqueN(tx_raw$STORE_NBR),
    customers_in_file = nrow(customers),
    cleaning = cleaned[c("log", "salsa_products", "salsa_flavoured_chip_rows", "bulk_cards", "bulk_lines")],
    duplicate_rows = sum(duplicated(tx)),
    transactions = dt,
    n_transactions = nrow(dt),
    n_customers = data.table::uniqueN(dt$LYLTY_CARD_NBR),
    period = paste(month_name(min(daily$DATE)), format(min(daily$DATE), "%Y"), "to",
                   month_name(max(daily$DATE)), format(max(daily$DATE), "%Y")),
    daily = daily,
    segments = segment_summary(dt),
    price_tests = rbind(price_test(dt, level = "transaction"), price_test(dt, level = "customer")),
    price_by_lifestage = price_by_lifestage(dt),
    brand_affinity = affinity(dt, "BRAND"),
    pack_affinity = pack_aff,
    top_pack_brands = top_pack_brands,
    leading_pack_brands = leading_pack_brands,
    pack_note = pack_note
  )
}

# R prints p-values below machine precision as "< 2.2e-16"; keep that form
# instead of writing a misleading zero.
format_p_value <- function(p) {
  ifelse(p < 2.2e-16, "< 2.2e-16", format(signif(p, 3), scientific = TRUE))
}

segment_record <- function(row) {
  list(
    segment = segment_name(row$LIFESTAGE, row$PREMIUM_CUSTOMER),
    lifestage = row$LIFESTAGE,
    premium_customer = row$PREMIUM_CUSTOMER,
    sales = round(row$sales, 2),
    share = round(row$share, 4),
    customers = row$customers,
    sales_per_customer = round(row$sales_per_customer, 2),
    packets_per_customer = round(row$packets_per_customer, 2),
    price_per_packet = round(row$price_per_packet, 2),
    value_of_one_packet_per_customer = round(row$customers * row$price_per_packet)
  )
}

test_record <- function(row) {
  list(
    n_mainstream = row$n_mainstream,
    n_budget_and_premium = row$n_other,
    mean_mainstream = round(row$mean_mainstream, 3),
    mean_budget_and_premium = round(row$mean_other, 3),
    t = round(row$t, 2),
    df = round(row$df),
    p_value = format_p_value(row$p_value)
  )
}

affinity_records <- function(aff, key, idx = seq_len(nrow(aff))) {
  lapply(idx, function(i) {
    stats::setNames(
      list(aff[[key]][i], round(aff$target_share[i], 4), round(aff$affinity[i], 4),
           round(aff$difference[i], 4), round(aff$ci_low[i], 4), round(aff$ci_high[i], 4)),
      c(tolower(key), "share_of_target_packets", "affinity", "difference", "ci_low", "ci_high")
    )
  })
}

# The headline numbers quoted in the README, as plain JSON.
results_summary <- function(res, top_n = 3) {
  daily <- res$daily
  trading <- daily[transactions > 0L]
  busiest <- daily[which.max(transactions)]
  seg <- res$segments
  tx <- res$transactions
  cl <- res$cleaning
  brands <- res$brand_affinity
  packs <- res$pack_affinity
  lead_brands <- leading_group(brands)
  lead_packs <- leading_group(packs)
  by_volume <- lead_brands[order(-target_share)][seq_len(min(top_n, nrow(lead_brands)))]
  list(
    data = list(
      transaction_rows = res$raw_rows,
      stores = res$raw_stores,
      customers_in_file = res$customers_in_file,
      first_day = format(min(daily$DATE)),
      last_day = format(max(daily$DATE))
    ),
    cleaning = list(
      salsa_rows_removed = cl$log$rows_removed[2],
      salsa_products_removed = nrow(cl$salsa_products),
      salsa_flavoured_chip_rows_removed = cl$salsa_flavoured_chip_rows,
      bulk_cards_removed = as.list(cl$bulk_cards),
      bulk_rows_removed = cl$log$rows_removed[3],
      exact_duplicate_rows_kept = res$duplicate_rows,
      transactions = res$n_transactions,
      baskets = data.table::uniqueN(tx$TXN_ID),
      sales = round(sum(tx$TOT_SALES), 2),
      packets = sum(tx$PROD_QTY),
      customers = res$n_customers,
      products = data.table::uniqueN(tx$PROD_NAME),
      brands = data.table::uniqueN(tx$BRAND),
      pack_sizes = data.table::uniqueN(tx$PACK_SIZE),
      smallest_pack_g = min(tx$PACK_SIZE),
      largest_pack_g = max(tx$PACK_SIZE)
    ),
    calendar = list(
      days_in_period = nrow(daily),
      days_with_transactions = nrow(trading),
      days_without_transactions = as.list(format(daily[transactions == 0L, DATE])),
      mean_transactions_per_trading_day = round(mean(trading$transactions), 1),
      busiest_day = format(busiest$DATE),
      busiest_day_transactions = busiest$transactions
    ),
    segments = list(
      count = nrow(seg),
      top = lapply(seq_len(top_n), function(i) segment_record(seg[i])),
      top_share_of_sales = round(sum(seg$share[seq_len(top_n)]), 4),
      sales_per_customer_overall = round(sum(seg$sales) / res$n_customers, 2)
    ),
    price_per_packet = list(
      lifestages = as.list(PRICE_TEST_LIFESTAGES),
      test = "Welch two-sample t-test, mainstream against budget and premium combined",
      per_transaction = test_record(res$price_tests[level == "transaction"]),
      per_customer = test_record(res$price_tests[level == "customer"])
    ),
    affinity = list(
      target = segment_name(TARGET_LIFESTAGE, TARGET_TIER),
      measure = "target share of packets divided by every other customer's share",
      interval = "95%, from packet counts on the log scale, ignoring repeat purchases",
      leading = "inside the top row's 95% interval, so too close to rank",
      brands_leading = affinity_records(brands, "BRAND", seq_len(nrow(lead_brands))),
      brands_leading_by_volume = list(
        brands = as.list(by_volume$BRAND),
        share_of_target_packets = round(sum(by_volume$target_share), 4)
      ),
      brands_least = affinity_records(brands, "BRAND", rev(seq.int(nrow(brands) - 2, nrow(brands)))),
      pack_sizes_leading = Map(function(rec, b) c(rec, list(brands = as.list(b))),
                               affinity_records(packs, "PACK_SIZE", seq_len(nrow(lead_packs))),
                               res$leading_pack_brands)
    )
  )
}

# Lower-case column names and rounded numbers for the CSV tables.
tidy_table <- function(dt, digits = 6) {
  out <- data.table::copy(dt)
  data.table::setnames(out, tolower(names(out)))
  # plain numbers only: dates and times are doubles too, and older R cannot round them
  num <- names(out)[vapply(out, function(x) is.double(x) && !is.object(x), logical(1))]
  for (col in num) data.table::set(out, j = col, value = signif(round(out[[col]], digits), 10))
  out[]
}

write_outputs <- function(res, out_dir) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  salsa <- data.table::copy(res$cleaning$salsa_products)
  salsa[, salsa_flavoured_chip := is_salsa_flavoured_chip(PROD_NAME)]
  tests <- data.table::copy(res$price_tests)
  tests[, p_value := format_p_value(p_value)]
  tables <- list(
    cleaning_log = res$cleaning$log,
    salsa_products = salsa,
    transactions_per_day = res$daily,
    segment_summary = res$segments,
    price_tests = tests,
    price_by_lifestage = res$price_by_lifestage,
    brand_affinity = res$brand_affinity,
    pack_size_affinity = res$pack_affinity
  )
  for (name in names(tables)) {
    data.table::fwrite(tidy_table(tables[[name]]), file.path(out_dir, paste0(name, ".csv")))
  }
  jsonlite::write_json(results_summary(res), file.path(out_dir, "results_summary.json"),
                       auto_unbox = TRUE, pretty = TRUE, digits = NA)
  invisible(c(file.path(out_dir, paste0(names(tables), ".csv")),
              file.path(out_dir, "results_summary.json")))
}

run_analysis <- function(data_dir = "data", out_dir = "outputs", fig_dir = "docs/images",
                         figures = TRUE) {
  res <- analyse_sales(read_transactions(data_dir), read_customers(data_dir))
  write_outputs(res, out_dir)
  if (figures) draw_figures(res, fig_dir)
  invisible(res)
}
