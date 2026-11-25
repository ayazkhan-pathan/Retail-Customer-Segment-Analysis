# Loading, checking and cleaning the transaction and customer files.

TRANSACTION_FILES <- c("QVI_transaction_data.xlsx", "QVI_transaction_data.csv")
CUSTOMER_FILE <- "QVI_purchase_behaviour.csv"

# The two products the salsa filter removes that are chips rather than dips or
# jars (checked by hand against the nine products it catches).
SALSA_FLAVOURED_CHIPS <- c(
  "Red Rock Deli SR Salsa & Mzzrlla 150g",
  "Smiths Crinkle Cut Tomato Salsa 150g"
)

squish <- function(x) gsub("\\s+", " ", trimws(x))

# Read the transactions from data_dir (the Excel file from Forage, or a CSV
# export of it) and give every column its proper type.
read_transactions <- function(data_dir) {
  paths <- file.path(data_dir, TRANSACTION_FILES)
  path <- paths[file.exists(paths)][1]
  if (is.na(path)) {
    stop("No transaction file found; run scripts/download_data.R first.", call. = FALSE)
  }
  tx <- if (grepl("\\.xlsx$", path)) readxl::read_excel(path) else data.table::fread(path)
  tidy_transactions(tx)
}

tidy_transactions <- function(tx) {
  tx <- data.table::copy(data.table::as.data.table(tx))
  tx[, DATE := excel_to_date(DATE)]
  int_cols <- intersect(c("STORE_NBR", "LYLTY_CARD_NBR", "TXN_ID", "PROD_NBR", "PROD_QTY"), names(tx))
  for (col in int_cols) data.table::set(tx, j = col, value = as.integer(tx[[col]]))
  tx[, TOT_SALES := as.numeric(TOT_SALES)]
  tx[]
}

read_customers <- function(data_dir) {
  path <- file.path(data_dir, CUSTOMER_FILE)
  if (!file.exists(path)) {
    stop("No customer file found; run scripts/download_data.R first.", call. = FALSE)
  }
  customers <- data.table::fread(path)
  customers[, LYLTY_CARD_NBR := as.integer(LYLTY_CARD_NBR)]
  customers[]
}

# The salsa filter from the first exploration, unchanged: any product with
# "salsa" in its name.
is_salsa <- function(prod_name) grepl("salsa", tolower(prod_name))

is_salsa_flavoured_chip <- function(prod_name) squish(prod_name) %in% SALSA_FLAVOURED_CHIPS

# Loyalty cards with a line of at least min_qty packets. In this data every
# other line is between 1 and 5 packets.
find_bulk_cards <- function(tx, min_qty = 100) {
  sort(unique(tx[PROD_QTY >= min_qty, LYLTY_CARD_NBR]))
}

# Remove salsa products, then every line from bulk-buying cards. Returns the
# cleaned table plus a record of what was removed.
clean_transactions <- function(tx, bulk_min_qty = 100) {
  tx <- data.table::copy(data.table::as.data.table(tx))
  rows_raw <- nrow(tx)

  salsa <- is_salsa(tx$PROD_NAME)
  salsa_products <- tx[salsa, .(rows = .N), by = PROD_NAME][order(-rows)]
  salsa_products[, PROD_NAME := squish(PROD_NAME)]
  flavoured_rows <- sum(is_salsa_flavoured_chip(tx$PROD_NAME[salsa]))
  tx <- tx[!salsa]

  cards <- find_bulk_cards(tx, bulk_min_qty)
  bulk <- tx$LYLTY_CARD_NBR %in% cards
  bulk_lines <- tx[bulk]
  tx <- tx[!bulk]

  log <- data.table::data.table(
    step = c("raw file", "remove salsa products", "remove bulk-buying cards"),
    rows_removed = c(0L, sum(salsa), sum(bulk)),
    rows_left = c(rows_raw, rows_raw - sum(salsa), nrow(tx))
  )
  list(
    data = tx,
    log = log,
    salsa_products = salsa_products,
    salsa_flavoured_chip_rows = flavoured_rows,
    bulk_cards = cards,
    bulk_lines = bulk_lines
  )
}

# Transactions per calendar day, with days that have none filled in as zero.
daily_transactions <- function(tx, from = min(tx$DATE), to = max(tx$DATE)) {
  calendar <- data.table::data.table(DATE = seq(as.Date(from), as.Date(to), by = "day"))
  counts <- tx[, .(transactions = .N), by = DATE]
  out <- counts[calendar, on = "DATE"]
  out[is.na(transactions), transactions := 0L]
  out[]
}

missing_days <- function(daily) daily[transactions == 0L, DATE]

# Pack size and brand for every line.
add_product_features <- function(tx) {
  tx <- data.table::copy(tx)
  tx[, PACK_SIZE := pack_size(PROD_NAME)]
  tx[, BRAND := brand_name(PROD_NAME)]
  tx[]
}

# Attach life stage and price tier to every transaction. Stops on duplicate
# cards in the customer file and warns about transactions with no customer.
merge_customers <- function(tx, customers) {
  if (anyDuplicated(customers$LYLTY_CARD_NBR)) {
    stop("The customer file has duplicate loyalty cards.", call. = FALSE)
  }
  out <- merge(tx, customers, by = "LYLTY_CARD_NBR", all.x = TRUE, sort = FALSE)
  unmatched <- sum(is.na(out$LIFESTAGE) | is.na(out$PREMIUM_CUSTOMER))
  if (unmatched > 0) warning(unmatched, " transactions have no customer record.", call. = FALSE)
  out[]
}
