test_that("is_salsa matches salsa in any case and nothing else", {
  expect_equal(is_salsa(c("Old El Paso Salsa   Dip Tomato Mild 300g", "Woolworths Mild     SALSA 300g",
                          "Thins Chips Salt &  Vinegar 175g", "Kettle Chilli 175g")),
               c(TRUE, TRUE, FALSE, FALSE))
})

test_that("is_salsa also catches salsa-flavoured chips, as the original filter does", {
  expect_true(is_salsa("Smiths Crinkle Cut  Tomato Salsa 150g"))
  expect_true(is_salsa("Red Rock Deli SR    Salsa & Mzzrlla 150g"))
})

test_that("is_salsa_flavoured_chip ignores repeated spaces", {
  expect_equal(is_salsa_flavoured_chip(c("Smiths Crinkle Cut  Tomato Salsa 150g",
                                         "Red Rock Deli SR    Salsa & Mzzrlla 150g",
                                         "Doritos Salsa Mild  300g")),
               c(TRUE, TRUE, FALSE))
})

test_that("find_bulk_cards finds the card with a 200-packet line", {
  tx <- tidy_transactions(fixture_transactions())
  expect_equal(find_bulk_cards(tx), 9L)
  expect_equal(find_bulk_cards(tx, min_qty = 3), c(5L, 9L))
  expect_length(find_bulk_cards(tx, min_qty = 1000), 0)
})

test_that("clean_transactions removes salsa first, then bulk cards", {
  out <- clean_transactions(tidy_transactions(fixture_transactions()))
  expect_equal(out$log$rows_left, c(11L, 9L, 7L))
  expect_equal(out$log$rows_removed, c(0L, 2L, 2L))
  expect_equal(nrow(out$data), 7L)
  expect_false(any(is_salsa(out$data$PROD_NAME)))
})

test_that("clean_transactions reports the salsa products it removed", {
  out <- clean_transactions(tidy_transactions(fixture_transactions()))
  expect_equal(nrow(out$salsa_products), 2L)
  expect_equal(out$salsa_flavoured_chip_rows, 1L)
  expect_true("Doritos Salsa Mild 300g" %in% out$salsa_products$PROD_NAME)
})

test_that("clean_transactions drops every line from a bulk card", {
  out <- clean_transactions(tidy_transactions(fixture_transactions()))
  expect_equal(out$bulk_cards, 9L)
  expect_equal(nrow(out$bulk_lines), 2L)
  expect_false(9L %in% out$data$LYLTY_CARD_NBR)
})

test_that("clean_transactions leaves its input untouched", {
  tx <- tidy_transactions(fixture_transactions())
  before <- copy(tx)
  clean_transactions(tx)
  expect_identical(tx, before)
})

test_that("tidy_transactions gives dates and whole numbers", {
  tx <- tidy_transactions(fixture_transactions())
  expect_s3_class(tx$DATE, "Date")
  expect_type(tx$LYLTY_CARD_NBR, "integer")
  expect_type(tx$PROD_QTY, "integer")
  expect_type(tx$TOT_SALES, "double")
})

test_that("daily_transactions fills days without transactions with zero", {
  tx <- clean_transactions(tidy_transactions(fixture_transactions()))$data
  daily <- daily_transactions(tx)
  expect_equal(nrow(daily), 6L)
  expect_equal(daily$transactions, c(1L, 1L, 2L, 0L, 2L, 1L))
})

test_that("missing_days returns the days with no transactions", {
  tx <- clean_transactions(tidy_transactions(fixture_transactions()))$data
  expect_equal(missing_days(daily_transactions(tx)), as.Date("2018-07-04"))
})

test_that("daily_transactions can cover a longer calendar", {
  tx <- clean_transactions(tidy_transactions(fixture_transactions()))$data
  daily <- daily_transactions(tx, from = "2018-06-30", to = "2018-07-07")
  expect_equal(nrow(daily), 8L)
  expect_equal(length(missing_days(daily)), 3L)
})

test_that("add_product_features adds pack size and brand", {
  tx <- add_product_features(clean_transactions(tidy_transactions(fixture_transactions()))$data)
  expect_equal(sort(unique(tx$BRAND)), c("Kettle", "Red Rock Deli", "Twisties", "Woolworths"))
  expect_equal(sort(unique(tx$PACK_SIZE)), c(165L, 175L, 200L, 270L))
})

test_that("merge_customers attaches a segment to every line", {
  dt <- fixture_merged()
  expect_equal(nrow(dt), 7L)
  expect_false(anyNA(dt$LIFESTAGE))
  expect_equal(dt[LYLTY_CARD_NBR == 1L, unique(PREMIUM_CUSTOMER)], "Mainstream")
})

test_that("merge_customers refuses duplicate loyalty cards", {
  customers <- rbind(fixture_customers(), fixture_customers()[1])
  tx <- tidy_transactions(fixture_transactions())
  expect_error(merge_customers(tx, customers), "duplicate")
})

test_that("merge_customers warns about transactions with no customer", {
  tx <- tidy_transactions(fixture_transactions())
  expect_warning(merge_customers(tx, fixture_customers()[LYLTY_CARD_NBR != 5L]), "2 transactions")
})

test_that("read_transactions and read_customers read CSV files", {
  dir <- tempfile("data-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  fwrite(fixture_transactions(), file.path(dir, "QVI_transaction_data.csv"))
  fwrite(fixture_customers(), file.path(dir, "QVI_purchase_behaviour.csv"))
  tx <- read_transactions(dir)
  expect_equal(nrow(tx), 11L)
  expect_equal(min(tx$DATE), as.Date("2018-07-01"))
  expect_equal(nrow(read_customers(dir)), 7L)
})

test_that("the readers explain how to get missing files", {
  dir <- tempfile("empty-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  expect_error(read_transactions(dir), "download_data.R")
  expect_error(read_customers(dir), "download_data.R")
})
