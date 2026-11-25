# Hand-worked numbers for the seven clean fixture lines:
#   card 1 (young singles/couples, mainstream): Kettle 175g 2 for $10.80, Twisties 270g 2 for $9.20
#   card 2 (young singles/couples, budget):     Kettle 175g 1 for $5.40
#   card 3 (midage singles/couples, mainstream): Red Rock Deli 165g 2 for $6.00
#   card 4 (midage singles/couples, premium):   Twisties 270g 1 for $4.60
#   card 5 (older families, budget):           Woolworths 200g 3 for $5.70, Kettle 175g 1 for $5.40

test_that("segment_summary adds up sales, customers and packets", {
  seg <- segment_summary(fixture_merged())
  expect_equal(nrow(seg), 5L)
  top <- seg[1]
  expect_equal(top$LIFESTAGE, "YOUNG SINGLES/COUPLES")
  expect_equal(top$PREMIUM_CUSTOMER, "Mainstream")
  expect_equal(top$sales, 20)
  expect_equal(top$customers, 1L)
  expect_equal(top$packets, 4L)
  expect_equal(top$price_per_packet, 5)
})

test_that("segment_summary ranks by sales and shares add to one", {
  seg <- segment_summary(fixture_merged())
  expect_equal(seg$rank, 1:5)
  expect_equal(seg$sales, c(20, 11.1, 6, 5.4, 4.6))
  expect_equal(sum(seg$share), 1)
  expect_equal(seg[LIFESTAGE == "OLDER FAMILIES", packets_per_customer], 4)
  expect_equal(seg[LIFESTAGE == "OLDER FAMILIES", price_per_packet], 11.1 / 4)
  expect_equal(seg[LIFESTAGE == "OLDER FAMILIES", sales_per_customer], 11.1)
})

test_that("price_observations gives one price per transaction", {
  d <- price_observations(fixture_merged(), level = "transaction")
  expect_equal(nrow(d), 5L)
  expect_equal(sort(d[group == "Mainstream", price]), c(3, 4.6, 5.4))
  expect_equal(sort(d[group == "Budget and premium", price]), c(4.6, 5.4))
})

test_that("price_observations per customer divides spend by packets", {
  d <- price_observations(fixture_merged(), level = "customer")
  expect_equal(nrow(d), 4L)
  expect_equal(d[LYLTY_CARD_NBR == 1L, price], (10.8 + 9.2) / 4)
  expect_equal(d[LYLTY_CARD_NBR == 3L, price], 3)
})

test_that("price_test is a Welch t-test of mainstream against the rest", {
  res <- price_test(fixture_merged(), level = "transaction")
  ref <- t.test(c(5.4, 4.6, 3), c(4.6, 5.4), var.equal = FALSE)
  expect_equal(res$t, unname(ref$statistic))
  expect_equal(res$df, unname(ref$parameter))
  expect_equal(res$p_value, ref$p.value)
  expect_equal(res$mean_mainstream, 13 / 3)
  expect_equal(res$n_other, 2L)
})

test_that("price_test per customer compares customer averages", {
  res <- price_test(fixture_merged(), level = "customer")
  expect_equal(res$mean_mainstream, 4)
  expect_equal(res$mean_other, 5)
  expect_equal(res$ratio, 0.8)
})

test_that("price_by_lifestage gives a mean for each life stage and group", {
  p <- price_by_lifestage(fixture_merged())
  expect_equal(nrow(p), 4L)
  expect_equal(p[LIFESTAGE == "YOUNG SINGLES/COUPLES" & group == "Mainstream", mean_price], 5)
  expect_equal(p[LIFESTAGE == "MIDAGE SINGLES/COUPLES" & group == "Mainstream", n], 1L)
})

test_that("affinity compares the target's brand shares with everyone else's", {
  a <- affinity(fixture_merged(), "BRAND")
  expect_equal(a$BRAND[1:2], c("Twisties", "Kettle"))
  expect_equal(a[BRAND == "Twisties", affinity], 4)
  expect_equal(a[BRAND == "Kettle", affinity], 2)
  expect_equal(a[BRAND == "Red Rock Deli", target_packets], 0)
  expect_equal(a[BRAND == "Woolworths", difference], -1)
})

test_that("affinity works for pack sizes and shares add to one", {
  a <- affinity(fixture_merged(), "PACK_SIZE")
  expect_equal(a$PACK_SIZE[1], 270L)
  expect_equal(sum(a$target_share), 1)
  expect_equal(sum(a$other_share), 1)
})

test_that("affinity gives a 95% interval around each ratio", {
  a <- affinity(fixture_merged(), "BRAND")
  kettle <- a[BRAND == "Kettle"]
  se <- sqrt(1 / 2 + 1 / 2 - 1 / 4 - 1 / 8)
  expect_equal(kettle$ci_low, 2 * exp(-1.96 * se))
  expect_equal(kettle$ci_high, 2 * exp(1.96 * se))
  expect_true(is.na(a[BRAND == "Red Rock Deli", ci_low]))
})

test_that("leading_group keeps the rows inside the top row's interval", {
  aff <- data.table(BRAND = c("A", "B", "C"), affinity = c(1.3, 1.2, 1.1),
                    ci_low = c(1.15, 1.1, 1.0))
  expect_equal(leading_group(aff)$BRAND, c("A", "B"))
  aff$ci_low[1] <- NA
  expect_equal(leading_group(aff)$BRAND, "A")
})

test_that("affinity can target any segment and refuses an empty one", {
  a <- affinity(fixture_merged(), "BRAND", target_lifestage = "OLDER FAMILIES", target_tier = "Budget")
  expect_equal(a$BRAND[1], "Woolworths")
  expect_error(affinity(fixture_merged(), "BRAND", target_lifestage = "NEW FAMILIES"), "no transactions")
})
