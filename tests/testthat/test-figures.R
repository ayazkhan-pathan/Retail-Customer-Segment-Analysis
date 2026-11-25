test_that("number formats match the README", {
  expect_equal(dollars(1805177.7), "$1,805,178")
  expect_equal(dollars(4.0398, 2), "$4.04")
  expect_equal(dollars_k(156863.75), "$157k")
  expect_equal(pct(0.2490696), "24.9%")
  expect_equal(comma(677.857), "678")
})

test_that("signed_pct uses a plus sign and a true minus sign", {
  expect_equal(signed_pct(c(0.2281, -0.5564, 0.0003)), c("+23%", "−56%", "0%"))
})

test_that("share_words only says a quarter when it is one", {
  expect_equal(share_words(0.2491), "almost a quarter")
  expect_equal(share_words(0.25), "a quarter")
  expect_equal(share_words(0.30), "30.0%")
})

test_that("segment_name reads naturally", {
  expect_equal(segment_name("YOUNG SINGLES/COUPLES", "Mainstream"), "Mainstream young singles/couples")
})

# ggplot objects are lazy, so build every layer (each panel of a patchwork)
# to catch errors that would only show when the figure is drawn.
expect_builds <- function(p) {
  plots <- if (inherits(p, "patchwork")) c(p$patches$plots, list(p)) else list(p)
  for (q in plots) expect_no_error(ggplot2::ggplot_build(q))
}

test_that("every figure builds from the fixture", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")
  res <- analyse_sales(fixture_transactions(), fixture_customers())
  expect_builds(fig_sales_by_segment(res$segments, res$period, 7, 5))
  expect_builds(fig_two_routes(res$segments, res$period))
  expect_builds(fig_price_per_packet(res$price_by_lifestage, res$price_tests))
  expect_s3_class(fig_affinity(res$brand_affinity, res$pack_affinity, res$pack_note), "patchwork")
  expect_builds(fig_affinity(res$brand_affinity, res$pack_affinity, res$pack_note))
  expect_builds(fig_transactions_per_day(res$daily))
})

test_that("the daily figure copes with a calendar that has no empty day", {
  skip_if_not_installed("ggplot2")
  daily <- data.table(DATE = as.Date("2018-07-01") + 0:4, transactions = c(5L, 6L, 9L, 4L, 5L))
  p <- fig_transactions_per_day(daily)
  expect_equal(p$labels$title, "Every day of the period has transactions")
  expect_builds(p)
})

test_that("the hero title states the top three's share in words", {
  skip_if_not_installed("ggplot2")
  res <- analyse_sales(fixture_transactions(), fixture_customers())
  p <- fig_sales_by_segment(res$segments, res$period, 7, 5)
  expect_match(p$labels$title, "^Three of 5 customer segments bring in")
})
