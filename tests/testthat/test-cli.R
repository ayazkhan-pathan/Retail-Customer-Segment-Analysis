defaults <- list(data_dir = "data", out_dir = "outputs")

test_that("parse_cli keeps the defaults when given nothing", {
  opts <- parse_cli(character(), defaults, flags = "no_figures")
  expect_equal(opts$data_dir, "data")
  expect_false(opts$no_figures)
  expect_false(opts$help)
})

test_that("parse_cli reads --name value, --name=value and switches", {
  opts <- parse_cli(c("--data-dir", "raw", "--out-dir=tables", "--no-figures"), defaults,
                    flags = "no_figures")
  expect_equal(opts$data_dir, "raw")
  expect_equal(opts$out_dir, "tables")
  expect_true(opts$no_figures)
})

test_that("parse_cli recognises help", {
  expect_true(parse_cli("-h", defaults)$help)
  expect_true(parse_cli("--help", defaults)$help)
})

test_that("parse_cli rejects unknown options and missing values", {
  expect_error(parse_cli("--colour", defaults), "Unknown option")
  expect_error(parse_cli("--data-dir", defaults), "needs a value")
  expect_error(parse_cli("data", defaults), "Unexpected argument")
  expect_error(parse_cli("--no-figures=yes", defaults, flags = "no_figures"), "takes no value")
})
