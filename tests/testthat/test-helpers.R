test_that("excel_to_date converts Excel serial numbers", {
  expect_equal(excel_to_date(c(43282, 43646)), as.Date(c("2018-07-01", "2019-06-30")))
  expect_equal(excel_to_date(43459), as.Date("2018-12-25"))
})

test_that("excel_to_date keeps NA and accepts serials stored as text", {
  expect_equal(excel_to_date(c("43282", NA)), as.Date(c("2018-07-01", NA)))
})

test_that("excel_to_date leaves dates alone and converts date-times", {
  d <- as.Date("2018-10-17")
  expect_identical(excel_to_date(d), d)
  expect_equal(excel_to_date(as.POSIXct("2018-10-17 00:00:00", tz = "UTC")), d)
})

test_that("pack_size reads the size at the end of a name", {
  expect_equal(pack_size("Kettle Chilli 175g"), 175L)
  expect_equal(pack_size("Pringles Barbeque   134g"), 134L)
})

test_that("pack_size reads a size in the middle of a name", {
  expect_equal(pack_size("Kettle 135g Swt Pot Sea Salt"), 135L)
})

test_that("pack_size copes with missing spaces and a capital G", {
  expect_equal(pack_size("Twisties Chicken270g"), 270L)
  expect_equal(pack_size("Natural Chip        Compny SeaSalt175g"), 175L)
  expect_equal(pack_size("Grain Waves Sour    Cream&Chives 210G"), 210L)
  expect_equal(pack_size("Smiths Crinkle Cut  Chips Chs&Onion170g"), 170L)
})

test_that("pack_size returns NA when there is no size", {
  expect_equal(pack_size(c("Mystery bag", NA, "Kettle Chilli 175g")), c(NA, NA, 175L))
})

test_that("brand_name merges the abbreviations found in the data", {
  names <- c("RRD Pc Sea Salt     165g", "Red Rock Deli Thai  Chilli&Lime 150g",
             "Snbts Whlgrn Crisps Cheddr&Mstrd 90g", "Infzns Crn Crnchers Tangy Gcamole 110g",
             "WW Crinkle Cut      Chicken 175g", "NCC Sour Cream &    Garden Chives 175g",
             "Smith Crinkle Cut   Bolognese 150g", "Dorito Corn Chp     Supreme 380g",
             "GrnWves Plus Btroot & Chilli Jam 180g", "Grain Waves         Sweet Chilli 210g")
  expect_equal(brand_name(names), c("Red Rock Deli", "Red Rock Deli", "Sunbites", "Infuzions",
                                    "Woolworths", "Natural Chip Co", "Smiths", "Doritos",
                                    "Grain Waves", "Grain Waves"))
})

test_that("brand_name ignores case and keeps full brand names", {
  expect_equal(brand_name(c("KETTLE Chilli 175g", "pringles Original   Crisps 134g")),
               c("Kettle", "Pringles"))
  expect_equal(brand_name("CCs Original 175g"), "CCs")
})

test_that("brand_name keeps an unknown first word and NA", {
  expect_equal(brand_name(c("Zesty Lime Chips 150g", NA)), c("Zesty", NA))
})

test_that("the alias table maps onto 21 brands", {
  expect_length(unique(BRAND_ALIASES), 21)
  expect_true(all(names(BRAND_ALIASES) == toupper(names(BRAND_ALIASES))))
})

test_that("dates are written in English whatever the locale", {
  d <- as.Date(c("2018-07-01", "2018-12-24"))
  expect_equal(month_name(d), c("July", "December"))
  expect_equal(day_month(d), c("1 July 2018", "24 December 2018"))
  expect_equal(day_month(d, year = FALSE, short = TRUE), c("1 Jul", "24 Dec"))
})

test_that("lifestage_label gives sentence case", {
  expect_equal(lifestage_label(c("YOUNG SINGLES/COUPLES", "RETIREES")),
               c("Young singles/couples", "Retirees"))
})
