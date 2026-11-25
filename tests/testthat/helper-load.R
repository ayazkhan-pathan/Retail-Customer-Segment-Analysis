# Load the analysis code and build the small made-up fixtures every test uses.
suppressPackageStartupMessages(library(data.table))
for (f in c("helpers.R", "cleaning.R", "analysis.R", "theme.R", "figures.R", "pipeline.R", "cli.R")) {
  source(file.path("..", "..", "R", f))
}

# Eleven lines over six days (Excel serials 43282 to 43287, 1 to 6 July 2018).
# Lines 2 and 3 are salsa (3 is a salsa-flavoured chip), card 9 is a bulk
# buyer with a 200-packet line, and no line falls on 43285 (4 July 2018).
fixture_transactions <- function() {
  data.table(
    DATE = c(43282, 43282, 43283, 43283, 43284, 43284, 43286, 43286, 43286, 43287, 43287),
    STORE_NBR = c(1, 1, 2, 2, 3, 3, 1, 4, 1, 2, 4),
    LYLTY_CARD_NBR = c(1, 1, 2, 3, 4, 5, 5, 9, 1, 2, 9),
    TXN_ID = c(1, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10),
    PROD_NBR = c(10, 20, 30, 40, 50, 60, 10, 70, 50, 10, 80),
    PROD_NAME = c(
      "Kettle Chilli 175g",
      "Doritos Salsa Mild  300g",
      "Smiths Crinkle Cut  Tomato Salsa 150g",
      "RRD Honey Soy       Chicken 165g",
      "Twisties Chicken270g",
      "WW Original Corn    Chips 200g",
      "Kettle Chilli 175g",
      "Dorito Corn Chp     Supreme 380g",
      "Twisties Chicken270g",
      "Kettle Chilli 175g",
      "Smiths Chip Thinly  S/Cream&Onion 175g"
    ),
    PROD_QTY = c(2, 1, 1, 2, 1, 3, 1, 200, 2, 1, 1),
    TOT_SALES = c(10.8, 2.6, 2.6, 6.0, 4.6, 5.7, 5.4, 650, 9.2, 5.4, 3.0)
  )
}

fixture_customers <- function() {
  data.table(
    LYLTY_CARD_NBR = c(1L, 2L, 3L, 4L, 5L, 7L, 9L),
    LIFESTAGE = c("YOUNG SINGLES/COUPLES", "YOUNG SINGLES/COUPLES", "MIDAGE SINGLES/COUPLES",
                  "MIDAGE SINGLES/COUPLES", "OLDER FAMILIES", "RETIREES", "RETIREES"),
    PREMIUM_CUSTOMER = c("Mainstream", "Budget", "Mainstream", "Premium", "Budget", "Premium",
                         "Mainstream")
  )
}

# The seven clean lines with pack size, brand and segment attached.
fixture_merged <- function() {
  tx <- clean_transactions(tidy_transactions(fixture_transactions()))$data
  merge_customers(add_product_features(tx), fixture_customers())
}
