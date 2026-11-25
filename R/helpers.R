# Small parsing helpers: Excel dates, pack sizes and brand names.

# Convert Excel serial day numbers to Date.
#
# Excel on Windows counts days from 1899-12-30 (the 1900 leap-year bug is
# absorbed by that origin), so serial 43282 is 2018-07-01.
excel_to_date <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x))
  as.Date(as.numeric(x), origin = "1899-12-30")
}

# Month and day names in English whatever the system locale, which format()
# would follow: month_name(x) -> "December", day_month(x) -> "24 December 2018".
month_name <- function(x, short = FALSE) {
  (if (short) month.abb else month.name)[as.integer(format(x, "%m"))]
}

day_month <- function(x, year = TRUE, short = FALSE) {
  out <- paste(as.integer(format(x, "%d")), month_name(x, short))
  if (year) paste(out, format(x, "%Y")) else out
}

# Pack size in grams from a product name, e.g. "Twisties Chicken270g" -> 270.
#
# Takes the first run of digits followed by "g" or "G"; NA when there is none.
pack_size <- function(prod_name) {
  pattern <- "^.*?([0-9]+)[gG]\\b.*$"
  has_size <- grepl(pattern, prod_name, perl = TRUE)
  out <- rep(NA_integer_, length(prod_name))
  out[has_size] <- as.integer(sub(pattern, "\\1", prod_name[has_size], perl = TRUE))
  out
}

# First word of the product name (upper case) -> brand. The short forms were
# checked against the 114 product names in the transaction file.
BRAND_ALIASES <- c(
  BURGER = "Burger Rings",
  CCS = "CCs",
  CHEETOS = "Cheetos",
  CHEEZELS = "Cheezels",
  COBS = "Cobs",
  DORITO = "Doritos",
  DORITOS = "Doritos",
  FRENCH = "French Fries",
  GRAIN = "Grain Waves",
  GRNWVES = "Grain Waves",
  INFUZIONS = "Infuzions",
  INFZNS = "Infuzions",
  KETTLE = "Kettle",
  NATURAL = "Natural Chip Co",
  NCC = "Natural Chip Co",
  OLD = "Old El Paso",
  PRINGLES = "Pringles",
  RED = "Red Rock Deli",
  RRD = "Red Rock Deli",
  SMITH = "Smiths",
  SMITHS = "Smiths",
  SNBTS = "Sunbites",
  SUNBITES = "Sunbites",
  THINS = "Thins",
  TOSTITOS = "Tostitos",
  TWISTIES = "Twisties",
  TYRRELLS = "Tyrrells",
  WOOLWORTHS = "Woolworths",
  WW = "Woolworths"
)

# Brand from a product name, merging the abbreviations used in the data.
#
# Unknown first words are returned as they appear, so a new brand shows up in
# the tables instead of disappearing.
brand_name <- function(prod_name) {
  first <- sub("\\s.*$", "", trimws(prod_name))
  key <- toupper(gsub("[^A-Za-z]", "", first))
  out <- unname(BRAND_ALIASES[key])
  unknown <- is.na(out) & !is.na(prod_name)
  out[unknown] <- first[unknown]
  out
}

# "YOUNG SINGLES/COUPLES" -> "Young singles/couples".
lifestage_label <- function(x) {
  x <- tolower(x)
  paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))
}

# Life stages in order of age, used for every table and figure.
LIFESTAGE_ORDER <- c(
  "YOUNG SINGLES/COUPLES", "MIDAGE SINGLES/COUPLES", "NEW FAMILIES",
  "YOUNG FAMILIES", "OLDER FAMILIES", "OLDER SINGLES/COUPLES", "RETIREES"
)
TIER_ORDER <- c("Budget", "Mainstream", "Premium")
