# Segment metrics, the price-per-packet t-tests and the affinity tables.

PRICE_TEST_LIFESTAGES <- c("YOUNG SINGLES/COUPLES", "MIDAGE SINGLES/COUPLES")
TARGET_LIFESTAGE <- "YOUNG SINGLES/COUPLES"
TARGET_TIER <- "Mainstream"

# Sales, customers, packets per customer and price per packet for every
# life stage x price tier segment, largest sales first.
segment_summary <- function(dt) {
  seg <- dt[, .(
    sales = sum(TOT_SALES),
    customers = data.table::uniqueN(LYLTY_CARD_NBR),
    packets = sum(PROD_QTY),
    transactions = .N
  ), by = .(LIFESTAGE, PREMIUM_CUSTOMER)]
  seg[, share := sales / sum(sales)]
  seg[, sales_per_customer := sales / customers]
  seg[, packets_per_customer := packets / customers]
  seg[, price_per_packet := sales / packets]
  seg[, rank := data.table::frank(-sales, ties.method = "min")]
  data.table::setorder(seg, rank)
  seg[]
}

# Price per packet for the life stages being compared, one row per
# transaction or per customer (total spend over total packets).
price_observations <- function(dt, lifestages = PRICE_TEST_LIFESTAGES,
                               level = c("transaction", "customer")) {
  level <- match.arg(level)
  d <- dt[LIFESTAGE %in% lifestages]
  d[, group := ifelse(PREMIUM_CUSTOMER == "Mainstream", "Mainstream", "Budget and premium")]
  if (level == "transaction") {
    return(d[, .(LIFESTAGE, group, price = TOT_SALES / PROD_QTY)])
  }
  d[, .(price = sum(TOT_SALES) / sum(PROD_QTY)), by = .(LYLTY_CARD_NBR, LIFESTAGE, group)]
}

# Welch two-sample t-test of price per packet: mainstream against budget and
# premium combined, within the given life stages.
price_test <- function(dt, lifestages = PRICE_TEST_LIFESTAGES,
                       level = c("transaction", "customer")) {
  level <- match.arg(level)
  d <- price_observations(dt, lifestages, level)
  x <- d[group == "Mainstream", price]
  y <- d[group != "Mainstream", price]
  tt <- stats::t.test(x, y, var.equal = FALSE)
  data.table::data.table(
    level = level,
    n_mainstream = length(x),
    n_other = length(y),
    mean_mainstream = mean(x),
    mean_other = mean(y),
    difference = mean(x) - mean(y),
    ratio = mean(x) / mean(y),
    t = unname(tt$statistic),
    df = unname(tt$parameter),
    p_value = tt$p.value,
    ci_low = tt$conf.int[1],
    ci_high = tt$conf.int[2]
  )
}

# Mean price per packet with a 95% interval for each life stage and group.
price_by_lifestage <- function(dt, lifestages = PRICE_TEST_LIFESTAGES, level = "transaction") {
  d <- price_observations(dt, lifestages, level)
  out <- d[, .(mean_price = mean(price), n = .N, se = stats::sd(price) / sqrt(.N)),
           by = .(LIFESTAGE, group)]
  out[, `:=`(ci_low = mean_price - 1.96 * se, ci_high = mean_price + 1.96 * se)]
  data.table::setorder(out, LIFESTAGE, group)
  out[]
}

# How much more (or less) the target segment buys of each level of `by`,
# measured on packets: the target's share divided by everyone else's share.
# The 95% interval comes from the packet counts on the log scale; it treats
# packets as independent, so with repeat buyers the true interval is wider.
affinity <- function(dt, by, target_lifestage = TARGET_LIFESTAGE, target_tier = TARGET_TIER) {
  is_target <- dt$LIFESTAGE == target_lifestage & dt$PREMIUM_CUSTOMER == target_tier
  if (!any(is_target)) stop("The target segment has no transactions.", call. = FALSE)
  target <- dt[is_target, .(target_packets = sum(PROD_QTY)), by = by]
  other <- dt[!is_target, .(other_packets = sum(PROD_QTY)), by = by]
  out <- merge(target, other, by = by, all = TRUE)
  out[is.na(target_packets), target_packets := 0L]
  out[is.na(other_packets), other_packets := 0L]
  out[, target_share := target_packets / sum(target_packets)]
  out[, other_share := other_packets / sum(other_packets)]
  out[, affinity := target_share / other_share]
  out[, difference := affinity - 1]
  se <- with(out, sqrt(1 / target_packets + 1 / other_packets -
                         1 / sum(target_packets) - 1 / sum(other_packets)))
  se[out$target_packets == 0 | out$other_packets == 0] <- NA
  out[, `:=`(ci_low = affinity * exp(-1.96 * se), ci_high = affinity * exp(1.96 * se))]
  data.table::setorder(out, -affinity)
  out[]
}

# The rows too close to the top one to rank: those whose affinity falls
# inside the top row's 95% interval. `aff` is sorted as affinity() returns it.
leading_group <- function(aff) {
  aff[affinity >= min(aff$ci_low[1], aff$affinity[1], na.rm = TRUE)]
}
