# The five README figures. Each one carries a single message, stated in its
# title; the numbers in titles and labels are computed from the inputs.

FIGURE_HEIGHTS <- c(
  "sales-by-segment.png" = 1150,
  "two-routes-to-sales.png" = 1050,
  "price-per-packet.png" = 820,
  "target-segment-affinity.png" = 1370,
  "transactions-per-day.png" = 700
)

segment_name <- function(lifestage, tier) {
  paste(tier, tolower(lifestage_label(lifestage)))
}

# "almost a quarter" when the share is just under 25%, otherwise the percentage.
share_words <- function(x) {
  if (abs(x - 0.25) < 0.0005) return("a quarter")
  if (x > 0.235 && x < 0.25) return("almost a quarter")
  pct(x)
}

number_word <- function(n) {
  words <- c("One", "Two", "Three", "Four", "Five", "Six", "Seven", "Eight", "Nine", "Ten")
  if (n >= 1 && n <= 10) words[n] else as.character(n)
}

fmt_p <- function(p) if (p < 0.001) "p < 0.001" else paste0("p = ", formatC(p, format = "f", digits = 3))

fig_sales_by_segment <- function(seg, period, n_transactions, n_customers, top_n = 3) {
  d <- data.table::copy(seg)
  d[, stage := factor(lifestage_label(LIFESTAGE), levels = rev(lifestage_label(LIFESTAGE_ORDER)))]
  d[, tier := factor(PREMIUM_CUSTOMER, levels = TIER_ORDER)]
  d[, top := rank <= top_n]
  top_share <- d[top == TRUE, sum(share)]

  title <- sprintf("%s of %d customer segments bring in %s of chip sales",
                   number_word(top_n), nrow(d), share_words(top_share))
  subtitle <- sprintf(
    "Chip sales by life stage and price tier, %s.\nThe %s largest segments, highlighted, take %s of the %s total.",
    period, tolower(number_word(top_n)), pct(top_share), paste0(dollars(sum(d$sales) / 1e6, 2), "m")
  )
  caption <- sprintf("%s transactions on %s loyalty cards, after removing salsa products and one bulk buyer.",
                     comma(n_transactions), comma(n_customers))

  ggplot2::ggplot(d, ggplot2::aes(tier, stage)) +
    ggplot2::geom_tile(ggplot2::aes(fill = top), width = 0.97, height = 0.9) +
    ggplot2::geom_text(
      data = d[top == FALSE], ggplot2::aes(label = dollars_k(sales)),
      size = pt(12), colour = PAL$ink2, family = FONT_FAMILY
    ) +
    ggplot2::geom_text(
      data = d[top == TRUE], ggplot2::aes(label = dollars_k(sales)),
      size = pt(13.5), fontface = "bold", colour = PAL$ink, family = FONT_FAMILY,
      nudge_y = 0.14
    ) +
    ggplot2::geom_text(
      data = d[top == TRUE], ggplot2::aes(label = paste0(pct(share), " of sales")),
      size = pt(10.5), colour = PAL$ink, family = FONT_FAMILY, nudge_y = -0.18
    ) +
    ggplot2::scale_fill_manual(values = c(`TRUE` = PAL$accent, `FALSE` = PAL$grid)) +
    ggplot2::scale_x_discrete(position = "top", expand = c(0, 0)) +
    ggplot2::scale_y_discrete(expand = c(0, 0)) +
    ggplot2::labs(x = NULL, y = NULL, title = title, subtitle = subtitle, caption = caption) +
    theme_report() +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_blank(),
      axis.text.x.top = ggplot2::element_text(size = 11, face = "bold", colour = PAL$ink,
                                              margin = ggplot2::margin(b = 6)),
      axis.text.y = ggplot2::element_text(size = 11, colour = PAL$ink, margin = ggplot2::margin(r = 6))
    )
}

# Grey groups named on the scatter: the life stages the README compares.
ROUTE_GROUPS <- list(
  "Older and young families" = c("OLDER FAMILIES", "YOUNG FAMILIES"),
  "Young singles/couples" = "YOUNG SINGLES/COUPLES"
)

fig_two_routes <- function(seg, period, top_n = 3) {
  d <- data.table::copy(seg)
  d[, top := rank <= top_n]
  d[, label := sprintf("%s\n%s customers, %.1f packets each",
                       segment_name(LIFESTAGE, PREMIUM_CUSTOMER), comma(customers), packets_per_customer)]
  x_max <- ceiling(max(d$customers) / 1000) * 1000 + 2000
  y_max <- ceiling(max(d$packets_per_customer)) + 1
  d[, right_side := customers > 0.75 * x_max]

  # Each group label sits just above or below its grey points, starting at the
  # leftmost one; a single life stage also names the tiers shown in grey.
  groups <- data.table::rbindlist(lapply(names(ROUTE_GROUPS), function(g) {
    pts <- d[top == FALSE & LIFESTAGE %in% ROUTE_GROUPS[[g]]]
    if (!nrow(pts)) return(NULL)
    tiers <- intersect(TIER_ORDER, pts$PREMIUM_CUSTOMER)
    if (length(ROUTE_GROUPS[[g]]) == 1 && length(tiers) < length(TIER_ORDER)) {
      g <- paste0(g, ", ", tolower(paste(tiers, collapse = " and ")))
    }
    above <- mean(pts$packets_per_customer) > mean(d$packets_per_customer)
    data.table::data.table(
      label = g, x = min(pts$customers) - 60,
      y = if (above) max(pts$packets_per_customer) + 0.55 else min(pts$packets_per_customer) - 0.55
    )
  }))

  ggplot2::ggplot(d, ggplot2::aes(customers, packets_per_customer)) +
    # Grey points have no ring, so two segments that almost coincide read as an
    # overlap rather than as one notched point.
    ggplot2::geom_point(data = d[top == FALSE], shape = 16, colour = PAL$context, alpha = 0.8,
                        stroke = 0, size = 3.6) +
    ggplot2::geom_point(data = d[top == TRUE], shape = 21, fill = PAL$accent, colour = PAL$surface,
                        stroke = 0.7, size = 4.6) +
    ggplot2::geom_text(
      data = groups, ggplot2::aes(x, y, label = label), hjust = 0, size = pt(10),
      colour = PAL$ink2, family = FONT_FAMILY
    ) +
    ggplot2::geom_text(
      data = d[top == TRUE & right_side == FALSE], ggplot2::aes(label = label),
      hjust = 0, nudge_x = 180, lineheight = 1.05, size = pt(10.5), colour = PAL$ink,
      family = FONT_FAMILY
    ) +
    ggplot2::geom_text(
      data = d[top == TRUE & right_side == TRUE], ggplot2::aes(label = label),
      hjust = 1, nudge_x = -180, lineheight = 1.05, size = pt(10.5), colour = PAL$ink,
      family = FONT_FAMILY
    ) +
    ggplot2::scale_x_continuous(limits = c(0, x_max), expand = c(0, 0), labels = comma,
                                breaks = seq(0, x_max, 2000)) +
    ggplot2::scale_y_continuous(limits = c(0, y_max), expand = c(0, 0), breaks = seq(0, y_max, 2)) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(
      x = "Customers in the segment", y = "Packets per customer",
      title = "Two routes to the top: more shoppers, or more packets per shopper",
      subtitle = paste0(
        "Customers and packets per customer for the ", nrow(d),
        " life-stage and price-tier segments, ", period, ".\n",
        "The ", tolower(number_word(top_n)), " segments with the highest sales are in orange."
      )
    ) +
    theme_report() +
    ggplot2::theme(axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = 8)),
                   axis.title.y = ggplot2::element_text(margin = ggplot2::margin(r = 8)))
}

fig_price_per_packet <- function(price_stage, tests) {
  d <- data.table::copy(price_stage)
  d[, stage := factor(lifestage_label(LIFESTAGE), levels = lifestage_label(PRICE_TEST_LIFESTAGES))]
  d[, group := factor(group, levels = c("Budget and premium", "Mainstream"))]
  d[, gap := mean_price / mean_price[group != "Mainstream"] - 1, by = stage]
  d[, label := ifelse(group == "Mainstream",
                      paste0(dollars(mean_price, 2), " (", signed_pct(gap), ")"),
                      dollars(mean_price, 2))]
  tx <- tests[level == "transaction"]
  cu <- tests[level == "customer"]

  title <- sprintf("Mainstream young and midage singles/couples pay %s more per packet",
                   pct(tx$ratio - 1, 0))
  subtitle <- paste0(
    "Average price per packet. Welch t-test, mainstream against budget and premium in these two life stages:\n",
    sprintf("per transaction %s vs %s (t = %.1f, %s); per customer %s vs %s (t = %.1f, %s).",
            dollars(tx$mean_mainstream, 2), dollars(tx$mean_other, 2), tx$t, fmt_p(tx$p_value),
            dollars(cu$mean_mainstream, 2), dollars(cu$mean_other, 2), cu$t, fmt_p(cu$p_value))
  )
  x_max <- ceiling(max(d$mean_price) * 1.12 * 2) / 2

  ggplot2::ggplot(d, ggplot2::aes(mean_price, group)) +
    ggplot2::geom_col(ggplot2::aes(fill = group == "Mainstream"), width = 0.66) +
    ggplot2::geom_text(
      ggplot2::aes(label = label),
      hjust = 0, nudge_x = 0.05, size = pt(11.5), colour = PAL$ink, family = FONT_FAMILY
    ) +
    ggplot2::facet_wrap(~stage, ncol = 1) +
    ggplot2::scale_fill_manual(values = c(`TRUE` = PAL$accent, `FALSE` = PAL$context)) +
    ggplot2::scale_x_continuous(limits = c(0, x_max), expand = c(0, 0),
                                breaks = seq(0, floor(x_max)), labels = function(x) dollars(x, 0)) +
    ggplot2::labs(x = NULL, y = NULL, title = title, subtitle = subtitle) +
    theme_report() +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_text(size = 11, colour = PAL$ink),
      strip.text = ggplot2::element_text(size = 11.5, face = "bold", colour = PAL$ink, hjust = 0,
                                         margin = ggplot2::margin(t = 6, b = 4)),
      panel.spacing.y = ggplot2::unit(10, "pt")
    )
}

affinity_panel <- function(d, labels, panel_title, x_limits) {
  d <- data.table::copy(d)
  d[, item := factor(labels, levels = rev(labels))]
  d[, above := difference > 0]
  d[, leading := seq_len(.N) <= nrow(leading_group(d))]
  ggplot2::ggplot(d, ggplot2::aes(difference, item)) +
    ggplot2::geom_col(ggplot2::aes(fill = leading), width = 0.72) +
    ggplot2::geom_vline(xintercept = 0, colour = PAL$ink2, linewidth = 0.4) +
    ggplot2::geom_text(
      ggplot2::aes(label = signed_pct(difference), hjust = ifelse(above, -0.2, 1.2)),
      size = pt(10), colour = PAL$ink2, family = FONT_FAMILY
    ) +
    ggplot2::scale_fill_manual(values = c(`TRUE` = PAL$accent, `FALSE` = PAL$context)) +
    ggplot2::scale_x_continuous(limits = x_limits, expand = c(0, 0), labels = signed_pct,
                                breaks = seq(-0.5, 0.25, 0.25)) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(x = NULL, y = NULL, title = panel_title) +
    theme_report() +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(size = 12, face = "bold", colour = PAL$ink),
      axis.text.y = ggplot2::element_text(size = 10.5, colour = PAL$ink),
      plot.margin = ggplot2::margin(4, 10, 4, 4)
    )
}

fig_affinity <- function(brand_aff, pack_aff, pack_note = NULL) {
  lo <- floor(min(brand_aff$difference, pack_aff$difference) * 10) / 10 - 0.15
  hi <- ceiling(max(brand_aff$difference, pack_aff$difference) * 10) / 10 + 0.15
  n_brands <- nrow(leading_group(brand_aff))
  lead_sizes <- leading_group(pack_aff)$PACK_SIZE
  largest <- sort(unique(pack_aff$PACK_SIZE), decreasing = TRUE)[seq_along(lead_sizes)]
  packs <- if (setequal(lead_sizes, largest)) {
    if (length(lead_sizes) == 1) "the largest pack"
    else paste("the", tolower(number_word(length(lead_sizes))), "largest packs")
  } else {
    paste(tolower(number_word(length(lead_sizes))), if (length(lead_sizes) == 1) "pack size" else "pack sizes")
  }
  title <- sprintf("%s lean most towards\n%s %s and %s",
                   segment_name(TARGET_LIFESTAGE, TARGET_TIER), tolower(number_word(n_brands)),
                   if (n_brands == 1) "brand" else "brands", packs)
  subtitle <- paste0(
    sprintf("Their share of packets against every other customer's share: %s means %.2f times as large.\n",
            signed_pct(brand_aff$difference[1]), brand_aff$affinity[1]),
    "Orange: inside the top bar's 95% interval, too close to rank.",
    if (!is.null(pack_note)) paste0(" ", pack_note) else ""
  )
  p1 <- affinity_panel(brand_aff, brand_aff$BRAND, "Brand", c(lo, hi))
  p2 <- affinity_panel(pack_aff, paste0(pack_aff$PACK_SIZE, "g"), "Pack size", c(lo, hi))
  patchwork::wrap_plots(p1, p2, nrow = 1) +
    patchwork::plot_annotation(
      title = title, subtitle = subtitle,
      theme = theme_report() + ggplot2::theme(plot.margin = ggplot2::margin(18, 24, 10, 18))
    )
}

fig_transactions_per_day <- function(daily) {
  d <- data.table::copy(daily)
  gap <- d[transactions == 0L]
  peak <- d[which.max(transactions)]
  trading <- d[transactions > 0L]
  y_max <- ceiling(max(d$transactions) / 100) * 100 + 100

  day_name <- function(date) {
    if (format(date, "%m-%d") == "12-25") paste("Christmas Day", format(date, "%Y")) else day_month(date)
  }
  title <- if (nrow(gap) == 0) {
    "Every day of the period has transactions"
  } else if (nrow(gap) == 1) {
    paste(day_name(gap$DATE), "is the only day of the year with no transactions")
  } else {
    paste(nrow(gap), "days of the year have no transactions")
  }
  subtitle <- sprintf(
    "Transactions per day, %s to %s. %s %d days average %s; the busiest is %s with %s.",
    day_month(min(d$DATE)), day_month(max(d$DATE)), if (nrow(gap)) "The other" else "The",
    nrow(trading), comma(mean(trading$transactions)),
    day_month(peak$DATE, year = FALSE), comma(peak$transactions)
  )
  month_starts <- seq(as.Date(format(min(d$DATE), "%Y-%m-01")), max(d$DATE), by = "month")
  month_labels <- function(x) {
    ifelse(format(x, "%m") %in% c("01", "07"), paste0(month_name(x, TRUE), "\n", format(x, "%Y")),
           month_name(x, TRUE))
  }
  gap_layers <- if (nrow(gap)) {
    around_gap <- d[DATE >= min(gap$DATE) - 1 & DATE <= max(gap$DATE) + 1]
    gap_label <- if (nrow(gap) == 1) {
      paste0(day_month(gap$DATE, year = FALSE, short = TRUE), ": no transactions")
    } else {
      paste(nrow(gap), "days with no transactions")
    }
    list(
      ggplot2::geom_line(data = around_gap, colour = PAL$accent, linewidth = 0.8),
      ggplot2::geom_point(data = gap, colour = PAL$accent, size = 3.4),
      ggplot2::annotate(
        "text", x = min(gap$DATE) + 9, y = 60, label = gap_label,
        hjust = 0, size = pt(11), colour = PAL$ink, fontface = "bold", family = FONT_FAMILY
      )
    )
  }

  ggplot2::ggplot(d, ggplot2::aes(DATE, transactions)) +
    ggplot2::geom_line(colour = PAL$muted, linewidth = 0.4) +
    gap_layers +
    ggplot2::annotate(
      "text", x = peak$DATE - 4, y = peak$transactions + 40,
      label = paste0(day_month(peak$DATE, year = FALSE, short = TRUE), ": ", comma(peak$transactions)),
      hjust = 1, size = pt(10), colour = PAL$ink2, family = FONT_FAMILY
    ) +
    ggplot2::scale_x_date(breaks = month_starts, labels = month_labels,
                          expand = ggplot2::expansion(mult = c(0.01, 0.01))) +
    ggplot2::scale_y_continuous(limits = c(0, y_max), expand = c(0, 0), labels = comma,
                                breaks = seq(0, y_max, 300)) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(x = NULL, y = NULL, title = title, subtitle = subtitle) +
    theme_report() +
    ggplot2::theme(panel.grid.major.x = ggplot2::element_blank())
}

# Draw all five figures into fig_dir and return their paths.
draw_figures <- function(res, fig_dir) {
  figs <- list(
    "sales-by-segment.png" = fig_sales_by_segment(
      res$segments, res$period, res$n_transactions, res$n_customers
    ),
    "two-routes-to-sales.png" = fig_two_routes(res$segments, res$period),
    "price-per-packet.png" = fig_price_per_packet(res$price_by_lifestage, res$price_tests),
    "target-segment-affinity.png" = fig_affinity(res$brand_affinity, res$pack_affinity, res$pack_note),
    "transactions-per-day.png" = fig_transactions_per_day(res$daily)
  )
  paths <- file.path(fig_dir, names(figs))
  for (i in seq_along(figs)) save_figure(figs[[i]], paths[i], FIGURE_HEIGHTS[[names(figs)[i]]])
  invisible(paths)
}
