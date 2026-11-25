# Customer Segment Analysis of Supermarket Chip Sales

[![CI](https://github.com/ayazkhan-pathan/Retail-Customer-Segment-Analysis/actions/workflows/ci.yml/badge.svg)](https://github.com/ayazkhan-pathan/Retail-Customer-Segment-Analysis/actions/workflows/ci.yml) [![licence: MIT](https://img.shields.io/badge/licence-MIT-blue.svg)](LICENSE)

Which shoppers drive a supermarket's chip sales, and what do they buy? A year
of loyalty-card data (\$1.81m of chip sales from 71,287 customers, July 2018
to June 2019) shows three of the 21 life-stage and price-tier segments
bringing in 24.9% of sales: budget older families by buying about nine
packets a year each, mainstream young singles/couples and mainstream retirees
by being the most numerous. Mainstream young and midage singles/couples also
pay 9% more per packet than budget and premium shoppers in the same life
stages, and mainstream young singles/couples lean most strongly towards six
brands, led in volume by Kettle, Doritos and Pringles.

<p align="center"><img src="docs/images/sales-by-segment.png" alt="Highlight table of chip sales by seven life stages and three price tiers. Three cells stand out: budget older families $157k (8.7% of sales), mainstream young singles/couples $148k (8.2%) and mainstream retirees $145k (8.0%), together 24.9% of $1.81m. The smallest segments are the three new-family tiers at $11k to $21k." width="100%"></p>
<p align="center"><sub><i>Chip sales by life stage and price tier. Drawn by fig_sales_by_segment() in R/figures.R.</i></sub></p>

## Key findings

- **Two routes to the top.** Budget older families (\$156,864) get there by buying more: older families buy 9.1 to 9.3 packets per customer a year in every tier, against 4.3 to 4.6 for young singles/couples, so budget older families are worth \$34 a customer against \$25 overall. Mainstream young singles/couples (\$147,582) and mainstream retirees (\$145,169) get there on numbers instead: with 7,917 and 6,358 customers they are the two largest segments, at \$19 and \$23 a customer.
- **Mainstream young and midage singles/couples pay more per packet.** They pay \$4.04 against \$3.71 for budget and premium shoppers in the same life stages (Welch t = 37.6 over 57,367 transactions; per customer \$4.11 against \$3.67, t = 37.9; both p < 0.001).
- **Six brands are the most over-represented in what mainstream young singles/couples buy.** Tyrrells, Twisties, Doritos, Kettle, Tostitos and Pringles each take a 19 to 23% larger share of the segment's packets than of everyone else's, too close together to rank. Kettle, Doritos and Pringles carry the volume, 44% of the segment's packets. Burger Rings take a 56% smaller share, Woolworths 51% and Sunbites 50%.
- **The same segment leans towards the largest packs.** 270g, 380g and 330g take a 22 to 27% larger share of its packets. All 270g packs are Twisties, but the 330g and 380g packs come from Smiths, Doritos and Cheezels.

<p align="center"><img src="docs/images/two-routes-to-sales.png" alt="Scatter of customers against packets per customer for the 21 segments. Budget older families sit high (4,611 customers, 9.1 packets each) beside the other older- and young-family segments; mainstream young singles/couples sit far right (7,917 customers, 4.6 packets each) and mainstream retirees between (6,358 customers, 5.9 packets each). Budget and premium young singles/couples sit low, at about 4.3 packets each." width="100%"></p>
<p align="center"><sub><i>Customers and packets per customer by segment. Drawn by fig_two_routes() in R/figures.R.</i></sub></p>

<p align="center"><img src="docs/images/price-per-packet.png" alt="Bar chart of average price per packet. Young singles/couples: mainstream $4.07, 11% above budget and premium at $3.66. Midage singles/couples: mainstream $3.99, 6% above budget and premium at $3.76." width="100%"></p>
<p align="center"><sub><i>Price per packet, mainstream against budget and premium. Drawn by fig_price_per_packet() in R/figures.R.</i></sub></p>

<p align="center"><img src="docs/images/target-segment-affinity.png" alt="Two bar charts of how much more or less mainstream young singles/couples buy than other shoppers. Brands: six highlighted, from Tyrrells +23% to Pringles +19%, then Cobs +14% down to Woolworths −51% and Burger Rings −56%. Pack sizes: the three largest highlighted, 270g +27%, 380g +26% and 330g +22%, down to 220g −56%." width="100%"></p>
<p align="center"><sub><i>Brand and pack-size affinity of mainstream young singles/couples. Drawn by fig_affinity() in R/figures.R.</i></sub></p>

## Recommendations for the category manager

1. **Grow mainstream young singles/couples through frequency.** They are the most numerous segment but buy only 4.6 packets each a year. Each extra packet per customer is worth about \$32,000 a year at their \$4.07 average.
2. **Aim Kettle, Doritos and Pringles offers at that segment through its loyalty cards.** These three are the high-volume end of the six brands it leans towards most. Trial the offers in a few stores before rolling them out (see [Limitations](#limitations)).
3. **Test 330g and 380g packs in the same trial.** They lean the same way (+22% and +26%) and between them come from three brands, including Smiths, which the segment otherwise buys less of (−23%).
4. **Lead with range rather than price cuts** for mainstream young and midage singles/couples, who already pay 9% more a packet.
5. **Watch older families in the trial stores too.** One packet less a year across budget older families alone would cost about \$17,000 at their \$3.75 average.

## How it works

- **Cleaning** (`R/cleaning.R`): Excel serial dates become dates; the filters and checks are listed under [Data](#data).
- **Features** (`R/helpers.R`): pack size is the number before "g" in the product name. The brand is the first word, with alternative spellings merged (RRD to Red Rock Deli, WW to Woolworths, SNBTS to Sunbites and so on), so 28 first words become 20 brands. There are 20 pack sizes, from 70g to 380g.
- **Segments** (`R/analysis.R`): total sales, customers, sales and packets per customer, and price per packet (sales over packets) for each life stage and price tier.
- **Price test**: Welch two-sample t-tests of price per packet, mainstream against budget and premium combined, for young and midage singles/couples; once per transaction and once per customer (spend over packets).
- **Affinity**: the target segment's share of packets for each brand or pack size, divided by everyone else's share, with a 95% interval. Those whose ratio falls inside the top one's interval count as too close to rank.

[`notebooks/walkthrough.md`](notebooks/walkthrough.md) goes through the same steps one at a time, in the order the data was first explored, and checks its headline numbers against the script's `results_summary.json`.

## Run it

Needs R 4.3 or later.

The analysis was written and run on R 4.5; CI runs the tests on R 4.3 and the current release. A full run takes under 10 seconds and 1.2 GB of memory on an Apple M1. Re-knitting the walkthrough also needs pandoc.

| Step | Command |
|---|---|
| Get the code | `git clone https://github.com/ayazkhan-pathan/Retail-Customer-Segment-Analysis.git && cd Retail-Customer-Segment-Analysis` |
| Install packages | `Rscript -e 'install.packages(c("data.table", "readxl", "jsonlite", "ggplot2", "patchwork", "ragg", "testthat", "rmarkdown"), repos = "https://cloud.r-project.org")'` |
| Download and verify the data | `Rscript scripts/download_data.R` |
| Run the analysis | `Rscript scripts/run_analysis.R` |
| Tables only, no figures | `Rscript scripts/run_analysis.R --no-figures` |
| Re-knit the walkthrough | `Rscript -e 'rmarkdown::render("notebooks/walkthrough.Rmd")'` |
| Run the tests | `Rscript tests/testthat.R` |

`run_analysis.R` takes `--data-dir`, `--out-dir` and `--fig-dir` (defaults `data/`, `outputs/`, `docs/images/`). The tests use small made-up fixtures, so they run without the data, as they do in CI.

The figures use Helvetica Neue, which ships with macOS; elsewhere ragg substitutes another sans-serif. The committed outputs were made with data.table 1.18.6.1, readxl 1.6.0, ggplot2 4.0.4, patchwork 1.3.2 and ragg 1.5.2.

## Layout

```text
Retail-Customer-Segment-Analysis/
├── R/
│   ├── helpers.R        Excel dates, pack size, brand aliases
│   ├── cleaning.R       loading, salsa and bulk-buyer filters, calendar, customer merge
│   ├── analysis.R       segment metrics, t-tests, affinity
│   ├── theme.R          colours, fonts and number formats for the figures
│   ├── figures.R        the five figures
│   ├── pipeline.R       end-to-end run, tables and results_summary.json
│   └── cli.R            command-line options for the scripts
├── scripts/             download_data.R, run_analysis.R
├── notebooks/           walkthrough.Rmd and its rendered walkthrough.md
├── outputs/             CSV tables and results_summary.json
├── docs/images/         README figures
├── data/                README only; the data is downloaded here
├── tests/               testthat suite on made-up fixtures
├── .github/             CI on R 4.3 and the current release
└── LICENSE
```

## Data

Two files from Task 1 of Forage's Quantium Retail Strategy and Analytics job simulation: `QVI_transaction_data.xlsx` (264,836 lines from 272 stores) and `QVI_purchase_behaviour.csv` (72,637 loyalty cards with life stage and price tier). They are not redistributed here; [`data/README.md`](data/README.md) lists the source links, sizes, SHA-256 checksums and columns.

Each row of the transaction file is one product line in a basket, and the analysis calls a line a transaction: after cleaning, 246,740 lines in 245,255 baskets. The checks and filters:

| Check | Result |
|---|---|
| Salsa products | 18,094 lines from 9 products removed by the name filter (any name containing "salsa") |
| Bulk buyer | Cards with a line of 100 or more packets are removed. There are two such lines, both from card 226000, each 200 packets of `Dorito Corn Chp Supreme 380g` (\$650); the card bought nothing else. Every other line is 1 to 5 packets |
| Calendar | 364 of 365 days have transactions; the gap, 25 December 2018, is most likely a day the stores were closed, so it stays at zero rather than being imputed |
| Customers | Every transaction matches a customer record; no loyalty card is duplicated |
| Duplicates | One line appears twice in the same basket (\$6); kept |

<p align="center"><img src="docs/images/transactions-per-day.png" alt="Line chart of transactions per day from July 2018 to June 2019, steady at around 680 a day, rising to 865 on 24 December and dropping to zero on 25 December, the only day without transactions." width="100%"></p>
<p align="center"><sub><i>Transactions per day. Drawn by fig_transactions_per_day() in R/figures.R.</i></sub></p>

## Limitations

- The salsa filter, kept as the simulation's template sets it, also removes two salsa-flavoured chips, Red Rock Deli SR Salsa & Mozzarella and Smiths Crinkle Cut Tomato Salsa (2,928 lines), so these chips are missing from every figure.
- The per-transaction t-test treats transactions as independent, but one customer can make many. The per-customer test avoids that and agrees. With tens of thousands of observations even a small gap would be significant, so the size of the gap (33 cents a packet) is the useful number. Neither test says why the gap exists.
- Affinity measures what a segment buys, not what a promotion would change, and brand and pack size overlap. Its intervals treat packets as independent; with repeat buyers the true intervals are wider, so the leading brands are even harder to rank.
- There is no trial-store evaluation, so none of the recommendations has been tested in store.

## Licence

The code is under the MIT licence; see [LICENSE](LICENSE). It does not cover the data, which is © Quantium and Forage, or the code adapted from the simulation's Task 1 template (the word split, salsa filter and affinity-table chunks in `notebooks/walkthrough.Rmd` and its rendered copy, `notebooks/walkthrough.md`).
