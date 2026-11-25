# Data

The two input files belong to Quantium and Forage and are not redistributed
here. `Rscript scripts/download_data.R` fetches them from Forage's CDN into
this folder and checks their SHA-256 checksums; git ignores everything here
except this file.

| File | Source | Rows | Size | SHA-256 |
|---|---|---|---|---|
| `QVI_transaction_data.xlsx` | [Forage CDN](https://cdn.theforage.com/vinternships/companyassets/32A6DqtsbF7LbKdcq/QVI_transaction_data.xlsx) | 264,836 transaction lines | 11,979,155 bytes | `8542b10cb507a7c355f167f94f9d4a15dd516c5c2e87761c4fb490a557b01b5f` |
| `QVI_purchase_behaviour.csv` | [Forage CDN](https://cdn.theforage.com/vinternships/companyassets/32A6DqtsbF7LbKdcq/QVI_purchase_behaviour.csv) | 72,637 customers | 2,452,463 bytes | `55a73ebd5e4c08da7607184143efe9990cc1db00bbde5c260cbaab88a7ea4e44` |

Checksums were recorded when the files were downloaded for this analysis. If
Forage replaces a file, the download script says so, and the numbers in the
README may no longer match.

## Columns

**Transactions** (one sheet, one row per product line in a basket):

| Column | Meaning |
|---|---|
| `DATE` | Excel serial day number (days since 30 December 1899); 1 July 2018 to 30 June 2019 |
| `STORE_NBR` | store, 272 in total |
| `LYLTY_CARD_NBR` | loyalty card, which links to the customer file |
| `TXN_ID` | transaction (basket) identifier |
| `PROD_NBR`, `PROD_NAME` | product number and name; the name holds the brand and pack size |
| `PROD_QTY` | packets bought on this line |
| `TOT_SALES` | sale value in dollars |

**Customers** (one row per loyalty card):

| Column | Meaning |
|---|---|
| `LYLTY_CARD_NBR` | loyalty card |
| `LIFESTAGE` | one of seven life stages, from young singles/couples to retirees |
| `PREMIUM_CUSTOMER` | price tier: Budget, Mainstream or Premium |

`scripts/run_analysis.R` also reads a CSV export of the transaction sheet
(`QVI_transaction_data.csv`) if the workbook is not present.
