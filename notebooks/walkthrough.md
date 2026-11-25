Customer segment analysis: walkthrough
================

This notebook works through Task 1 of Forage’s Quantium job simulation:
checking and cleaning the chip transactions, then finding out which
customers buy chips and what they buy. It follows the outline of the
Task 1 template that comes with the simulation; the word split, the
salsa filter and the brand and pack-size affinity tables are adapted
from its code. `scripts/run_analysis.R` runs the same analysis from the
command line and writes the tables in `outputs/`; this is the
step-by-step version.

## Libraries

First we will load the libraries. The helper functions for this
repository live in `R/`, so we load those too.

``` r
library(data.table)
library(ggplot2)
library(readxl)

for (f in c("helpers.R", "cleaning.R", "analysis.R", "theme.R", "figures.R")) {
  source(file.path("R", f))
}
```

Now we will move on to loading the data. Forage provides the
transactions as an Excel workbook and the customers as a CSV file;
`scripts/download_data.R` puts both in `data/`.

``` r
filePath <- "data/"
transactionData <- as.data.table(read_excel(paste0(filePath, "QVI_transaction_data.xlsx")))
customerData <- fread(paste0(filePath, "QVI_purchase_behaviour.csv"))
```

## Data exploration

``` r
head(transactionData)
```

    #>     DATE STORE_NBR LYLTY_CARD_NBR TXN_ID PROD_NBR
    #>    <num>     <num>          <num>  <num>    <num>
    #> 1: 43390         1           1000      1        5
    #> 2: 43599         1           1307    348       66
    #> 3: 43605         1           1343    383       61
    #> 4: 43329         2           2373    974       69
    #> 5: 43330         2           2426   1038      108
    #> 6: 43604         4           4074   2982       57
    #>                                   PROD_NAME PROD_QTY TOT_SALES
    #>                                      <char>    <num>     <num>
    #> 1:   Natural Chip        Compny SeaSalt175g        2       6.0
    #> 2:                 CCs Nacho Cheese    175g        3       6.3
    #> 3:   Smiths Crinkle Cut  Chips Chicken 170g        2       2.9
    #> 4:   Smiths Chip Thinly  S/Cream&Onion 175g        5      15.0
    #> 5: Kettle Tortilla ChpsHny&Jlpno Chili 150g        3      13.8
    #> 6: Old El Paso Salsa   Dip Tomato Mild 300g        1       5.1

``` r
head(customerData)
```

    #>    LYLTY_CARD_NBR              LIFESTAGE PREMIUM_CUSTOMER
    #>             <int>                 <char>           <char>
    #> 1:           1000  YOUNG SINGLES/COUPLES          Premium
    #> 2:           1002  YOUNG SINGLES/COUPLES       Mainstream
    #> 3:           1003         YOUNG FAMILIES           Budget
    #> 4:           1004  OLDER SINGLES/COUPLES       Mainstream
    #> 5:           1005 MIDAGE SINGLES/COUPLES       Mainstream
    #> 6:           1007  YOUNG SINGLES/COUPLES           Budget

``` r
str(transactionData)
```

    #> Classes 'data.table' and 'data.frame':   264836 obs. of  8 variables:
    #>  $ DATE          : num  43390 43599 43605 43329 43330 ...
    #>  $ STORE_NBR     : num  1 1 1 2 2 4 4 4 5 7 ...
    #>  $ LYLTY_CARD_NBR: num  1000 1307 1343 2373 2426 ...
    #>  $ TXN_ID        : num  1 348 383 974 1038 ...
    #>  $ PROD_NBR      : num  5 66 61 69 108 57 16 24 42 52 ...
    #>  $ PROD_NAME     : chr  "Natural Chip        Compny SeaSalt175g" "CCs Nacho Cheese    175g" "Smiths Crinkle Cut  Chips Chicken 170g" "Smiths Chip Thinly  S/Cream&Onion 175g" ...
    #>  $ PROD_QTY      : num  2 3 2 5 3 1 1 1 1 2 ...
    #>  $ TOT_SALES     : num  6 6.3 2.9 15 13.8 5.1 5.7 3.6 3.9 7.2 ...
    #>  - attr(*, ".internal.selfref")=<externalptr>

``` r
str(customerData)
```

    #> Classes 'data.table' and 'data.frame':   72637 obs. of  3 variables:
    #>  $ LYLTY_CARD_NBR  : int  1000 1002 1003 1004 1005 1007 1009 1010 1011 1012 ...
    #>  $ LIFESTAGE       : chr  "YOUNG SINGLES/COUPLES" "YOUNG SINGLES/COUPLES" "YOUNG FAMILIES" "OLDER SINGLES/COUPLES" ...
    #>  $ PREMIUM_CUSTOMER: chr  "Premium" "Mainstream" "Budget" "Mainstream" ...
    #>  - attr(*, ".internal.selfref")=<externalptr>

We have 264,836 transactions and 72,637 customers. We can see that the
date is a number instead of a date. Excel counts days from 30 December
1899, so let’s fix it.

``` r
transactionData$DATE <- as.Date(transactionData$DATE, origin = "1899-12-30")
str(transactionData$DATE)
```

    #>  Date[1:264836], format: "2018-10-17" "2019-05-14" "2019-05-20" "2018-08-17" "2018-08-18" ...

Now, let’s look at how many products we have.

``` r
unique(transactionData$PROD_NAME)
```

    #>   [1] "Natural Chip        Compny SeaSalt175g"  
    #>   [2] "CCs Nacho Cheese    175g"                
    #>   [3] "Smiths Crinkle Cut  Chips Chicken 170g"  
    #>   [4] "Smiths Chip Thinly  S/Cream&Onion 175g"  
    #>   [5] "Kettle Tortilla ChpsHny&Jlpno Chili 150g"
    #>   [6] "Old El Paso Salsa   Dip Tomato Mild 300g"
    #>   [7] "Smiths Crinkle Chips Salt & Vinegar 330g"
    #>   [8] "Grain Waves         Sweet Chilli 210g"   
    #>   [9] "Doritos Corn Chip Mexican Jalapeno 150g" 
    #>  [10] "Grain Waves Sour    Cream&Chives 210G"   
    #>  [11] "Kettle Sensations   Siracha Lime 150g"   
    #>  [12] "Twisties Cheese     270g"                
    #>  [13] "WW Crinkle Cut      Chicken 175g"        
    #>  [14] "Thins Chips Light&  Tangy 175g"          
    #>  [15] "CCs Original 175g"                       
    #>  [16] "Burger Rings 220g"                       
    #>  [17] "NCC Sour Cream &    Garden Chives 175g"  
    #>  [18] "Doritos Corn Chip Southern Chicken 150g" 
    #>  [19] "Cheezels Cheese Box 125g"                
    #>  [20] "Smiths Crinkle      Original 330g"       
    #>  [21] "Infzns Crn Crnchers Tangy Gcamole 110g"  
    #>  [22] "Kettle Sea Salt     And Vinegar 175g"    
    #>  [23] "Smiths Chip Thinly  Cut Original 175g"   
    #>  [24] "Kettle Original 175g"                    
    #>  [25] "Red Rock Deli Thai  Chilli&Lime 150g"    
    #>  [26] "Pringles Sthrn FriedChicken 134g"        
    #>  [27] "Pringles Sweet&Spcy BBQ 134g"            
    #>  [28] "Red Rock Deli SR    Salsa & Mzzrlla 150g"
    #>  [29] "Thins Chips         Originl saltd 175g"  
    #>  [30] "Red Rock Deli Sp    Salt & Truffle 150G" 
    #>  [31] "Smiths Thinly       Swt Chli&S/Cream175G"
    #>  [32] "Kettle Chilli 175g"                      
    #>  [33] "Doritos Mexicana    170g"                
    #>  [34] "Smiths Crinkle Cut  French OnionDip 150g"
    #>  [35] "Natural ChipCo      Hony Soy Chckn175g"  
    #>  [36] "Dorito Corn Chp     Supreme 380g"        
    #>  [37] "Twisties Chicken270g"                    
    #>  [38] "Smiths Thinly Cut   Roast Chicken 175g"  
    #>  [39] "Smiths Crinkle Cut  Tomato Salsa 150g"   
    #>  [40] "Kettle Mozzarella   Basil & Pesto 175g"  
    #>  [41] "Infuzions Thai SweetChili PotatoMix 110g"
    #>  [42] "Kettle Sensations   Camembert & Fig 150g"
    #>  [43] "Smith Crinkle Cut   Mac N Cheese 150g"   
    #>  [44] "Kettle Honey Soy    Chicken 175g"        
    #>  [45] "Thins Chips Seasonedchicken 175g"        
    #>  [46] "Smiths Crinkle Cut  Salt & Vinegar 170g" 
    #>  [47] "Infuzions BBQ Rib   Prawn Crackers 110g" 
    #>  [48] "GrnWves Plus Btroot & Chilli Jam 180g"   
    #>  [49] "Tyrrells Crisps     Lightly Salted 165g" 
    #>  [50] "Kettle Sweet Chilli And Sour Cream 175g" 
    #>  [51] "Doritos Salsa       Medium 300g"         
    #>  [52] "Kettle 135g Swt Pot Sea Salt"            
    #>  [53] "Pringles SourCream  Onion 134g"          
    #>  [54] "Doritos Corn Chips  Original 170g"       
    #>  [55] "Twisties Cheese     Burger 250g"         
    #>  [56] "Old El Paso Salsa   Dip Chnky Tom Ht300g"
    #>  [57] "Cobs Popd Swt/Chlli &Sr/Cream Chips 110g"
    #>  [58] "Woolworths Mild     Salsa 300g"          
    #>  [59] "Natural Chip Co     Tmato Hrb&Spce 175g" 
    #>  [60] "Smiths Crinkle Cut  Chips Original 170g" 
    #>  [61] "Cobs Popd Sea Salt  Chips 110g"          
    #>  [62] "Smiths Crinkle Cut  Chips Chs&Onion170g" 
    #>  [63] "French Fries Potato Chips 175g"          
    #>  [64] "Old El Paso Salsa   Dip Tomato Med 300g" 
    #>  [65] "Doritos Corn Chips  Cheese Supreme 170g" 
    #>  [66] "Pringles Original   Crisps 134g"         
    #>  [67] "RRD Chilli&         Coconut 150g"        
    #>  [68] "WW Original Corn    Chips 200g"          
    #>  [69] "Thins Potato Chips  Hot & Spicy 175g"    
    #>  [70] "Cobs Popd Sour Crm  &Chives Chips 110g"  
    #>  [71] "Smiths Crnkle Chip  Orgnl Big Bag 380g"  
    #>  [72] "Doritos Corn Chips  Nacho Cheese 170g"   
    #>  [73] "Kettle Sensations   BBQ&Maple 150g"      
    #>  [74] "WW D/Style Chip     Sea Salt 200g"       
    #>  [75] "Pringles Chicken    Salt Crips 134g"     
    #>  [76] "WW Original Stacked Chips 160g"          
    #>  [77] "Smiths Chip Thinly  CutSalt/Vinegr175g"  
    #>  [78] "Cheezels Cheese 330g"                    
    #>  [79] "Tostitos Lightly    Salted 175g"         
    #>  [80] "Thins Chips Salt &  Vinegar 175g"        
    #>  [81] "Smiths Crinkle Cut  Chips Barbecue 170g" 
    #>  [82] "Cheetos Puffs 165g"                      
    #>  [83] "RRD Sweet Chilli &  Sour Cream 165g"     
    #>  [84] "WW Crinkle Cut      Original 175g"       
    #>  [85] "Tostitos Splash Of  Lime 175g"           
    #>  [86] "Woolworths Medium   Salsa 300g"          
    #>  [87] "Kettle Tortilla ChpsBtroot&Ricotta 150g" 
    #>  [88] "CCs Tasty Cheese    175g"                
    #>  [89] "Woolworths Cheese   Rings 190g"          
    #>  [90] "Tostitos Smoked     Chipotle 175g"       
    #>  [91] "Pringles Barbeque   134g"                
    #>  [92] "WW Supreme Cheese   Corn Chips 200g"     
    #>  [93] "Pringles Mystery    Flavour 134g"        
    #>  [94] "Tyrrells Crisps     Ched & Chives 165g"  
    #>  [95] "Snbts Whlgrn Crisps Cheddr&Mstrd 90g"    
    #>  [96] "Cheetos Chs & Bacon Balls 190g"          
    #>  [97] "Pringles Slt Vingar 134g"                
    #>  [98] "Infuzions SourCream&Herbs Veg Strws 110g"
    #>  [99] "Kettle Tortilla ChpsFeta&Garlic 150g"    
    #> [100] "Infuzions Mango     Chutny Papadums 70g" 
    #> [101] "RRD Steak &         Chimuchurri 150g"    
    #> [102] "RRD Honey Soy       Chicken 165g"        
    #> [103] "Sunbites Whlegrn    Crisps Frch/Onin 90g"
    #> [104] "RRD Salt & Vinegar  165g"                
    #> [105] "Doritos Cheese      Supreme 330g"        
    #> [106] "Smiths Crinkle Cut  Snag&Sauce 150g"     
    #> [107] "WW Sour Cream &OnionStacked Chips 160g"  
    #> [108] "RRD Lime & Pepper   165g"                
    #> [109] "Natural ChipCo Sea  Salt & Vinegr 175g"  
    #> [110] "Red Rock Deli Chikn&Garlic Aioli 150g"   
    #> [111] "RRD SR Slow Rst     Pork Belly 150g"     
    #> [112] "RRD Pc Sea Salt     165g"                
    #> [113] "Smith Crinkle Cut   Bolognese 150g"      
    #> [114] "Doritos Salsa Mild  300g"

There seem to be a lot of products, so let’s find out whether any of
them are not chips. We split the names into words.

``` r
productWords <- data.table(unlist(strsplit(unique(transactionData[, PROD_NAME]), "\\s+")))
setnames(productWords, "words")
```

Now that we have the words, we can remove the non-alphabetical
characters and count how often each word appears.

``` r
productWords[, words := gsub("[^A-Za-z]", "", words)]
productWords <- productWords[words != ""]

# Count the frequency of each word
wordCount <- productWords[, .N, by = words]
setnames(wordCount, c("words", "frequency"))

# Sort by frequency in descending order
setorder(wordCount, -frequency)
head(wordCount, 15)
```

    #>        words frequency
    #>       <char>     <int>
    #>  1:        g       105
    #>  2:    Chips        21
    #>  3:   Smiths        16
    #>  4:  Crinkle        14
    #>  5:      Cut        14
    #>  6:   Kettle        13
    #>  7:   Cheese        12
    #>  8:     Salt        12
    #>  9: Original        10
    #> 10:     Chip         9
    #> 11:    Salsa         9
    #> 12:  Doritos         9
    #> 13:     Corn         8
    #> 14: Pringles         8
    #> 15:      RRD         8

We can see that there are salsa products in the data set. Before we
remove them, let’s look at exactly which products the filter catches.

``` r
transactionData[grepl("salsa", tolower(PROD_NAME)), .N, by = PROD_NAME][order(-N)]
```

    #>                                   PROD_NAME     N
    #>                                      <char> <int>
    #> 1: Old El Paso Salsa   Dip Chnky Tom Ht300g  3125
    #> 2:  Old El Paso Salsa   Dip Tomato Med 300g  3114
    #> 3: Old El Paso Salsa   Dip Tomato Mild 300g  3085
    #> 4:           Woolworths Mild     Salsa 300g  1491
    #> 5:                 Doritos Salsa Mild  300g  1472
    #> 6:    Smiths Crinkle Cut  Tomato Salsa 150g  1470
    #> 7: Red Rock Deli SR    Salsa & Mzzrlla 150g  1458
    #> 8:          Doritos Salsa       Medium 300g  1449
    #> 9:           Woolworths Medium   Salsa 300g  1430

Seven of these nine are dips or jars of salsa. Two, the Red Rock Deli
Salsa & Mozzarella and the Smiths Tomato Salsa, are salsa-flavoured
chips, so the filter removes a few real chip sales as well. We keep the
filter as the template sets it and note this as a limitation.

``` r
transactionData[, SALSA := grepl("salsa", tolower(PROD_NAME))]
transactionData <- transactionData[SALSA == FALSE, ][, SALSA := NULL]
nrow(transactionData)
```

    #> [1] 246742

Now, let’s check the summary of the data.

``` r
summary(transactionData)
```

    #>       DATE              STORE_NBR     LYLTY_CARD_NBR        TXN_ID       
    #>  Min.   :2018-07-01   Min.   :  1.0   Min.   :   1000   Min.   :      1  
    #>  1st Qu.:2018-09-30   1st Qu.: 70.0   1st Qu.:  70015   1st Qu.:  67569  
    #>  Median :2018-12-30   Median :130.0   Median : 130367   Median : 135183  
    #>  Mean   :2018-12-30   Mean   :135.1   Mean   : 135531   Mean   : 135131  
    #>  3rd Qu.:2019-03-31   3rd Qu.:203.0   3rd Qu.: 203084   3rd Qu.: 202654  
    #>  Max.   :2019-06-30   Max.   :272.0   Max.   :2373711   Max.   :2415841  
    #>     PROD_NBR       PROD_NAME            PROD_QTY         TOT_SALES      
    #>  Min.   :  1.00   Length:246742      Min.   :  1.000   Min.   :  1.700  
    #>  1st Qu.: 26.00   Class :character   1st Qu.:  2.000   1st Qu.:  5.800  
    #>  Median : 53.00   Mode  :character   Median :  2.000   Median :  7.400  
    #>  Mean   : 56.35                      Mean   :  1.908   Mean   :  7.321  
    #>  3rd Qu.: 87.00                      3rd Qu.:  2.000   3rd Qu.:  8.800  
    #>  Max.   :114.00                      Max.   :200.000   Max.   :650.000

There are no missing values in the data set, but we do seem to have an
outlier. One product was bought in a quantity of 200 in a single
transaction, so let’s have a look at that.

``` r
transactionData[PROD_QTY == 200]
```

    #>          DATE STORE_NBR LYLTY_CARD_NBR TXN_ID PROD_NBR
    #>        <Date>     <num>          <num>  <num>    <num>
    #> 1: 2018-08-19       226         226000 226201        4
    #> 2: 2019-05-20       226         226000 226210        4
    #>                           PROD_NAME PROD_QTY TOT_SALES
    #>                              <char>    <num>     <num>
    #> 1: Dorito Corn Chp     Supreme 380g      200       650
    #> 2: Dorito Corn Chp     Supreme 380g      200       650

We can see that this happened twice and the same customer bought it both
times. Let’s see what else this customer bought.

``` r
transactionData[LYLTY_CARD_NBR == 226000]
```

    #>          DATE STORE_NBR LYLTY_CARD_NBR TXN_ID PROD_NBR
    #>        <Date>     <num>          <num>  <num>    <num>
    #> 1: 2018-08-19       226         226000 226201        4
    #> 2: 2019-05-20       226         226000 226210        4
    #>                           PROD_NAME PROD_QTY TOT_SALES
    #>                              <char>    <num>     <num>
    #> 1: Dorito Corn Chp     Supreme 380g      200       650
    #> 2: Dorito Corn Chp     Supreme 380g      200       650

This customer has only these two transactions over the whole year, so it
is most likely a commercial buyer rather than a household. We should
exclude it from the rest of the analysis.

``` r
# first filter out the customer
transactionData <- transactionData[LYLTY_CARD_NBR != 226000]

# let's summarise the data again
summary(transactionData)
```

    #>       DATE              STORE_NBR     LYLTY_CARD_NBR        TXN_ID       
    #>  Min.   :2018-07-01   Min.   :  1.0   Min.   :   1000   Min.   :      1  
    #>  1st Qu.:2018-09-30   1st Qu.: 70.0   1st Qu.:  70015   1st Qu.:  67569  
    #>  Median :2018-12-30   Median :130.0   Median : 130367   Median : 135182  
    #>  Mean   :2018-12-30   Mean   :135.1   Mean   : 135530   Mean   : 135130  
    #>  3rd Qu.:2019-03-31   3rd Qu.:203.0   3rd Qu.: 203083   3rd Qu.: 202652  
    #>  Max.   :2019-06-30   Max.   :272.0   Max.   :2373711   Max.   :2415841  
    #>     PROD_NBR       PROD_NAME            PROD_QTY       TOT_SALES     
    #>  Min.   :  1.00   Length:246740      Min.   :1.000   Min.   : 1.700  
    #>  1st Qu.: 26.00   Class :character   1st Qu.:2.000   1st Qu.: 5.800  
    #>  Median : 53.00   Mode  :character   Median :2.000   Median : 7.400  
    #>  Mean   : 56.35                      Mean   :1.906   Mean   : 7.316  
    #>  3rd Qu.: 87.00                      3rd Qu.:2.000   3rd Qu.: 8.800  
    #>  Max.   :114.00                      Max.   :5.000   Max.   :29.500

Now, let’s check whether we have transactions for every day, to find out
whether or not any data is missing.

``` r
length(unique(transactionData[, DATE]))
```

    #> [1] 364

We only have 364 dates. The data runs from 1 July 2018 to 30 June 2019,
which is 365 days, so exactly one day is missing. Let’s build the full
calendar, join the daily counts to it and find the gap.

``` r
allDates <- data.table(DATE = seq(as.Date("2018-07-01"), as.Date("2019-06-30"), by = "day"))
transactionsByDay <- transactionData[, .N, by = DATE][allDates, on = "DATE"]
transactionsByDay[is.na(N), N := 0L]
transactionsByDay[N == 0]
```

    #>          DATE     N
    #>        <Date> <int>
    #> 1: 2018-12-25     0

The missing day is Christmas Day, 25 December 2018. Let’s plot the
transactions over the year.

``` r
fig_transactions_per_day(daily_transactions(transactionData))
```

<img src="walkthrough_files/figure-gfm/transactions-per-day-1.png" alt="Line chart of transactions per day from July 2018 to June 2019, steady at around 680 a day, rising to 865 on 24 December and dropping to zero on 25 December, the only day without transactions." width="100%" style="display: block; margin: auto;" />

The gap stands out against an otherwise steady year. Let’s zoom in on
December.

``` r
december <- transactionsByDay[DATE >= as.Date("2018-12-01") & DATE <= as.Date("2018-12-31")]
ggplot(december, aes(DATE, N)) +
  geom_col(fill = PAL$context, width = 0.75) +
  geom_point(data = december[N == 0], colour = PAL$accent, size = 3) +
  annotate("text", x = as.Date("2018-12-25"), y = 90, label = "None on\n25 Dec",
           size = pt(10), lineheight = 0.95, colour = PAL$ink, family = FONT_FAMILY) +
  scale_x_date(date_breaks = "1 week", labels = function(x) day_month(x, year = FALSE, short = TRUE)) +
  labs(x = NULL, y = NULL, title = "Transactions climb before Christmas and stop on Christmas Day") +
  theme_report()
```

<img src="walkthrough_files/figure-gfm/december-1.png" alt="Bar chart of daily transactions in December 2018: about 620 to 700 a day until mid-month, climbing to 865 on 24 December, none on 25 December, and back to about 650 to 700 afterwards." width="100%" style="display: block; margin: auto;" />

Transactions build up in the week before Christmas, peak on 24 December,
and stop on Christmas Day itself, most likely because the shops were
closed. So we treat it as a closed day rather than missing data.

Now that the data has no outliers left, we can create other features
such as pack size and brand. The pack size is the number before the “g”
in the product name.

``` r
transactionData[, PACK_SIZE := pack_size(PROD_NAME)]
transactionData[, .N, by = PACK_SIZE][order(PACK_SIZE)]
```

    #>     PACK_SIZE     N
    #>         <int> <int>
    #>  1:        70  1507
    #>  2:        90  3008
    #>  3:       110 22387
    #>  4:       125  1454
    #>  5:       134 25102
    #>  6:       135  3257
    #>  7:       150 40203
    #>  8:       160  2970
    #>  9:       165 15297
    #> 10:       170 19983
    #> 11:       175 66390
    #> 12:       180  1468
    #> 13:       190  2995
    #> 14:       200  4473
    #> 15:       210  6272
    #> 16:       220  1564
    #> 17:       250  3169
    #> 18:       270  6285
    #> 19:       330 12540
    #> 20:       380  6416
    #>     PACK_SIZE     N
    #>         <int> <int>

Pack sizes run from 70g to 380g, a plausible range. Let’s plot how many
transactions we have for each pack size.

``` r
ggplot(transactionData[, .N, by = PACK_SIZE], aes(factor(PACK_SIZE), N, fill = PACK_SIZE == 175)) +
  geom_col(width = 0.75) +
  scale_fill_manual(values = c(`TRUE` = PAL$accent, `FALSE` = PAL$context), guide = "none") +
  scale_y_continuous(labels = comma) +
  labs(x = "Pack size (g)", y = NULL, title = "175g is by far the most common pack size",
       subtitle = "Transactions per pack size, July 2018 to June 2019") +
  theme_report() +
  theme(panel.grid.major.x = element_blank())
```

<img src="walkthrough_files/figure-gfm/pack-size-plot-1.png" alt="Bar chart of transactions by pack size from 70g to 380g. 175g is by far the most common at 66,390, followed by 150g (40,203) and 134g (25,102); 70g, 125g and 180g are the rarest at about 1,500 each." width="100%" style="display: block; margin: auto;" />

For the brand, the first word of the product name is a good start.

``` r
transactionData[, FIRST_WORD := toupper(tstrsplit(PROD_NAME, " ")[[1]])]
transactionData[, .N, by = FIRST_WORD][order(FIRST_WORD)]
```

    #>     FIRST_WORD     N
    #>         <char> <int>
    #>  1:     BURGER  1564
    #>  2:        CCS  4551
    #>  3:    CHEETOS  2927
    #>  4:   CHEEZELS  4603
    #>  5:       COBS  9693
    #>  6:     DORITO  3183
    #>  7:    DORITOS 22041
    #>  8:     FRENCH  1418
    #>  9:      GRAIN  6272
    #> 10:    GRNWVES  1468
    #> 11:  INFUZIONS 11057
    #> 12:     INFZNS  3144
    #> 13:     KETTLE 41288
    #> 14:    NATURAL  6050
    #> 15:        NCC  1419
    #> 16:   PRINGLES 25102
    #> 17:        RED  4427
    #> 18:        RRD 11894
    #> 19:      SMITH  2963
    #> 20:     SMITHS 27390
    #> 21:      SNBTS  1576
    #> 22:   SUNBITES  1432
    #> 23:      THINS 14075
    #> 24:   TOSTITOS  9471
    #> 25:   TWISTIES  9454
    #> 26:   TYRRELLS  6442
    #> 27: WOOLWORTHS  1516
    #> 28:         WW 10320
    #>     FIRST_WORD     N
    #>         <char> <int>

Several brands appear under two spellings: RED and RRD for Red Rock
Deli, SNBTS for Sunbites, INFZNS for Infuzions, WW for Woolworths, NCC
for Natural Chip Co, SMITH for Smiths, DORITO for Doritos, and GRAIN and
GRNWVES for Grain Waves. `brand_name()` in `R/helpers.R` merges them.

``` r
transactionData[, BRAND := brand_name(PROD_NAME)][, FIRST_WORD := NULL]
transactionData[, .N, by = BRAND][order(-N)]
```

    #>               BRAND     N
    #>              <char> <int>
    #>  1:          Kettle 41288
    #>  2:          Smiths 30353
    #>  3:         Doritos 25224
    #>  4:        Pringles 25102
    #>  5:   Red Rock Deli 16321
    #>  6:       Infuzions 14201
    #>  7:           Thins 14075
    #>  8:      Woolworths 11836
    #>  9:            Cobs  9693
    #> 10:        Tostitos  9471
    #> 11:        Twisties  9454
    #> 12:     Grain Waves  7740
    #> 13: Natural Chip Co  7469
    #> 14:        Tyrrells  6442
    #> 15:        Cheezels  4603
    #> 16:             CCs  4551
    #> 17:        Sunbites  3008
    #> 18:         Cheetos  2927
    #> 19:    Burger Rings  1564
    #> 20:    French Fries  1418
    #>               BRAND     N
    #>              <char> <int>

That leaves 20 brands, and the results look reasonable.

## Customer data

Now let’s look at the customers.

``` r
customerData[, .N, by = LIFESTAGE][order(-N)]
```

    #>                 LIFESTAGE     N
    #>                    <char> <int>
    #> 1:               RETIREES 14805
    #> 2:  OLDER SINGLES/COUPLES 14609
    #> 3:  YOUNG SINGLES/COUPLES 14441
    #> 4:         OLDER FAMILIES  9780
    #> 5:         YOUNG FAMILIES  9178
    #> 6: MIDAGE SINGLES/COUPLES  7275
    #> 7:           NEW FAMILIES  2549

``` r
customerData[, .N, by = PREMIUM_CUSTOMER][order(-N)]
```

    #>    PREMIUM_CUSTOMER     N
    #>              <char> <int>
    #> 1:       Mainstream 29245
    #> 2:           Budget 24470
    #> 3:          Premium 18922

There are seven life stages and three price tiers, so 21 segments. Let’s
merge the customers into the transactions and check that every
transaction found its customer.

``` r
data <- merge(transactionData, customerData, all.x = TRUE)
data[is.na(LIFESTAGE) | is.na(PREMIUM_CUSTOMER), .N]
```

    #> [1] 0

Great, every transaction has a customer. While we are here, let’s also
check for exact duplicates.

``` r
data[duplicated(data) | duplicated(data, fromLast = TRUE)]
```

    #> Key: <LYLTY_CARD_NBR>
    #>    LYLTY_CARD_NBR       DATE STORE_NBR TXN_ID PROD_NBR
    #>             <int>     <Date>     <num>  <num>    <num>
    #> 1:         107024 2018-10-01       107 108462       45
    #> 2:         107024 2018-10-01       107 108462       45
    #>                                 PROD_NAME PROD_QTY TOT_SALES PACK_SIZE  BRAND
    #>                                    <char>    <num>     <num>     <int> <char>
    #> 1: Smiths Thinly Cut   Roast Chicken 175g        2         6       175 Smiths
    #> 2: Smiths Thinly Cut   Roast Chicken 175g        2         6       175 Smiths
    #>                LIFESTAGE PREMIUM_CUSTOMER
    #>                   <char>           <char>
    #> 1: OLDER SINGLES/COUPLES          Premium
    #> 2: OLDER SINGLES/COUPLES          Premium

There is one: the same line appears twice in one basket. It is a single
\$6 sale out of \$1.8 million, so we keep it as it is.

## Customer segments

Now we can define some metrics for each segment: total sales, the number
of customers, packets per customer and the average price per packet.

``` r
segments <- segment_summary(data)
knitr::kable(
  segments[, .(
    Segment = segment_name(LIFESTAGE, PREMIUM_CUSTOMER),
    Sales = dollars(sales),
    Share = pct(share),
    Customers = comma(customers),
    `Packets per customer` = comma(packets_per_customer, 1),
    `Price per packet` = dollars(price_per_packet, 2)
  )],
  align = "lrrrrr"
)
```

| Segment | Sales | Share | Customers | Packets per customer | Price per packet |
|:---|---:|---:|---:|---:|---:|
| Budget older families | \$156,864 | 8.7% | 4,611 | 9.1 | \$3.75 |
| Mainstream young singles/couples | \$147,582 | 8.2% | 7,917 | 4.6 | \$4.07 |
| Mainstream retirees | \$145,169 | 8.0% | 6,358 | 5.9 | \$3.85 |
| Budget young families | \$129,718 | 7.2% | 3,953 | 8.7 | \$3.76 |
| Budget older singles/couples | \$127,834 | 7.1% | 4,849 | 6.8 | \$3.89 |
| Mainstream older singles/couples | \$124,648 | 6.9% | 4,858 | 6.7 | \$3.82 |
| Premium older singles/couples | \$123,538 | 6.8% | 4,682 | 6.8 | \$3.90 |
| Budget retirees | \$105,916 | 5.9% | 4,385 | 6.1 | \$3.93 |
| Mainstream older families | \$96,414 | 5.3% | 2,788 | 9.3 | \$3.74 |
| Premium retirees | \$91,297 | 5.1% | 3,812 | 6.1 | \$3.92 |
| Mainstream young families | \$86,338 | 4.8% | 2,685 | 8.6 | \$3.72 |
| Mainstream midage singles/couples | \$84,734 | 4.7% | 3,298 | 6.4 | \$3.99 |
| Premium young families | \$78,572 | 4.4% | 2,398 | 8.7 | \$3.76 |
| Premium older families | \$75,243 | 4.2% | 2,231 | 9.1 | \$3.72 |
| Budget young singles/couples | \$57,122 | 3.2% | 3,647 | 4.3 | \$3.69 |
| Premium midage singles/couples | \$54,444 | 3.0% | 2,369 | 6.1 | \$3.78 |
| Premium young singles/couples | \$39,052 | 2.2% | 2,480 | 4.3 | \$3.69 |
| Budget midage singles/couples | \$33,346 | 1.8% | 1,474 | 6.0 | \$3.75 |
| Budget new families | \$20,607 | 1.1% | 1,087 | 4.8 | \$3.93 |
| Mainstream new families | \$15,980 | 0.9% | 830 | 4.9 | \$3.94 |
| Premium new families | \$10,761 | 0.6% | 575 | 4.8 | \$3.89 |

Three segments lead on sales: budget older families, mainstream young
singles/couples and mainstream retirees. Together they bring in almost a
quarter of all chip sales.

``` r
fig_sales_by_segment(segments, "July 2018 to June 2019", nrow(data), uniqueN(data$LYLTY_CARD_NBR))
```

<img src="walkthrough_files/figure-gfm/sales-by-segment-1.png" alt="Highlight table of chip sales by seven life stages and three price tiers. Three cells stand out: budget older families $157k (8.7% of sales), mainstream young singles/couples $148k (8.2%) and mainstream retirees $145k (8.0%), together 24.9% of $1.81m. The smallest segments are the three new-family tiers at $11k to $21k." width="100%" style="display: block; margin: auto;" />

They get there in different ways. Mainstream young singles/couples and
mainstream retirees are the two biggest segments by number of customers,
while older families of every tier buy the most packets per customer,
about nine a year.

``` r
fig_two_routes(segments, "July 2018 to June 2019")
```

<img src="walkthrough_files/figure-gfm/two-routes-1.png" alt="Scatter of customers against packets per customer for the 21 segments. Budget older families sit high (4,611 customers, 9.1 packets each) beside the other older- and young-family segments; mainstream young singles/couples sit far right (7,917 customers, 4.6 packets each) and mainstream retirees between (6,358 customers, 5.9 packets each). Budget and premium young singles/couples sit low, at about 4.3 packets each." width="100%" style="display: block; margin: auto;" />

Mainstream young and midage singles/couples also pay more per packet
than the budget and premium shoppers in the same life stages. Let’s
check whether that difference is real with a Welch t-test, first on
every transaction.

``` r
priceData <- data[LIFESTAGE %in% c("YOUNG SINGLES/COUPLES", "MIDAGE SINGLES/COUPLES")]
priceData[, price := TOT_SALES / PROD_QTY]
t.test(priceData[PREMIUM_CUSTOMER == "Mainstream", price],
       priceData[PREMIUM_CUSTOMER != "Mainstream", price])
```

    #> 
    #>  Welch Two Sample t-test
    #> 
    #> data:  priceData[PREMIUM_CUSTOMER == "Mainstream", price] and priceData[PREMIUM_CUSTOMER != "Mainstream", price]
    #> t = 37.624, df = 54791, p-value < 2.2e-16
    #> alternative hypothesis: true difference in means is not equal to 0
    #> 95 percent confidence interval:
    #>  0.3159319 0.3506572
    #> sample estimates:
    #> mean of x mean of y 
    #>  4.039786  3.706491

Transactions from the same customer are not independent, so let’s also
test one average per customer (their total spend divided by their
packets).

``` r
perCustomer <- priceData[, .(price = sum(TOT_SALES) / sum(PROD_QTY)),
                         by = .(LYLTY_CARD_NBR, PREMIUM_CUSTOMER)]
t.test(perCustomer[PREMIUM_CUSTOMER == "Mainstream", price],
       perCustomer[PREMIUM_CUSTOMER != "Mainstream", price])
```

    #> 
    #>  Welch Two Sample t-test
    #> 
    #> data:  perCustomer[PREMIUM_CUSTOMER == "Mainstream", price] and perCustomer[PREMIUM_CUSTOMER != "Mainstream", price]
    #> t = 37.94, df = 19169, p-value < 2.2e-16
    #> alternative hypothesis: true difference in means is not equal to 0
    #> 95 percent confidence interval:
    #>  0.4144535 0.4596103
    #> sample estimates:
    #> mean of x mean of y 
    #>  4.109580  3.672548

Both tests give a t-value near 38 and a p-value far below 0.001, so the
mainstream young and midage singles/couples really do pay more per
packet: about 33 cents (9%) per transaction and 44 cents (12%) per
customer.

``` r
priceTests <- rbind(price_test(data, level = "transaction"), price_test(data, level = "customer"))
fig_price_per_packet(price_by_lifestage(data), priceTests)
```

<img src="walkthrough_files/figure-gfm/price-per-packet-1.png" alt="Bar chart of average price per packet. Young singles/couples: mainstream $4.07, 11% above budget and premium at $3.66. Midage singles/couples: mainstream $3.99, 6% above budget and premium at $3.76." width="100%" style="display: block; margin: auto;" />

## Deep dive into mainstream young singles/couples

Mainstream young singles/couples are the second biggest segment by sales
and the biggest by customers, so let’s see what they buy compared with
everyone else. For each brand we take its share of the packets this
segment buys and divide it by its share of the packets everyone else
buys.

``` r
target <- data[LIFESTAGE == "YOUNG SINGLES/COUPLES" & PREMIUM_CUSTOMER == "Mainstream"]
other <- data[!(LIFESTAGE == "YOUNG SINGLES/COUPLES" & PREMIUM_CUSTOMER == "Mainstream")]

targetBrands <- target[, .(targetSegment = sum(PROD_QTY) / sum(target$PROD_QTY)), by = BRAND]
otherBrands <- other[, .(other = sum(PROD_QTY) / sum(other$PROD_QTY)), by = BRAND]
brandProportions <- merge(targetBrands, otherBrands)[, affinityToBrand := targetSegment / other]
brandProportions[order(-affinityToBrand)]
```

    #>               BRAND targetSegment       other affinityToBrand
    #>              <char>         <num>       <num>           <num>
    #>  1:        Tyrrells   0.031552795 0.025692464       1.2280953
    #>  2:        Twisties   0.046183575 0.037876520       1.2193194
    #>  3:         Doritos   0.122760524 0.101074684       1.2145526
    #>  4:          Kettle   0.197984817 0.165553442       1.1958967
    #>  5:        Tostitos   0.045410628 0.037977861       1.1957131
    #>  6:        Pringles   0.119420290 0.100634769       1.1866703
    #>  7:            Cobs   0.044637681 0.039048861       1.1431238
    #>  8:       Infuzions   0.064679089 0.057064679       1.1334347
    #>  9:           Thins   0.060372671 0.056986370       1.0594230
    #> 10:     Grain Waves   0.032712215 0.031187957       1.0488733
    #> 11:        Cheezels   0.017971014 0.018646902       0.9637534
    #> 12:          Smiths   0.096369910 0.124583692       0.7735355
    #> 13:    French Fries   0.003947550 0.005758060       0.6855694
    #> 14:         Cheetos   0.008033126 0.012066591       0.6657329
    #> 15:   Red Rock Deli   0.043809524 0.067493678       0.6490908
    #> 16: Natural Chip Co   0.019599724 0.030853989       0.6352412
    #> 17:             CCs   0.011180124 0.018895650       0.5916771
    #> 18:        Sunbites   0.006349206 0.012580210       0.5046980
    #> 19:      Woolworths   0.024099379 0.049427188       0.4875733
    #> 20:    Burger Rings   0.002926156 0.006596434       0.4435967
    #>               BRAND targetSegment       other affinityToBrand
    #>              <char>         <num>       <num>           <num>

Tyrrells make up a 23% bigger share of the packets mainstream young
singles/couples buy than of everyone else’s packets, Twisties 22% and
Doritos 21%, but Kettle, Tostitos and Pringles are close behind. Are
these gaps real? `affinity()` in `R/analysis.R` puts a 95% interval
around each ratio, and `leading_group()` keeps the brands whose ratio
falls inside the top brand’s interval.

``` r
brandAffinity <- affinity(data, "BRAND")
leading_group(brandAffinity)[, .(BRAND, target_share, affinity, ci_low, ci_high)]
```

    #>       BRAND target_share affinity   ci_low  ci_high
    #>      <char>        <num>    <num>    <num>    <num>
    #> 1: Tyrrells   0.03155280 1.228095 1.156669 1.303933
    #> 2: Twisties   0.04618357 1.219319 1.160848 1.280736
    #> 3:  Doritos   0.12276052 1.214553 1.179928 1.250193
    #> 4:   Kettle   0.19798482 1.195897 1.170137 1.222224
    #> 5: Tostitos   0.04541063 1.195713 1.137930 1.256430
    #> 6: Pringles   0.11942029 1.186670 1.152355 1.222007

Six brands are too close to rank, from Tyrrells (+23%) to Pringles
(+19%). Kettle, Doritos and Pringles are the big ones: together they
make up 44% of the packets this segment buys. At the other end, Burger
Rings make up a 56% smaller share. Let’s do the same for pack size.

``` r
targetPacks <- target[, .(targetSegment = sum(PROD_QTY) / sum(target$PROD_QTY)), by = PACK_SIZE]
otherPacks <- other[, .(other = sum(PROD_QTY) / sum(other$PROD_QTY)), by = PACK_SIZE]
packProportions <- merge(targetPacks, otherPacks)[, affinityToPack := targetSegment / other]
packProportions[order(-affinityToPack)]
```

    #>     PACK_SIZE targetSegment       other affinityToPack
    #>         <int>         <num>       <num>          <num>
    #>  1:       270   0.031828847 0.025095929      1.2682873
    #>  2:       380   0.032160110 0.025584213      1.2570295
    #>  3:       330   0.061283644 0.050161917      1.2217166
    #>  4:       134   0.119420290 0.100634769      1.1866703
    #>  5:       110   0.106280193 0.089791190      1.1836372
    #>  6:       210   0.029123533 0.025121265      1.1593180
    #>  7:       135   0.014768806 0.013075403      1.1295106
    #>  8:       250   0.014354727 0.012780590      1.1231662
    #>  9:       170   0.080772947 0.080985964      0.9973697
    #> 10:       150   0.157598344 0.163420656      0.9643722
    #> 11:       175   0.254989648 0.270006956      0.9443818
    #> 12:       165   0.055652174 0.062267662      0.8937572
    #> 13:       190   0.007481021 0.012442016      0.6012708
    #> 14:       180   0.003588682 0.006066692      0.5915385
    #> 15:       160   0.006404417 0.012372920      0.5176157
    #> 16:        90   0.006349206 0.012580210      0.5046980
    #> 17:       125   0.003008972 0.006036750      0.4984423
    #> 18:       200   0.008971705 0.018656115      0.4808989
    #> 19:        70   0.003036577 0.006322350      0.4802924
    #> 20:       220   0.002926156 0.006596434      0.4435967
    #>     PACK_SIZE targetSegment       other affinityToPack
    #>         <int>         <num>       <num>          <num>

The three largest sizes lead: 270g has a 27% bigger share of their
packets, 380g 26% and 330g 22%. Which products come in those sizes?

``` r
data[PACK_SIZE >= 270, .(lines = .N), by = .(PACK_SIZE, BRAND, PROD_NAME)][order(-PACK_SIZE)]
```

    #>    PACK_SIZE    BRAND                                PROD_NAME lines
    #>        <int>   <char>                                   <char> <int>
    #> 1:       380   Smiths   Smiths Crnkle Chip  Orgnl Big Bag 380g  3233
    #> 2:       380  Doritos         Dorito Corn Chp     Supreme 380g  3183
    #> 3:       330  Doritos         Doritos Cheese      Supreme 330g  3052
    #> 4:       330   Smiths        Smiths Crinkle      Original 330g  3142
    #> 5:       330   Smiths Smiths Crinkle Chips Salt & Vinegar 330g  3197
    #> 6:       330 Cheezels                     Cheezels Cheese 330g  3149
    #> 7:       270 Twisties                 Twisties Cheese     270g  3115
    #> 8:       270 Twisties                     Twisties Chicken270g  3170

The 270g packs are all Twisties, so that result says more about Twisties
than about pack size. The 330g and 380g packs come from Smiths, Doritos
and Cheezels, so the lean towards large packs is not one brand’s.

``` r
packAffinity <- affinity(data, "PACK_SIZE")
fig_affinity(brandAffinity, packAffinity, "The 270g pack size is sold only as Twisties.")
```

<img src="walkthrough_files/figure-gfm/affinity-1.png" alt="Two bar charts of how much more or less mainstream young singles/couples buy than other shoppers. Brands: six highlighted, from Tyrrells +23% to Pringles +19%, then Cobs +14% down to Woolworths −51% and Burger Rings −56%. Pack sizes: the three largest highlighted, 270g +27%, 380g +26% and 330g +22%, down to 220g −56%." width="100%" style="display: block; margin: auto;" />

## Conclusion

- Christmas Day 2018 is the only day without transactions, most likely
  because the shops were closed, so we treat it as a closed day and leave
  it at zero rather than imputing it. After removing salsa and the one bulk buyer we have
  246,740 transactions worth \$1,805,178.
- Budget older families, mainstream young singles/couples and mainstream
  retirees bring in the most chip sales. Older families buy the most
  packets per customer; mainstream young singles/couples and retirees
  have the most customers.
- Mainstream young and midage singles/couples pay more per packet than
  budget and premium shoppers in the same life stages (\$4.04 against
  \$3.71 per transaction, t = 37.6).
- Six brands, from Tyrrells to Pringles, make up a 19 to 23% bigger
  share of what mainstream young singles/couples buy than of what
  everyone else buys, too close to rank; Burger Rings make up a 56%
  smaller share. The segment also leans towards the three largest pack
  sizes. The 270g lean says more about Twisties, the only brand sold in
  270g, but 330g and 380g span three brands.

The category manager could aim Kettle, Doritos and Pringles offers, the
high-volume end of those six brands, at mainstream young singles/couples
through their loyalty cards, and measure the effect in a store trial
before rolling it out.

Finally, let’s check that this notebook agrees with the script’s summary
in `outputs/results_summary.json`.

``` r
scriptSummary <- jsonlite::fromJSON("outputs/results_summary.json")
topBrand <- brandProportions[order(-affinityToBrand)][1]
volumeBrands <- head(leading_group(brandAffinity)[order(-target_share)], 3)
stopifnot(
  scriptSummary$cleaning$transactions == nrow(data),
  scriptSummary$cleaning$customers == uniqueN(data$LYLTY_CARD_NBR),
  scriptSummary$calendar$days_without_transactions == "2018-12-25",
  abs(scriptSummary$segments$top_share_of_sales - sum(segments$share[1:3])) < 1e-4,
  abs(scriptSummary$price_per_packet$per_transaction$t - priceTests$t[1]) < 0.01,
  abs(scriptSummary$price_per_packet$per_customer$t - priceTests$t[2]) < 0.01,
  scriptSummary$affinity$brands_leading$brand[1] == topBrand$BRAND,
  abs(scriptSummary$affinity$brands_leading$affinity[1] - topBrand$affinityToBrand) < 1e-4,
  identical(scriptSummary$affinity$brands_leading$brand, leading_group(brandAffinity)$BRAND),
  identical(scriptSummary$affinity$brands_leading_by_volume$brands, volumeBrands$BRAND),
  abs(scriptSummary$affinity$brands_leading_by_volume$share_of_target_packets -
        sum(volumeBrands$target_share)) < 1e-4
)
"The notebook and the script agree."
```

    #> [1] "The notebook and the script agree."
