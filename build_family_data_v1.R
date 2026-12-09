##    Programme:  R
##
##    Objective: Build a family x product data frame and a family income data frame.
##
##    Plan of  :
##    Attack   :
##
##               1. Load in data.
##               2. Family income data frame (from the LCF).
##               3. Family x product data frame (from the food diary database).
##               4. Checks.
##               5. Export to CSV.
##
##
##    Author   :  Bradd Forster
##
##    Data     :  Living Costs and Food Survey, 2023-2024 (UK Data Service study 9468). The data are
##                available to registered users under the UK Data Service End User Licence and are
##                not included in this repository. Files used:
##                  - Data/Raw/dvhh_ukanon_v2_2023.tab (household file)
##                  - Data/Raw/UKDA-9468-access/access/dataarchive202324_20260402.accdb (food diary)
##                The food diary is a Microsoft Access database, so this script needs Windows with
##                the Microsoft Access ODBC driver installed.
##
##    Problems :  - only about half of families have quantities (see has_quantities)
##                - quantities are in g or ml depending on the product, eggs are a count
##
################################################################################
## 0. Set up.
################################################################################

##  Clear the decks and load up some functionality
    ##
    rm(list=ls(all=TRUE))

##  Core libraries
    ##
    library(DBI)     # provides: dbConnect(), dbReadTable() and dbDisconnect()
    library(odbc)    # provides: odbc()

##  Set up paths for working directories
    ##
    ##  Run this script with the working directory set to the project folder, which should contain
    ##  Data/Raw/ (the LCF files, see below) and Data/Processed/ (where the outputs are saved).
    ##
    processed_d <- "Data/Processed/"
    raw_d <- "Data/Raw/"
    accdb_path <- paste0(raw_d, "UKDA-9468-access/access/dataarchive202324_20260402.accdb")

##  Which diary purchases to keep (TYPEPUR)
    ##
    ##  1 = food and drink brought home. Other types: 2 = takeaway brought home,
    ##  3 = eating out (mostly no quantities), 7 = home grown (no expenditure),
    ##  15 and 71 = quantities with no expenditure. Keeping only type 1 means
    ##  there is exactly one row per family and product.
    ##
    keep_types <- 1

################################################################################
## 1. Load in data.
################################################################################

hh <- read.delim(file = paste0(raw_d, "dvhh_ukanon_v2_2023.tab"), header = TRUE, sep = "\t", stringsAsFactors = FALSE)

con <- dbConnect(
  odbc::odbc(),
  .connection_string = paste0(
    "Driver={Microsoft Access Driver (*.mdb, *.accdb)};",
    "Dbq=", accdb_path, ";"
  )
)

diary     <- dbReadTable(con, "EFSdiary")      # case x food code: quantity, expenditure
household <- dbReadTable(con, "EFShousehold")  # case, household size, weight
mincodes  <- dbReadTable(con, "mincodes")      # food code descriptions

dbDisconnect(con)

################################################################################
## 2. Family income data frame.
################################################################################

# the food diary weight is 0 for families whose quantities were not recorded
family_income <- merge(hh[c("case", "a049", "p389p", "p344p", "weighta")],
                       household[c("case", "weight")],
                       by = "case", all.x = TRUE)

# give the columns readable names
names(family_income) <- c("case",
                          "household_size",
                          "disposable_income",  # p389p: normal weekly disposable household income, pounds (top-coded)
                          "gross_income",       # p344p: gross normal weekly household income, pounds (top-coded)
                          "weight_lcf",         # use with all families
                          "weight_food")        # use with quantities

# flag the families with quantities
family_income$has_quantities <- family_income$weight_food > 0

# sort by case number
family_income <- family_income[order(family_income$case),]
row.names(family_income) <- NULL

################################################################################
## 3. Family x product data frame.
################################################################################

# keep the purchases we want
family_product <- diary[diary$TYPEPUR %in% keep_types,]

# add the product names
family_product <- merge(family_product, mincodes[c("maffcode", "DESCRIPTION")],
                        by.x = "MAFFCODE", by.y = "maffcode", all.x = TRUE)

# add the family income data
family_product <- merge(family_product, family_income, by = "case", all.x = TRUE)

# rename columns
names(family_product)[names(family_product) == "MAFFCODE"] <- "product_code"
names(family_product)[names(family_product) == "DESCRIPTION"] <- "product"

# the diary is in pence over two weeks, so divide by 2 for weekly and 100 for pounds
family_product$expenditure_week <- family_product$expenditure / 2 / 100

# a zero quantity next to positive spending means "not recorded", not "bought nothing"
family_product$quantity_week <- ifelse(family_product$has_quantities & family_product$quantity > 0,
                                       family_product$quantity / 2, NA)

family_product$quantity_unit <- ifelse(family_product$product_code == 12901, "eggs", "g or ml")

# pounds per egg, g or ml
family_product$unit_price <- family_product$expenditure_week / family_product$quantity_week

# keep the columns we need, sorted by family and product
family_product <- family_product[order(family_product$case, family_product$product_code),
                                 c("case", "product_code", "product", "expenditure_week", "quantity_week",
                                   "quantity_unit", "unit_price", "disposable_income", "gross_income",
                                   "household_size", "has_quantities", "weight_lcf", "weight_food")]
row.names(family_product) <- NULL

################################################################################
## 4. Checks.
################################################################################

# one row per family, and one row per family and product
stopifnot(!anyDuplicated(family_income$case))
stopifnot(!anyDuplicated(family_product[c("case", "product_code")]))

# nothing was lost in the merges
stopifnot(!anyNA(family_income$weight_food))
stopifnot(!anyNA(family_product$product), !anyNA(family_product$disposable_income))
stopifnot(nrow(family_product) == sum(diary$TYPEPUR %in% keep_types))

# weekly food spending should match the LCF's own total (p601t), alcohol is not in p601t
tmp_food <- family_product[!(family_product$product_code >= 38000 & family_product$product_code < 39000),]
tmp_food <- aggregate(expenditure_week ~ case, data = tmp_food, FUN = sum)
names(tmp_food)[2] <- "diary_food"

tmp_check <- merge(hh[c("case", "p601t", "weighta")], tmp_food, by = "case", all.x = TRUE)
tmp_check$diary_food[is.na(tmp_check$diary_food)] <- 0

cat("Mean weekly food, LCF p601t:", round(weighted.mean(tmp_check$p601t, tmp_check$weighta), 2),
    " diary:", round(weighted.mean(tmp_check$diary_food, tmp_check$weighta), 2), "\n")
cat("Share of families within 2p:", round(mean(abs(tmp_check$p601t - tmp_check$diary_food) < 0.02), 3), "\n")
cat("Families:", nrow(family_income), " with quantities:", sum(family_income$has_quantities),
    " zero or negative disposable income:", sum(family_income$disposable_income <= 0), "\n")
cat("Family x product rows:", nrow(family_product), " with a unit price:", sum(!is.na(family_product$unit_price)),
    " products:", length(unique(family_product$product_code)), "\n")
cat("Mean weekly disposable income:", round(weighted.mean(family_income$disposable_income, family_income$weight_lcf), 2),
    " families with quantities only:", round(weighted.mean(family_income$disposable_income, family_income$weight_food), 2), "\n")

################################################################################
## 5. Export to CSV.
################################################################################

write.csv(family_income, paste0(processed_d, "family_income_v1.csv"), row.names = FALSE)
write.csv(family_product, paste0(processed_d, "family_product_v1.csv"), row.names = FALSE)

