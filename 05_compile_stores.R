# get the stores that are in each year. 
# this will be used to compile the price vectors and the choice sets

library(data.table)
library(tidyverse)


# load in water bottles
products <- fread("Data/products.csv")
products <- subset(products, upc_ver_uc ==1)
southeast <- c('TX', 'LA', 'MS', 'AL', 'FL', 'GA', 'SC', 'NC')

# 2008 ----------------------------------------------------------------------------

# load in stores and filter for only states needed
stores <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Scanner\\stores_2008.tsv")


#stores <- subset(stores, fips_state_code == 12)
stores <- subset(stores, fips_state_descr %in% southeast)
stores <- subset(stores, channel_code =='F' | channel_code == 'M' )

stores <- stores[,c(1,2,7,9)]

# pull in water sales
scan <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Scanner\\1487_2008.tsv")


# merge data onto only the products we care about.
scan <- left_join(products, scan, by = "upc")

#  merge data onto the stores in the state we care about.

scan <- left_join(stores, scan, by="store_code_uc")

# filter for gallons and for multi packs (with 8 fl oz per bottle or more)
scan <-scan %>% mutate(
  size1_amount = ifelse(brand_descr == "FIJI" & size1_amount == 1.01, 1.01*33.814, size1_amount)
)
scan <- subset(scan, (size1_amount == 128 & multi == 1) | (multi > 1 & size1_amount >=8 & size1_amount < 128) )



scan <- scan %>% mutate(
  unit_price = price/prmult,
  total_fl_oz = round(multi*size1_amount, digits=2),
)


# write csv
write.csv(scan, "Data/Scanner_2008.csv", row.names = FALSE)

gc()


# 2009 ----------------------------------------------------------------------------

# load in stores and filter for only states needed
stores <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Scanner\\stores_2009.tsv")


#stores <- subset(stores, fips_state_code == 12)
stores <- subset(stores, fips_state_descr %in% southeast)
stores <- subset(stores, channel_code =='F' | channel_code == 'M' )

stores <- stores[,c(1,2,7,9)]

# module 1508
scan <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Scanner\\1487_2009.tsv")

# merge data onto only the products we care about.
scan <- left_join(products, scan, by = "upc")

#  merge data onto the stores in the state we care about.

scan <- left_join(stores, scan, by="store_code_uc")

# filter for gallons and for multi packs (with 8 fl oz per bottle or more)
scan <-scan %>% mutate(
  size1_amount = ifelse(brand_descr == "FIJI" & size1_amount == 1.01, 1.01*33.814, size1_amount)
)
scan <- subset(scan, (size1_amount == 128 & multi == 1) | (multi > 1 & size1_amount >=8 & size1_amount < 128) )





scan <- scan %>% mutate(
  unit_price = price/prmult,
  total_fl_oz = round(multi*size1_amount, digits=2),
 
)


# write csv
write.csv(scan, "Data/Scanner_2009.csv", row.names = FALSE)

gc()


# 2010 ----------------------------------------------------------------------------

# load in stores and filter for only states needed
stores <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Scanner\\stores_2010.tsv")


#stores <- subset(stores, fips_state_code == 12)
stores <- subset(stores, fips_state_descr %in% southeast)
stores <- subset(stores, channel_code =='F' | channel_code == 'M' )

stores <- stores[,c(1,2,7,9)]

# module 1508
scan <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Scanner\\1487_2010.tsv")

# merge data onto only the products we care about.
scan <- left_join(products, scan, by = "upc")

#  merge data onto the stores in the state we care about.

scan <- left_join(stores, scan, by="store_code_uc")

# filter for gallons and for multi packs (with 8 fl oz per bottle or more)
scan <-scan %>% mutate(
  size1_amount = ifelse(brand_descr == "FIJI" & size1_amount == 1.01, 1.01*33.814, size1_amount)
)
scan <- subset(scan, (size1_amount == 128 & multi == 1) | (multi > 1 & size1_amount >=8 & size1_amount < 128) )




scan <- scan %>% mutate(
  unit_price = price/prmult,
  total_fl_oz = round(multi*size1_amount, digits=2),

)


# write csv
write.csv(scan, "Data/Scanner_2010.csv", row.names = FALSE)

gc()


# 2011 ----------------------------------------------------------------------------

# load in stores and filter for only states needed
stores <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Scanner\\stores_2011.tsv")


#stores <- subset(stores, fips_state_code == 12)
stores <- subset(stores, fips_state_descr %in% southeast)
stores <- subset(stores, channel_code =='F' | channel_code == 'M' )

stores <- stores[,c(1,2,7,9)]

# module 1508
scan <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Scanner\\1487_2011.tsv")

# merge data onto only the products we care about.
scan <- left_join(products, scan, by = "upc")

#  merge data onto the stores in the state we care about.

scan <- left_join(stores, scan, by="store_code_uc")

# filter for gallons and for multi packs (with 8 fl oz per bottle or more)
scan <-scan %>% mutate(
  size1_amount = ifelse(brand_descr == "FIJI" & size1_amount == 1.01, 1.01*33.814, size1_amount)
)
scan <- subset(scan, (size1_amount == 128 & multi == 1) | (multi > 1 & size1_amount >=8 & size1_amount < 128) )





scan <- scan %>% mutate(
  unit_price = price/prmult,
  total_fl_oz = round(multi*size1_amount, digits=2),
  
)


# write csv
write.csv(scan, "Data/Scanner_2011.csv", row.names = FALSE)

gc()


# 2012 ----------------------------------------------------------------------------

# load in stores and filter for only states needed
stores <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Scanner\\stores_2012.tsv")


#stores <- subset(stores, fips_state_code == 12)
stores <- subset(stores, fips_state_descr %in% southeast)
stores <- subset(stores, channel_code =='F' | channel_code == 'M' )

stores <- stores[,c(1,2,7,9)]

# module 1508
scan <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Scanner\\1487_2012.tsv")

# merge data onto only the products we care about.
scan <- left_join(products, scan, by = "upc")

#  merge data onto the stores in the state we care about.

scan <- left_join(stores, scan, by="store_code_uc")

# filter for gallons and for multi packs (with 8 fl oz per bottle or more)
scan <-scan %>% mutate(
  size1_amount = ifelse(brand_descr == "FIJI" & size1_amount == 1.01, 1.01*33.814, size1_amount)
)
scan <- subset(scan, (size1_amount == 128 & multi == 1) | (multi > 1 & size1_amount >=8 & size1_amount < 128) )



scan <- scan %>% mutate(
  unit_price = price/prmult,
  total_fl_oz = round(multi*size1_amount, digits=2),
 
)


# write csv
write.csv(scan, "Data/Scanner_2012.csv", row.names = FALSE)

gc()


# 2013 ----------------------------------------------------------------------------

# load in stores and filter for only states needed
stores <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Scanner\\stores_2013.tsv")


#stores <- subset(stores, fips_state_code == 12)
stores <- subset(stores, fips_state_descr %in% southeast)
stores <- subset(stores, channel_code =='F' | channel_code == 'M' )

stores <- stores[,c(1,2,7,9)]

# module 1508
scan <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Scanner\\1487_2013.tsv")

# merge data onto only the products we care about.
scan <- left_join(products, scan, by = "upc")

#  merge data onto the stores in the state we care about.

scan <- left_join(stores, scan, by="store_code_uc")

# filter for gallons and for multi packs (with 8 fl oz per bottle or more)
scan <-scan %>% mutate(
  size1_amount = ifelse(brand_descr == "FIJI" & size1_amount == 1.01, 1.01*33.814, size1_amount)
)
scan <- subset(scan, (size1_amount == 128 & multi == 1) | (multi > 1 & size1_amount >=8 & size1_amount < 128) )



scan <- scan %>% mutate(
  unit_price = price/prmult,
  total_fl_oz = round(multi*size1_amount, digits=2),
  
)


# write csv
write.csv(scan, "Data/Scanner_2013.csv", row.names = FALSE)

gc()


# 2014 ----------------------------------------------------------------------------

# load in stores and filter for only states needed
stores <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Scanner\\stores_2014.tsv")


#stores <- subset(stores, fips_state_code == 12)
stores <- subset(stores, fips_state_descr %in% southeast)
stores <- subset(stores, channel_code =='F' | channel_code == 'M' )

stores <- stores[,c(1,2,7,9)]

# module 1508
scan <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Scanner\\1487_2014.tsv")

# merge data onto only the products we care about.
scan <- left_join(products, scan, by = "upc")

#  merge data onto the stores in the state we care about.

scan <- left_join(stores, scan, by="store_code_uc")

# filter for gallons and for multi packs (with 8 fl oz per bottle or more)
scan <-scan %>% mutate(
  size1_amount = ifelse(brand_descr == "FIJI" & size1_amount == 1.01, 1.01*33.814, size1_amount)
)
scan <- subset(scan, (size1_amount == 128 & multi == 1) | (multi > 1 & size1_amount >=8 & size1_amount < 128) )


scan <- scan %>% mutate(
  unit_price = price/prmult,
  total_fl_oz = round(multi*size1_amount, digits=2),
  
)


# write csv
write.csv(scan, "Data/Scanner_2014.csv", row.names = FALSE)

# 2015 ----------------------------------------------------------------------------

# load in stores and filter for only states needed
stores <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Scanner\\stores_2015.tsv")


#stores <- subset(stores, fips_state_code == 12)
stores <- subset(stores, fips_state_descr %in% southeast)
stores <- subset(stores, channel_code =='F' | channel_code == 'M' )

stores <- stores[,c(1,2,7,9)]

# module 1508
scan <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Scanner\\1487_2015.tsv")

# merge data onto only the products we care about.
scan <- left_join(products, scan, by = "upc")

#  merge data onto the stores in the state we care about.

scan <- left_join(stores, scan, by="store_code_uc")

# filter for gallons and for multi packs (with 8 fl oz per bottle or more)
scan <-scan %>% mutate(
  size1_amount = ifelse(brand_descr == "FIJI" & size1_amount == 1.01, 1.01*33.814, size1_amount)
)
scan <- subset(scan, (size1_amount == 128 & multi == 1) | (multi > 1 & size1_amount >=8 & size1_amount < 128) )



scan <- scan %>% mutate(
  unit_price = price/prmult,
  total_fl_oz = round(multi*size1_amount, digits=2),
 
)


# write csv
write.csv(scan, "Data/Scanner_2015.csv", row.names = FALSE)

gc()


# 2016 ----------------------------------------------------------------------------

# load in stores and filter for only states needed
stores <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Scanner\\stores_2016.tsv")


#stores <- subset(stores, fips_state_code == 12)
stores <- subset(stores, fips_state_descr %in% southeast)
stores <- subset(stores, channel_code =='F' | channel_code == 'M' )

stores <- stores[,c(1,2,7,9)]

# module 1508
scan <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Scanner\\1487_2016.tsv")

# merge data onto only the products we care about.
scan <- left_join(products, scan, by = "upc")

#  merge data onto the stores in the state we care about.

scan <- left_join(stores, scan, by="store_code_uc")

# filter for gallons and for multi packs (with 8 fl oz per bottle or more)
scan <-scan %>% mutate(
  size1_amount = ifelse(brand_descr == "FIJI" & size1_amount == 1.01, 1.01*33.814, size1_amount)
)
scan <- subset(scan, (size1_amount == 128 & multi == 1) | (multi > 1 & size1_amount >=8 & size1_amount < 128) )



scan <- scan %>% mutate(
  unit_price = price/prmult,
  total_fl_oz = round(multi*size1_amount, digits=2),
)


# write csv
write.csv(scan, "Data/Scanner_2016.csv", row.names = FALSE)

gc()


