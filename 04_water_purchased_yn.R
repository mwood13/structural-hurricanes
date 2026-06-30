# Compile a full data frame of all trips take to stores. 
# does not matter if they purchase or not. 
# each observation is a household trip. 
# the final data frame just tells if the household went to the store and if they purchased
# water or not. If yes which UPC, price, and quantity. No brand info yet.


library(data.table)
library(tidyverse)

# load in panelists for merging.
panel <- fread("Data/bal_trips.csv")

# subset by year
panel_08 <- subset(panel, Panel_Year == 2008)
panel_09 <- subset(panel, Panel_Year == 2009)
panel_10 <- subset(panel, Panel_Year == 2010)
panel_11 <- subset(panel, Panel_Year == 2011)
panel_12 <- subset(panel, Panel_Year == 2012)
panel_13 <- subset(panel, Panel_Year == 2013)
panel_14 <- subset(panel, Panel_Year == 2014)
panel_15 <- subset(panel, Panel_Year == 2015)
panel_16 <- subset(panel, Panel_Year == 2016)

# pull in products infor for water
products <- fread("Data/products.csv")

# remove combined panel
rm(panel)
gc()


# run for 2008 -----------------------------------------------------------------

# load in purchase data
purch <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\purchases_2008.tsv")

# Subset for only trips for the panelists interested in. 
purch <- subset(purch, purch$trip_code_uc %in% panel_08$trip_code_uc)

# indicate if water was bought during a trip
purch <- purch %>% mutate(
  buy_water = ifelse(upc %in% products$upc, 1, 0)
)

#filter to get those trip codes where water was bought
water_trips <- subset(purch, buy_water==1)


# merge water info
panel_08 <- left_join(panel_08, water_trips, by ='trip_code_uc')

# fill in zeros for the remaining trips since water was not purchased. 
panel_08 <- panel_08 %>% replace(is.na(.), 0)

# save csv for all trips in 2008
write.csv(panel_08, "Data/bal_trips_08.csv", row.names=F)

water_trips <- left_join(water_trips, products, by = c("upc", "upc_ver_uc"))
hh_trips <- unique(panel_08[,c(1,10)])
water_trips <- left_join(water_trips, hh_trips, by = "trip_code_uc")
hh_brand <- unique(water_trips[,c(9,13)])

rm(panel_08)
gc()



# run for 2009 -----------------------------------------------------------------

# load in purchase data
purch <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\purchases_2009.tsv")

# Subset for only trips for the panelists interested in. 
purch <- subset(purch, purch$trip_code_uc %in% panel_09$trip_code_uc)

# indicate if water was bought during a trip
purch <- purch %>% mutate(
  buy_water = ifelse(upc %in% products$upc, 1, 0)
)

#filter to get those trip codes where water was bought
water_trips <- subset(purch, buy_water==1)

# merge water info
panel_09 <- left_join(panel_09, water_trips, by ='trip_code_uc')

# fill in zeros for the remaining trips since water was not purchased. 
panel_09 <- panel_09 %>% replace(is.na(.), 0)

# save csv for all trips in 2009
write.csv(panel_09, "Data/bal_trips_09.csv", row.names=F)

water_trips <- left_join(water_trips, products, by = c("upc", "upc_ver_uc"))
hh_trips <- unique(panel_09[,c(1,10)])
water_trips <- left_join(water_trips, hh_trips, by = "trip_code_uc")
hh_brandnow <- unique(water_trips[,c(9,13)])
hh_brand <- rbind(hh_brand, hh_brandnow)
hh_brand <- unique(hh_brand)

rm(panel_09)
gc()


# run for 2010 -----------------------------------------------------------------

# load in purchase data
purch <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\purchases_2010.tsv")

# Subset for only trips for the panelists interested in. 
purch <- subset(purch, purch$trip_code_uc %in% panel_10$trip_code_uc)

# indicate if water was bought during a trip
purch <- purch %>% mutate(
  buy_water = ifelse(upc %in% products$upc, 1, 0)
)

#filter to get those trip codes where water was bought
water_trips <- subset(purch, buy_water==1)

# merge water info
panel_10 <- left_join(panel_10, water_trips, by ='trip_code_uc')

# fill in zeros for the remaining trips since water was not purchased. 
panel_10 <- panel_10 %>% replace(is.na(.), 0)

# save csv for all trips in 2010
write.csv(panel_10, "Data/bal_trips_10.csv", row.names=F)

water_trips <- left_join(water_trips, products, by = c("upc", "upc_ver_uc"))
hh_trips <- unique(panel_10[,c(1,10)])
water_trips <- left_join(water_trips, hh_trips, by = "trip_code_uc")
hh_brandnow <- unique(water_trips[,c(9,13)])
hh_brand <- rbind(hh_brand, hh_brandnow)
hh_brand <- unique(hh_brand)

rm(panel_10)
gc()



# run for 2011 -----------------------------------------------------------------

# load in purchase data
purch <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\purchases_2011.tsv")

# Subset for only trips for the panelists interested in. 
purch <- subset(purch, purch$trip_code_uc %in% panel_11$trip_code_uc)

# indicate if water was bought during a trip
purch <- purch %>% mutate(
  buy_water = ifelse(upc %in% products$upc, 1, 0)
)

#filter to get those trip codes where water was bought
water_trips <- subset(purch, buy_water==1)

# merge water info
panel_11 <- left_join(panel_11, water_trips, by ='trip_code_uc')

# fill in zeros for the remaining trips since water was not purchased. 
panel_11 <- panel_11 %>% replace(is.na(.), 0)

# save csv for all trips in 2011
write.csv(panel_11, "Data/bal_trips_11.csv", row.names=F)

water_trips <- left_join(water_trips, products, by = c("upc", "upc_ver_uc"))
hh_trips <- unique(panel_11[,c(1,10)])
water_trips <- left_join(water_trips, hh_trips, by = "trip_code_uc")
hh_brandnow <- unique(water_trips[,c(9,13)])
hh_brand <- rbind(hh_brand, hh_brandnow)
hh_brand <- unique(hh_brand)

rm(panel_11)
gc()



# run for 2012 -----------------------------------------------------------------

# load in purchase data
purch <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\purchases_2012.tsv")

# Subset for only trips for the panelists interested in. 
purch <- subset(purch, purch$trip_code_uc %in% panel_12$trip_code_uc)

# indicate if water was bought during a trip
purch <- purch %>% mutate(
  buy_water = ifelse(upc %in% products$upc, 1, 0)
)

#filter to get those trip codes where water was bought
water_trips <- subset(purch, buy_water==1)

# merge water info
panel_12 <- left_join(panel_12, water_trips, by ='trip_code_uc')

# fill in zeros for the remaining trips since water was not purchased. 
panel_12 <- panel_12 %>% replace(is.na(.), 0)

# save csv for all trips in 2012
write.csv(panel_12, "Data/bal_trips_12.csv", row.names=F)

water_trips <- left_join(water_trips, products, by = c("upc", "upc_ver_uc"))
hh_trips <- unique(panel_12[,c(1,10)])
water_trips <- left_join(water_trips, hh_trips, by = "trip_code_uc")
hh_brandnow <- unique(water_trips[,c(9,13)])
hh_brand <- rbind(hh_brand, hh_brandnow)
hh_brand <- unique(hh_brand)

rm(panel_12)
gc()



# run for 2013 -----------------------------------------------------------------

# load in purchase data
purch <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\purchases_2013.tsv")

# Subset for only trips for the panelists interested in. 
purch <- subset(purch, purch$trip_code_uc %in% panel_13$trip_code_uc)

# indicate if water was bought during a trip
purch <- purch %>% mutate(
  buy_water = ifelse(upc %in% products$upc, 1, 0)
)

#filter to get those trip codes where water was bought
water_trips <- subset(purch, buy_water==1)

# merge water info
panel_13 <- left_join(panel_13, water_trips, by ='trip_code_uc')

# fill in zeros for the remaining trips since water was not purchased. 
panel_13 <- panel_13 %>% replace(is.na(.), 0)

# save csv for all trips in 2013
write.csv(panel_13, "Data/bal_trips_13.csv", row.names=F)

water_trips <- left_join(water_trips, products, by = c("upc", "upc_ver_uc"))
hh_trips <- unique(panel_13[,c(1,10)])
water_trips <- left_join(water_trips, hh_trips, by = "trip_code_uc")
hh_brandnow <- unique(water_trips[,c(9,13)])
hh_brand <- rbind(hh_brand, hh_brandnow)
hh_brand <- unique(hh_brand)

rm(panel_13)
gc()



# run for 2014 -----------------------------------------------------------------

# load in purchase data
purch <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\purchases_2014.tsv")

# Subset for only trips for the panelists interested in. 
purch <- subset(purch, purch$trip_code_uc %in% panel_14$trip_code_uc)

# indicate if water was bought during a trip
purch <- purch %>% mutate(
  buy_water = ifelse(upc %in% products$upc, 1, 0)
)

#filter to get those trip codes where water was bought
water_trips <- subset(purch, buy_water==1)

# merge water info
panel_14 <- left_join(panel_14, water_trips, by ='trip_code_uc')

# fill in zeros for the remaining trips since water was not purchased. 
panel_14 <- panel_14 %>% replace(is.na(.), 0)

# save csv for all trips in 2014
write.csv(panel_14, "Data/bal_trips_14.csv", row.names=F)

water_trips <- left_join(water_trips, products, by = c("upc", "upc_ver_uc"))
hh_trips <- unique(panel_14[,c(1,10)])
water_trips <- left_join(water_trips, hh_trips, by = "trip_code_uc")
hh_brandnow <- unique(water_trips[,c(9,13)])
hh_brand <- rbind(hh_brand, hh_brandnow)
hh_brand <- unique(hh_brand)

rm(panel_14)
gc()



# run for 2015 -----------------------------------------------------------------

# load in purchase data
purch <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\purchases_2015.tsv")

# Subset for only trips for the panelists interested in. 
purch <- subset(purch, purch$trip_code_uc %in% panel_15$trip_code_uc)

# indicate if water was bought during a trip
purch <- purch %>% mutate(
  buy_water = ifelse(upc %in% products$upc, 1, 0)
)

#filter to get those trip codes where water was bought
water_trips <- subset(purch, buy_water==1)

# merge water info
panel_15 <- left_join(panel_15, water_trips, by ='trip_code_uc')

# fill in zeros for the remaining trips since water was not purchased. 
panel_15 <- panel_15 %>% replace(is.na(.), 0)

# save csv for all trips in 2015
write.csv(panel_15, "Data/bal_trips_15.csv", row.names=F)

water_trips <- left_join(water_trips, products, by = c("upc", "upc_ver_uc"))
hh_trips <- unique(panel_15[,c(1,10)])
water_trips <- left_join(water_trips, hh_trips, by = "trip_code_uc")
hh_brandnow <- unique(water_trips[,c(9,13)])
hh_brand <- rbind(hh_brand, hh_brandnow)
hh_brand <- unique(hh_brand)

rm(panel_15)
gc()



# run for 2016 -----------------------------------------------------------------

# load in purchase data
purch <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\purchases_2016.tsv")

# Subset for only trips for the panelists interested in. 
purch <- subset(purch, purch$trip_code_uc %in% panel_16$trip_code_uc)

# indicate if water was bought during a trip
purch <- purch %>% mutate(
  buy_water = ifelse(upc %in% products$upc, 1, 0)
)

#filter to get those trip codes where water was bought
water_trips <- subset(purch, buy_water==1)

# merge water info
panel_16 <- left_join(panel_16, water_trips, by ='trip_code_uc')

# fill in zeros for the remaining trips since water was not purchased. 
panel_16 <- panel_16 %>% replace(is.na(.), 0)

# save csv for all trips in 2016
write.csv(panel_16, "Data/bal_trips_16.csv", row.names=F)

water_trips <- left_join(water_trips, products, by = c("upc", "upc_ver_uc"))
hh_trips <- unique(panel_16[,c(1,10)])
water_trips <- left_join(water_trips, hh_trips, by = "trip_code_uc")
hh_brandnow <- unique(water_trips[,c(9,13)])
hh_brand <- rbind(hh_brand, hh_brandnow)
hh_brand <- unique(hh_brand)

hh_brand <- na.omit(hh_brand)


write.csv(hh_brand, "Data/brand_hh_combos.csv", row.names=F)

rm(panel_16)
gc()

