# compile data frame for every trip.(does not matter iF water is purchased.)
# get every brand that was available and relevent info. 
# Filter for brands that the households actually bought.

library(pacman)
p_load(tidyverse, data.table, fastDummies,survival, stats, fixest, lubridate)

# get household ids for panelists that stay

bal_id <- fread("Data/bal_panelists.csv")
hh_id_bal <- unique(bal_id$Household_Cd)
rm(bal_id)

hh_brand <- fread("Data/brand_hh_combos.csv")
hh_brand <- hh_brand %>% mutate(
  combo_purchased =1
)

# 2008 ------------------------------------------------------------------------

# pull in trips
trip_df <- fread("Data/bal_trips_08.csv")

# set the week end so that it matches the scanner data
trip_df <- trip_df %>% mutate(
  week_end =  ceiling_date(purchase_date, "week", week_start=6)
)

dem_df <- trip_df %>% group_by(Household_Cd) %>% summarize(
  Panel_Year = max(Panel_Year ),
  Household_Income = max(Household_Income),
  Household_Size = max(Household_Size),
  Type_Of_Residence = max(Type_Of_Residence),
  Race = max(Race),
  Fips_State_Cd = max(Fips_State_Cd),
  Fips_County_Cd = max(Fips_County_Cd)
)

# pull in stores
store_df <- fread("Data/Scanner_2008.csv")
store_df <- store_df[,c(1,3:11,17,18)]
store_df <- store_df %>% mutate(
  week_end = as.Date((gsub("(\\d{4})(\\d{2})(\\d{2})$","\\1-\\2-\\3", week_end)))
)

# filter out which trip household bought water and how much they paid. 
bought <- subset(trip_df, buy_water == 1)
bought <- bought[,c(1,10,14:21)]


# Get rid of columns that will be over ridden with merge from trip df with store and bought later
trip_df <- trip_df[,-c(14:20)]

# condense trips and bough df to weekly level 
trip_df <- trip_df %>% group_by(
  Household_Cd,
  week_end
) %>% summarize(
  Panel_Year = head(Panel_Year, 1L),
  Household_Income = max(Household_Income),
  Household_Size = max(Household_Size),
  Type_Of_Residence = max(Type_Of_Residence),
  Race = max(Race),
  Fips_State_Cd = head(Fips_State_Cd, 1L),
  Fips_County_Cd = head(Fips_County_Cd, 1L),
  store_code_uc = max(store_code_uc)
)

# merge for stores that are in the data
trip_df <- left_join(trip_df, store_df, by = c("store_code_uc", "week_end"))
trip_df <- trip_df[,-c(11,12)]

# add in weeks that households did not shop. 
weekends <- sort(unique(store_df$week_end))
all_weeks_df <- tibble(
  Household_Cd = rep(hh_id_bal, each = length(weekends)),
  week_end = rep(weekends, time = length(hh_id_bal))
)

trip_df <- left_join(all_weeks_df, trip_df, by = c("Household_Cd", "week_end"))

trip_dem <- subset(trip_df, !is.na(Household_Income))
trip_nodem <- subset(trip_df, is.na(Household_Income))
trip_nodem <- trip_nodem[,-c(3:9)]

trip_nodem <- left_join(trip_nodem, dem_df, by = "Household_Cd")

trip_df <- rbind(trip_dem, trip_nodem)
trip_df <- trip_df[order(trip_df$Household_Cd, trip_df$week_end),]

# get the subset that didnt fill in 
fill_df <- subset(trip_df, is.na(upc))
trip_df <- subset(trip_df, !is.na(upc))

# remove columns to fill in
fill_df <- fill_df[,c(1:10)]

# condense stores to the county level
county_df <- store_df %>% group_by(fips_state_code, fips_county_code, week_end, upc, upc_ver_uc) %>% summarize(
  brand_code_uc = head(brand_code_uc, 1L),
  brand_descr = head(brand_descr, 1L),
  multi = mean(multi),
  size1_amount = mean(size1_amount),
  unit_price = mean(unit_price),
  total_fl_oz = mean(total_fl_oz),
)%>% ungroup()

rm(store_df)
gc()
# fill in missing values based on the county availability.
fill_df <- left_join(fill_df, county_df, by = c("Fips_State_Cd" = "fips_state_code",
                                               "Fips_County_Cd" = "fips_county_code",
                                               "week_end" = "week_end"
                                              ))

fill_df <- subset(fill_df, !is.na(upc))
# add to the original trip data
trip_df <- rbind(trip_df, fill_df)

rm(fill_df,county_df)
gc()

# fill in the information for the actual actions of the household
trip_df <- left_join(trip_df, bought, by = c("Household_Cd", "week_end", "upc", "upc_ver_uc"))

trip_df <- trip_df %>% replace(is.na(.), 0)


# add ever purchased combos and remove brands that are never purchased. 
trip_df <- left_join(trip_df, hh_brand, by = c("Household_Cd", "brand_code_uc"))
trip_df <- subset(trip_df, combo_purchased == 1)
trip_df <- trip_df[,-c(25)]

trip_df <- trip_df[order(trip_df$Household_Cd, trip_df$week_end),]


fwrite(trip_df, "Data/Bal_Choices_2008.csv", row.names = F)

gc()



# 2009 ------------------------------------------------------------------------

# pull in trips
trip_df <- fread("Data/bal_trips_09.csv")

# set the week end so that it matches the scanner data
trip_df <- trip_df %>% mutate(
  week_end =  ceiling_date(purchase_date, "week", week_start=6)
)

dem_df <- trip_df %>% group_by(Household_Cd) %>% summarize(
  Panel_Year = max(Panel_Year ),
  Household_Income = max(Household_Income),
  Household_Size = max(Household_Size),
  Type_Of_Residence = max(Type_Of_Residence),
  Race = max(Race),
  Fips_State_Cd = max(Fips_State_Cd),
  Fips_County_Cd = max(Fips_County_Cd)
)

# pull in stores
store_df <- fread("Data/Scanner_2009.csv")
store_df <- store_df[,c(1,3:11,17,18)]
store_df <- store_df %>% mutate(
  week_end = as.Date((gsub("(\\d{4})(\\d{2})(\\d{2})$","\\1-\\2-\\3", week_end)))
)

# filter out which trip household bought water and how much they paid. 
bought <- subset(trip_df, buy_water == 1)
bought <- bought[,c(1,10,14:21)]


# Get rid of columns that will be over ridden with merge from trip df with store and bought later
trip_df <- trip_df[,-c(14:20)]

# condense trips and bough df to weekly level 
trip_df <- trip_df %>% group_by(
  Household_Cd,
  week_end
) %>% summarize(
  Panel_Year = head(Panel_Year, 1L),
  Household_Income = max(Household_Income),
  Household_Size = max(Household_Size),
  Type_Of_Residence = max(Type_Of_Residence),
  Race = max(Race),
  Fips_State_Cd = head(Fips_State_Cd, 1L),
  Fips_County_Cd = head(Fips_County_Cd, 1L),
  store_code_uc = max(store_code_uc)
)

# merge for stores that are in the data
trip_df <- left_join(trip_df, store_df, by = c("store_code_uc", "week_end"))
trip_df <- trip_df[,-c(11,12)]

# add in weeks that households did not shop. 
weekends <- sort(unique(store_df$week_end))
all_weeks_df <- tibble(
  Household_Cd = rep(hh_id_bal, each = length(weekends)),
  week_end = rep(weekends, time = length(hh_id_bal))
)

trip_df <- left_join(all_weeks_df, trip_df, by = c("Household_Cd", "week_end"))

trip_dem <- subset(trip_df, !is.na(Household_Income))
trip_nodem <- subset(trip_df, is.na(Household_Income))
trip_nodem <- trip_nodem[,-c(3:9)]

trip_nodem <- left_join(trip_nodem, dem_df, by = "Household_Cd")

trip_df <- rbind(trip_dem, trip_nodem)
trip_df <- trip_df[order(trip_df$Household_Cd, trip_df$week_end),]

# get the subset that didnt fill in 
fill_df <- subset(trip_df, is.na(upc))
trip_df <- subset(trip_df, !is.na(upc))

# remove columns to fill in
fill_df <- fill_df[,c(1:10)]

# condense stores to the county level
county_df <- store_df %>% group_by(fips_state_code, fips_county_code, week_end, upc, upc_ver_uc) %>% summarize(
  brand_code_uc = head(brand_code_uc, 1L),
  brand_descr = head(brand_descr, 1L),
  multi = mean(multi),
  size1_amount = mean(size1_amount),
  unit_price = mean(unit_price),
  total_fl_oz = mean(total_fl_oz),
)%>% ungroup()

rm(store_df)
gc()
# fill in missing values based on the county availability.
fill_df <- left_join(fill_df, county_df, by = c("Fips_State_Cd" = "fips_state_code",
                                                "Fips_County_Cd" = "fips_county_code",
                                                "week_end" = "week_end"
))

fill_df <- subset(fill_df, !is.na(upc))
# add to the original trip data
trip_df <- rbind(trip_df, fill_df)

rm(fill_df,county_df)
gc()

# fill in the information for the actual actions of the household
trip_df <- left_join(trip_df, bought, by = c("Household_Cd", "week_end", "upc", "upc_ver_uc"))

trip_df <- trip_df %>% replace(is.na(.), 0)


# add ever purchased combos and remove brands that are never purchased. 
trip_df <- left_join(trip_df, hh_brand, by = c("Household_Cd", "brand_code_uc"))
trip_df <- subset(trip_df, combo_purchased == 1)
trip_df <- trip_df[,-c(25)]

trip_df <- trip_df[order(trip_df$Household_Cd, trip_df$week_end),]


fwrite(trip_df, "Data/Bal_Choices_2009.csv", row.names = F)

gc()


# 2010 ------------------------------------------------------------------------

# pull in trips
trip_df <- fread("Data/bal_trips_10.csv")

# set the week end so that it matches the scanner data
trip_df <- trip_df %>% mutate(
  week_end =  ceiling_date(purchase_date, "week", week_start=6)
)

dem_df <- trip_df %>% group_by(Household_Cd) %>% summarize(
  Panel_Year = max(Panel_Year ),
  Household_Income = max(Household_Income),
  Household_Size = max(Household_Size),
  Type_Of_Residence = max(Type_Of_Residence),
  Race = max(Race),
  Fips_State_Cd = max(Fips_State_Cd),
  Fips_County_Cd = max(Fips_County_Cd)
)

# pull in stores
store_df <- fread("Data/Scanner_2010.csv")
store_df <- store_df[,c(1,3:11,17,18)]
store_df <- store_df %>% mutate(
  week_end = as.Date((gsub("(\\d{4})(\\d{2})(\\d{2})$","\\1-\\2-\\3", week_end)))
)

# filter out which trip household bought water and how much they paid. 
bought <- subset(trip_df, buy_water == 1)
bought <- bought[,c(1,10,14:21)]


# Get rid of columns that will be over ridden with merge from trip df with store and bought later
trip_df <- trip_df[,-c(14:20)]

# condense trips and bough df to weekly level 
trip_df <- trip_df %>% group_by(
  Household_Cd,
  week_end
) %>% summarize(
  Panel_Year = head(Panel_Year, 1L),
  Household_Income = max(Household_Income),
  Household_Size = max(Household_Size),
  Type_Of_Residence = max(Type_Of_Residence),
  Race = max(Race),
  Fips_State_Cd = head(Fips_State_Cd, 1L),
  Fips_County_Cd = head(Fips_County_Cd, 1L),
  store_code_uc = max(store_code_uc)
)

# merge for stores that are in the data
trip_df <- left_join(trip_df, store_df, by = c("store_code_uc", "week_end"))
trip_df <- trip_df[,-c(11,12)]

# add in weeks that households did not shop. 
weekends <- sort(unique(store_df$week_end))
all_weeks_df <- tibble(
  Household_Cd = rep(hh_id_bal, each = length(weekends)),
  week_end = rep(weekends, time = length(hh_id_bal))
)

trip_df <- left_join(all_weeks_df, trip_df, by = c("Household_Cd", "week_end"))

trip_dem <- subset(trip_df, !is.na(Household_Income))
trip_nodem <- subset(trip_df, is.na(Household_Income))
trip_nodem <- trip_nodem[,-c(3:9)]

trip_nodem <- left_join(trip_nodem, dem_df, by = "Household_Cd")

trip_df <- rbind(trip_dem, trip_nodem)
trip_df <- trip_df[order(trip_df$Household_Cd, trip_df$week_end),]

# get the subset that didnt fill in 
fill_df <- subset(trip_df, is.na(upc))
trip_df <- subset(trip_df, !is.na(upc))

# remove columns to fill in
fill_df <- fill_df[,c(1:10)]

# condense stores to the county level
county_df <- store_df %>% group_by(fips_state_code, fips_county_code, week_end, upc, upc_ver_uc) %>% summarize(
  brand_code_uc = head(brand_code_uc, 1L),
  brand_descr = head(brand_descr, 1L),
  multi = mean(multi),
  size1_amount = mean(size1_amount),
  unit_price = mean(unit_price),
  total_fl_oz = mean(total_fl_oz),
)%>% ungroup()

rm(store_df)
gc()
# fill in missing values based on the county availability.
fill_df <- left_join(fill_df, county_df, by = c("Fips_State_Cd" = "fips_state_code",
                                                "Fips_County_Cd" = "fips_county_code",
                                                "week_end" = "week_end"
))

fill_df <- subset(fill_df, !is.na(upc))
# add to the original trip data
trip_df <- rbind(trip_df, fill_df)

rm(fill_df,county_df)
gc()

# fill in the information for the actual actions of the household
trip_df <- left_join(trip_df, bought, by = c("Household_Cd", "week_end", "upc", "upc_ver_uc"))

trip_df <- trip_df %>% replace(is.na(.), 0)


# add ever purchased combos and remove brands that are never purchased. 
trip_df <- left_join(trip_df, hh_brand, by = c("Household_Cd", "brand_code_uc"))
trip_df <- subset(trip_df, combo_purchased == 1)
trip_df <- trip_df[,-c(25)]

trip_df <- trip_df[order(trip_df$Household_Cd, trip_df$week_end),]


fwrite(trip_df, "Data/Bal_Choices_2010.csv", row.names = F)

gc()


# 2011 ------------------------------------------------------------------------

# pull in trips
trip_df <- fread("Data/bal_trips_11.csv")

# set the week end so that it matches the scanner data
trip_df <- trip_df %>% mutate(
  week_end =  ceiling_date(purchase_date, "week", week_start=6)
)

dem_df <- trip_df %>% group_by(Household_Cd) %>% summarize(
  Panel_Year = max(Panel_Year ),
  Household_Income = max(Household_Income),
  Household_Size = max(Household_Size),
  Type_Of_Residence = max(Type_Of_Residence),
  Race = max(Race),
  Fips_State_Cd = max(Fips_State_Cd),
  Fips_County_Cd = max(Fips_County_Cd)
)

# pull in stores
store_df <- fread("Data/Scanner_2011.csv")
store_df <- store_df[,c(1,3:11,17,18)]
store_df <- store_df %>% mutate(
  week_end = as.Date((gsub("(\\d{4})(\\d{2})(\\d{2})$","\\1-\\2-\\3", week_end)))
)

# filter out which trip household bought water and how much they paid. 
bought <- subset(trip_df, buy_water == 1)
bought <- bought[,c(1,10,14:21)]


# Get rid of columns that will be over ridden with merge from trip df with store and bought later
trip_df <- trip_df[,-c(14:20)]

# condense trips and bough df to weekly level 
trip_df <- trip_df %>% group_by(
  Household_Cd,
  week_end
) %>% summarize(
  Panel_Year = head(Panel_Year, 1L),
  Household_Income = max(Household_Income),
  Household_Size = max(Household_Size),
  Type_Of_Residence = max(Type_Of_Residence),
  Race = max(Race),
  Fips_State_Cd = head(Fips_State_Cd, 1L),
  Fips_County_Cd = head(Fips_County_Cd, 1L),
  store_code_uc = max(store_code_uc)
)

# merge for stores that are in the data
trip_df <- left_join(trip_df, store_df, by = c("store_code_uc", "week_end"))
trip_df <- trip_df[,-c(11,12)]

# add in weeks that households did not shop. 
weekends <- sort(unique(store_df$week_end))
all_weeks_df <- tibble(
  Household_Cd = rep(hh_id_bal, each = length(weekends)),
  week_end = rep(weekends, time = length(hh_id_bal))
)

trip_df <- left_join(all_weeks_df, trip_df, by = c("Household_Cd", "week_end"))

trip_dem <- subset(trip_df, !is.na(Household_Income))
trip_nodem <- subset(trip_df, is.na(Household_Income))
trip_nodem <- trip_nodem[,-c(3:9)]

trip_nodem <- left_join(trip_nodem, dem_df, by = "Household_Cd")

trip_df <- rbind(trip_dem, trip_nodem)
trip_df <- trip_df[order(trip_df$Household_Cd, trip_df$week_end),]

# get the subset that didnt fill in 
fill_df <- subset(trip_df, is.na(upc))
trip_df <- subset(trip_df, !is.na(upc))

# remove columns to fill in
fill_df <- fill_df[,c(1:10)]

# condense stores to the county level
county_df <- store_df %>% group_by(fips_state_code, fips_county_code, week_end, upc, upc_ver_uc) %>% summarize(
  brand_code_uc = head(brand_code_uc, 1L),
  brand_descr = head(brand_descr, 1L),
  multi = mean(multi),
  size1_amount = mean(size1_amount),
  unit_price = mean(unit_price),
  total_fl_oz = mean(total_fl_oz),
)%>% ungroup()

rm(store_df)
gc()
# fill in missing values based on the county availability.
fill_df <- left_join(fill_df, county_df, by = c("Fips_State_Cd" = "fips_state_code",
                                                "Fips_County_Cd" = "fips_county_code",
                                                "week_end" = "week_end"
))

fill_df <- subset(fill_df, !is.na(upc))
# add to the original trip data
trip_df <- rbind(trip_df, fill_df)

rm(fill_df,county_df)
gc()

# fill in the information for the actual actions of the household
trip_df <- left_join(trip_df, bought, by = c("Household_Cd", "week_end", "upc", "upc_ver_uc"))

trip_df <- trip_df %>% replace(is.na(.), 0)


# add ever purchased combos and remove brands that are never purchased. 
trip_df <- left_join(trip_df, hh_brand, by = c("Household_Cd", "brand_code_uc"))
trip_df <- subset(trip_df, combo_purchased == 1)
trip_df <- trip_df[,-c(25)]

trip_df <- trip_df[order(trip_df$Household_Cd, trip_df$week_end),]


fwrite(trip_df, "Data/Bal_Choices_2011.csv", row.names = F)

gc()


# 2012 ------------------------------------------------------------------------

# pull in trips
trip_df <- fread("Data/bal_trips_12.csv")

# set the week end so that it matches the scanner data
trip_df <- trip_df %>% mutate(
  week_end =  ceiling_date(purchase_date, "week", week_start=6)
)

dem_df <- trip_df %>% group_by(Household_Cd) %>% summarize(
  Panel_Year = max(Panel_Year ),
  Household_Income = max(Household_Income),
  Household_Size = max(Household_Size),
  Type_Of_Residence = max(Type_Of_Residence),
  Race = max(Race),
  Fips_State_Cd = max(Fips_State_Cd),
  Fips_County_Cd = max(Fips_County_Cd)
)

# pull in stores
store_df <- fread("Data/Scanner_2012.csv")
store_df <- store_df[,c(1,3:11,17,18)]
store_df <- store_df %>% mutate(
  week_end = as.Date((gsub("(\\d{4})(\\d{2})(\\d{2})$","\\1-\\2-\\3", week_end)))
)

# filter out which trip household bought water and how much they paid. 
bought <- subset(trip_df, buy_water == 1)
bought <- bought[,c(1,10,14:21)]


# Get rid of columns that will be over ridden with merge from trip df with store and bought later
trip_df <- trip_df[,-c(14:20)]

# condense trips and bough df to weekly level 
trip_df <- trip_df %>% group_by(
  Household_Cd,
  week_end
) %>% summarize(
  Panel_Year = head(Panel_Year, 1L),
  Household_Income = max(Household_Income),
  Household_Size = max(Household_Size),
  Type_Of_Residence = max(Type_Of_Residence),
  Race = max(Race),
  Fips_State_Cd = head(Fips_State_Cd, 1L),
  Fips_County_Cd = head(Fips_County_Cd, 1L),
  store_code_uc = max(store_code_uc)
)

# merge for stores that are in the data
trip_df <- left_join(trip_df, store_df, by = c("store_code_uc", "week_end"))
trip_df <- trip_df[,-c(11,12)]

# add in weeks that households did not shop. 
weekends <- sort(unique(store_df$week_end))
all_weeks_df <- tibble(
  Household_Cd = rep(hh_id_bal, each = length(weekends)),
  week_end = rep(weekends, time = length(hh_id_bal))
)

trip_df <- left_join(all_weeks_df, trip_df, by = c("Household_Cd", "week_end"))

trip_dem <- subset(trip_df, !is.na(Household_Income))
trip_nodem <- subset(trip_df, is.na(Household_Income))
trip_nodem <- trip_nodem[,-c(3:9)]

trip_nodem <- left_join(trip_nodem, dem_df, by = "Household_Cd")

trip_df <- rbind(trip_dem, trip_nodem)
trip_df <- trip_df[order(trip_df$Household_Cd, trip_df$week_end),]

# get the subset that didnt fill in 
fill_df <- subset(trip_df, is.na(upc))
trip_df <- subset(trip_df, !is.na(upc))

# remove columns to fill in
fill_df <- fill_df[,c(1:10)]

# condense stores to the county level
county_df <- store_df %>% group_by(fips_state_code, fips_county_code, week_end, upc, upc_ver_uc) %>% summarize(
  brand_code_uc = head(brand_code_uc, 1L),
  brand_descr = head(brand_descr, 1L),
  multi = mean(multi),
  size1_amount = mean(size1_amount),
  unit_price = mean(unit_price),
  total_fl_oz = mean(total_fl_oz),
)%>% ungroup()

rm(store_df)
gc()
# fill in missing values based on the county availability.
fill_df <- left_join(fill_df, county_df, by = c("Fips_State_Cd" = "fips_state_code",
                                                "Fips_County_Cd" = "fips_county_code",
                                                "week_end" = "week_end"
))

fill_df <- subset(fill_df, !is.na(upc))
# add to the original trip data
trip_df <- rbind(trip_df, fill_df)

rm(fill_df,county_df)
gc()

# fill in the information for the actual actions of the household
trip_df <- left_join(trip_df, bought, by = c("Household_Cd", "week_end", "upc", "upc_ver_uc"))

trip_df <- trip_df %>% replace(is.na(.), 0)


# add ever purchased combos and remove brands that are never purchased. 
trip_df <- left_join(trip_df, hh_brand, by = c("Household_Cd", "brand_code_uc"))
trip_df <- subset(trip_df, combo_purchased == 1)
trip_df <- trip_df[,-c(25)]

trip_df <- trip_df[order(trip_df$Household_Cd, trip_df$week_end),]


fwrite(trip_df, "Data/Bal_Choices_2012.csv", row.names = F)

gc()


# 2013 ------------------------------------------------------------------------

# pull in trips
trip_df <- fread("Data/bal_trips_13.csv")

# set the week end so that it matches the scanner data
trip_df <- trip_df %>% mutate(
  week_end =  ceiling_date(purchase_date, "week", week_start=6)
)

dem_df <- trip_df %>% group_by(Household_Cd) %>% summarize(
  Panel_Year = max(Panel_Year ),
  Household_Income = max(Household_Income),
  Household_Size = max(Household_Size),
  Type_Of_Residence = max(Type_Of_Residence),
  Race = max(Race),
  Fips_State_Cd = max(Fips_State_Cd),
  Fips_County_Cd = max(Fips_County_Cd)
)

# pull in stores
store_df <- fread("Data/Scanner_2013.csv")
store_df <- store_df[,c(1,3:11,17,18)]
store_df <- store_df %>% mutate(
  week_end = as.Date((gsub("(\\d{4})(\\d{2})(\\d{2})$","\\1-\\2-\\3", week_end)))
)

# filter out which trip household bought water and how much they paid. 
bought <- subset(trip_df, buy_water == 1)
bought <- bought[,c(1,10,14:21)]


# Get rid of columns that will be over ridden with merge from trip df with store and bought later
trip_df <- trip_df[,-c(14:20)]

# condense trips and bough df to weekly level 
trip_df <- trip_df %>% group_by(
  Household_Cd,
  week_end
) %>% summarize(
  Panel_Year = head(Panel_Year, 1L),
  Household_Income = max(Household_Income),
  Household_Size = max(Household_Size),
  Type_Of_Residence = max(Type_Of_Residence),
  Race = max(Race),
  Fips_State_Cd = head(Fips_State_Cd, 1L),
  Fips_County_Cd = head(Fips_County_Cd, 1L),
  store_code_uc = max(store_code_uc)
)

# merge for stores that are in the data
trip_df <- left_join(trip_df, store_df, by = c("store_code_uc", "week_end"))
trip_df <- trip_df[,-c(11,12)]

# add in weeks that households did not shop. 
weekends <- sort(unique(store_df$week_end))
all_weeks_df <- tibble(
  Household_Cd = rep(hh_id_bal, each = length(weekends)),
  week_end = rep(weekends, time = length(hh_id_bal))
)

trip_df <- left_join(all_weeks_df, trip_df, by = c("Household_Cd", "week_end"))

trip_dem <- subset(trip_df, !is.na(Household_Income))
trip_nodem <- subset(trip_df, is.na(Household_Income))
trip_nodem <- trip_nodem[,-c(3:9)]

trip_nodem <- left_join(trip_nodem, dem_df, by = "Household_Cd")

trip_df <- rbind(trip_dem, trip_nodem)
trip_df <- trip_df[order(trip_df$Household_Cd, trip_df$week_end),]

# get the subset that didnt fill in 
fill_df <- subset(trip_df, is.na(upc))
trip_df <- subset(trip_df, !is.na(upc))

# remove columns to fill in
fill_df <- fill_df[,c(1:10)]

# condense stores to the county level
county_df <- store_df %>% group_by(fips_state_code, fips_county_code, week_end, upc, upc_ver_uc) %>% summarize(
  brand_code_uc = head(brand_code_uc, 1L),
  brand_descr = head(brand_descr, 1L),
  multi = mean(multi),
  size1_amount = mean(size1_amount),
  unit_price = mean(unit_price),
  total_fl_oz = mean(total_fl_oz),
)%>% ungroup()

rm(store_df)
gc()
# fill in missing values based on the county availability.
fill_df <- left_join(fill_df, county_df, by = c("Fips_State_Cd" = "fips_state_code",
                                                "Fips_County_Cd" = "fips_county_code",
                                                "week_end" = "week_end"
))

fill_df <- subset(fill_df, !is.na(upc))
# add to the original trip data
trip_df <- rbind(trip_df, fill_df)

rm(fill_df,county_df)
gc()

# fill in the information for the actual actions of the household
trip_df <- left_join(trip_df, bought, by = c("Household_Cd", "week_end", "upc", "upc_ver_uc"))

trip_df <- trip_df %>% replace(is.na(.), 0)


# add ever purchased combos and remove brands that are never purchased. 
trip_df <- left_join(trip_df, hh_brand, by = c("Household_Cd", "brand_code_uc"))
trip_df <- subset(trip_df, combo_purchased == 1)
trip_df <- trip_df[,-c(25)]

trip_df <- trip_df[order(trip_df$Household_Cd, trip_df$week_end),]


fwrite(trip_df, "Data/Bal_Choices_2013.csv", row.names = F)

gc()


# 2014 ------------------------------------------------------------------------

# pull in trips
trip_df <- fread("Data/bal_trips_14.csv")

# set the week end so that it matches the scanner data
trip_df <- trip_df %>% mutate(
  week_end =  ceiling_date(purchase_date, "week", week_start=6)
)

dem_df <- trip_df %>% group_by(Household_Cd) %>% summarize(
  Panel_Year = max(Panel_Year ),
  Household_Income = max(Household_Income),
  Household_Size = max(Household_Size),
  Type_Of_Residence = max(Type_Of_Residence),
  Race = max(Race),
  Fips_State_Cd = max(Fips_State_Cd),
  Fips_County_Cd = max(Fips_County_Cd)
)

# pull in stores
store_df <- fread("Data/Scanner_2014.csv")
store_df <- store_df[,c(1,3:11,17,18)]
store_df <- store_df %>% mutate(
  week_end = as.Date((gsub("(\\d{4})(\\d{2})(\\d{2})$","\\1-\\2-\\3", week_end)))
)

# filter out which trip household bought water and how much they paid. 
bought <- subset(trip_df, buy_water == 1)
bought <- bought[,c(1,10,14:21)]


# Get rid of columns that will be over ridden with merge from trip df with store and bought later
trip_df <- trip_df[,-c(14:20)]

# condense trips and bough df to weekly level 
trip_df <- trip_df %>% group_by(
  Household_Cd,
  week_end
) %>% summarize(
  Panel_Year = head(Panel_Year, 1L),
  Household_Income = max(Household_Income),
  Household_Size = max(Household_Size),
  Type_Of_Residence = max(Type_Of_Residence),
  Race = max(Race),
  Fips_State_Cd = head(Fips_State_Cd, 1L),
  Fips_County_Cd = head(Fips_County_Cd, 1L),
  store_code_uc = max(store_code_uc)
)

# merge for stores that are in the data
trip_df <- left_join(trip_df, store_df, by = c("store_code_uc", "week_end"))
trip_df <- trip_df[,-c(11,12)]

# add in weeks that households did not shop. 
weekends <- sort(unique(store_df$week_end))
all_weeks_df <- tibble(
  Household_Cd = rep(hh_id_bal, each = length(weekends)),
  week_end = rep(weekends, time = length(hh_id_bal))
)

trip_df <- left_join(all_weeks_df, trip_df, by = c("Household_Cd", "week_end"))

trip_dem <- subset(trip_df, !is.na(Household_Income))
trip_nodem <- subset(trip_df, is.na(Household_Income))
trip_nodem <- trip_nodem[,-c(3:9)]

trip_nodem <- left_join(trip_nodem, dem_df, by = "Household_Cd")

trip_df <- rbind(trip_dem, trip_nodem)
trip_df <- trip_df[order(trip_df$Household_Cd, trip_df$week_end),]

# get the subset that didnt fill in 
fill_df <- subset(trip_df, is.na(upc))
trip_df <- subset(trip_df, !is.na(upc))

# remove columns to fill in
fill_df <- fill_df[,c(1:10)]

# condense stores to the county level
county_df <- store_df %>% group_by(fips_state_code, fips_county_code, week_end, upc, upc_ver_uc) %>% summarize(
  brand_code_uc = head(brand_code_uc, 1L),
  brand_descr = head(brand_descr, 1L),
  multi = mean(multi),
  size1_amount = mean(size1_amount),
  unit_price = mean(unit_price),
  total_fl_oz = mean(total_fl_oz),
)%>% ungroup()

rm(store_df)
gc()
# fill in missing values based on the county availability.
fill_df <- left_join(fill_df, county_df, by = c("Fips_State_Cd" = "fips_state_code",
                                                "Fips_County_Cd" = "fips_county_code",
                                                "week_end" = "week_end"
))

fill_df <- subset(fill_df, !is.na(upc))
# add to the original trip data
trip_df <- rbind(trip_df, fill_df)

rm(fill_df,county_df)
gc()

# fill in the information for the actual actions of the household
trip_df <- left_join(trip_df, bought, by = c("Household_Cd", "week_end", "upc", "upc_ver_uc"))

trip_df <- trip_df %>% replace(is.na(.), 0)


# add ever purchased combos and remove brands that are never purchased. 
trip_df <- left_join(trip_df, hh_brand, by = c("Household_Cd", "brand_code_uc"))
trip_df <- subset(trip_df, combo_purchased == 1)
trip_df <- trip_df[,-c(25)]

trip_df <- trip_df[order(trip_df$Household_Cd, trip_df$week_end),]


fwrite(trip_df, "Data/Bal_Choices_2014.csv", row.names = F)

gc()


# 2015 ------------------------------------------------------------------------

# pull in trips
trip_df <- fread("Data/bal_trips_15.csv")

# set the week end so that it matches the scanner data
trip_df <- trip_df %>% mutate(
  week_end =  ceiling_date(purchase_date, "week", week_start=6)
)

dem_df <- trip_df %>% group_by(Household_Cd) %>% summarize(
  Panel_Year = max(Panel_Year ),
  Household_Income = max(Household_Income),
  Household_Size = max(Household_Size),
  Type_Of_Residence = max(Type_Of_Residence),
  Race = max(Race),
  Fips_State_Cd = max(Fips_State_Cd),
  Fips_County_Cd = max(Fips_County_Cd)
)

# pull in stores
store_df <- fread("Data/Scanner_2015.csv")
store_df <- store_df[,c(1,3:11,17,18)]
store_df <- store_df %>% mutate(
  week_end = as.Date((gsub("(\\d{4})(\\d{2})(\\d{2})$","\\1-\\2-\\3", week_end)))
)

# filter out which trip household bought water and how much they paid. 
bought <- subset(trip_df, buy_water == 1)
bought <- bought[,c(1,10,14:21)]


# Get rid of columns that will be over ridden with merge from trip df with store and bought later
trip_df <- trip_df[,-c(14:20)]

# condense trips and bough df to weekly level 
trip_df <- trip_df %>% group_by(
  Household_Cd,
  week_end
) %>% summarize(
  Panel_Year = head(Panel_Year, 1L),
  Household_Income = max(Household_Income),
  Household_Size = max(Household_Size),
  Type_Of_Residence = max(Type_Of_Residence),
  Race = max(Race),
  Fips_State_Cd = head(Fips_State_Cd, 1L),
  Fips_County_Cd = head(Fips_County_Cd, 1L),
  store_code_uc = max(store_code_uc)
)

# merge for stores that are in the data
trip_df <- left_join(trip_df, store_df, by = c("store_code_uc", "week_end"))
trip_df <- trip_df[,-c(11,12)]

# add in weeks that households did not shop. 
weekends <- sort(unique(store_df$week_end))
all_weeks_df <- tibble(
  Household_Cd = rep(hh_id_bal, each = length(weekends)),
  week_end = rep(weekends, time = length(hh_id_bal))
)

trip_df <- left_join(all_weeks_df, trip_df, by = c("Household_Cd", "week_end"))

trip_dem <- subset(trip_df, !is.na(Household_Income))
trip_nodem <- subset(trip_df, is.na(Household_Income))
trip_nodem <- trip_nodem[,-c(3:9)]

trip_nodem <- left_join(trip_nodem, dem_df, by = "Household_Cd")

trip_df <- rbind(trip_dem, trip_nodem)
trip_df <- trip_df[order(trip_df$Household_Cd, trip_df$week_end),]

# get the subset that didnt fill in 
fill_df <- subset(trip_df, is.na(upc))
trip_df <- subset(trip_df, !is.na(upc))

# remove columns to fill in
fill_df <- fill_df[,c(1:10)]

# condense stores to the county level
county_df <- store_df %>% group_by(fips_state_code, fips_county_code, week_end, upc, upc_ver_uc) %>% summarize(
  brand_code_uc = head(brand_code_uc, 1L),
  brand_descr = head(brand_descr, 1L),
  multi = mean(multi),
  size1_amount = mean(size1_amount),
  unit_price = mean(unit_price),
  total_fl_oz = mean(total_fl_oz),
)%>% ungroup()

rm(store_df)
gc()
# fill in missing values based on the county availability.
fill_df <- left_join(fill_df, county_df, by = c("Fips_State_Cd" = "fips_state_code",
                                                "Fips_County_Cd" = "fips_county_code",
                                                "week_end" = "week_end"
))

fill_df <- subset(fill_df, !is.na(upc))
# add to the original trip data
trip_df <- rbind(trip_df, fill_df)

rm(fill_df,county_df)
gc()

# fill in the information for the actual actions of the household
trip_df <- left_join(trip_df, bought, by = c("Household_Cd", "week_end", "upc", "upc_ver_uc"))

trip_df <- trip_df %>% replace(is.na(.), 0)


# add ever purchased combos and remove brands that are never purchased. 
trip_df <- left_join(trip_df, hh_brand, by = c("Household_Cd", "brand_code_uc"))
trip_df <- subset(trip_df, combo_purchased == 1)
trip_df <- trip_df[,-c(25)]

trip_df <- trip_df[order(trip_df$Household_Cd, trip_df$week_end),]


fwrite(trip_df, "Data/Bal_Choices_2015.csv", row.names = F)

gc()


# 2016 ------------------------------------------------------------------------

# pull in trips
trip_df <- fread("Data/bal_trips_16.csv")

# set the week end so that it matches the scanner data
trip_df <- trip_df %>% mutate(
  week_end =  ceiling_date(purchase_date, "week", week_start=6)
)

dem_df <- trip_df %>% group_by(Household_Cd) %>% summarize(
  Panel_Year = max(Panel_Year ),
  Household_Income = max(Household_Income),
  Household_Size = max(Household_Size),
  Type_Of_Residence = max(Type_Of_Residence),
  Race = max(Race),
  Fips_State_Cd = max(Fips_State_Cd),
  Fips_County_Cd = max(Fips_County_Cd)
)

# pull in stores
store_df <- fread("Data/Scanner_2016.csv")
store_df <- store_df[,c(1,3:11,17,18)]
store_df <- store_df %>% mutate(
  week_end = as.Date((gsub("(\\d{4})(\\d{2})(\\d{2})$","\\1-\\2-\\3", week_end)))
)

# filter out which trip household bought water and how much they paid. 
bought <- subset(trip_df, buy_water == 1)
bought <- bought[,c(1,10,14:21)]


# Get rid of columns that will be over ridden with merge from trip df with store and bought later
trip_df <- trip_df[,-c(14:20)]

# condense trips and bough df to weekly level 
trip_df <- trip_df %>% group_by(
  Household_Cd,
  week_end
) %>% summarize(
  Panel_Year = head(Panel_Year, 1L),
  Household_Income = max(Household_Income),
  Household_Size = max(Household_Size),
  Type_Of_Residence = max(Type_Of_Residence),
  Race = max(Race),
  Fips_State_Cd = head(Fips_State_Cd, 1L),
  Fips_County_Cd = head(Fips_County_Cd, 1L),
  store_code_uc = max(store_code_uc)
)

# merge for stores that are in the data
trip_df <- left_join(trip_df, store_df, by = c("store_code_uc", "week_end"))
trip_df <- trip_df[,-c(11,12)]

# add in weeks that households did not shop. 
weekends <- sort(unique(store_df$week_end))
all_weeks_df <- tibble(
  Household_Cd = rep(hh_id_bal, each = length(weekends)),
  week_end = rep(weekends, time = length(hh_id_bal))
)

trip_df <- left_join(all_weeks_df, trip_df, by = c("Household_Cd", "week_end"))

trip_dem <- subset(trip_df, !is.na(Household_Income))
trip_nodem <- subset(trip_df, is.na(Household_Income))
trip_nodem <- trip_nodem[,-c(3:9)]

trip_nodem <- left_join(trip_nodem, dem_df, by = "Household_Cd")

trip_df <- rbind(trip_dem, trip_nodem)
trip_df <- trip_df[order(trip_df$Household_Cd, trip_df$week_end),]

# get the subset that didnt fill in 
fill_df <- subset(trip_df, is.na(upc))
trip_df <- subset(trip_df, !is.na(upc))

# remove columns to fill in
fill_df <- fill_df[,c(1:10)]

# condense stores to the county level
county_df <- store_df %>% group_by(fips_state_code, fips_county_code, week_end, upc, upc_ver_uc) %>% summarize(
  brand_code_uc = head(brand_code_uc, 1L),
  brand_descr = head(brand_descr, 1L),
  multi = mean(multi),
  size1_amount = mean(size1_amount),
  unit_price = mean(unit_price),
  total_fl_oz = mean(total_fl_oz),
)%>% ungroup()

rm(store_df)
gc()
# fill in missing values based on the county availability.
fill_df <- left_join(fill_df, county_df, by = c("Fips_State_Cd" = "fips_state_code",
                                                "Fips_County_Cd" = "fips_county_code",
                                                "week_end" = "week_end"
))

fill_df <- subset(fill_df, !is.na(upc))
# add to the original trip data
trip_df <- rbind(trip_df, fill_df)

rm(fill_df,county_df)
gc()

# fill in the information for the actual actions of the household
trip_df <- left_join(trip_df, bought, by = c("Household_Cd", "week_end", "upc", "upc_ver_uc"))

trip_df <- trip_df %>% replace(is.na(.), 0)


# add ever purchased combos and remove brands that are never purchased. 
trip_df <- left_join(trip_df, hh_brand, by = c("Household_Cd", "brand_code_uc"))
trip_df <- subset(trip_df, combo_purchased == 1)
trip_df <- trip_df[,-c(25)]

trip_df <- trip_df[order(trip_df$Household_Cd, trip_df$week_end),]


fwrite(trip_df, "Data/Bal_Choices_2016.csv", row.names = F)

gc()


