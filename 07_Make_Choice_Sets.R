<<<<<<< HEAD
# Combine Choice data frames to create
# brand-size options for step 1 regressions. 

library(pacman)
p_load(tidyverse, data.table, fastDummies,survival, stats, fixest)

# add in hurricane info ---------------------------------------------------------

hur <- fread('Data/Daily_Hurricanes.csv')

hur <- hur %>% mutate(
  fips = str_pad(fips, 5,'left', '0'),
  week_end =  ceiling_date(Date, "week", week_start=6),
  week_end = as.Date(week_end),
  hur_Landfall = ifelse(Landfall == 1 & Land_MaxWind >= 64, 1, 0),
  hur_Threat24 = ifelse(Threat24 == 1 & Pred_Wind_24 >= 64, 1, 0),
  hur_Threat48 = ifelse(Threat48 == 1 & Pred_Wind_48 >= 64, 1, 0),
  hur_Threat72 = ifelse(Threat72 == 1 & Pred_Wind_48 >= 64, 1, 0),
  hur_Threat96 = ifelse(Threat96 == 1 & Pred_Wind_48 >= 64, 1, 0),
  hur_Threat120 = ifelse(Threat120 == 1 & Pred_Wind_48 >= 64, 1, 0),
)

# GET RID OF EXCESS VARIABLES
#hur <- hur[,c(1,3:8,14,22)]

hur <- hur %>% group_by(fips, week_end) %>%
  summarize(
    Landfall = ifelse(sum(hur_Landfall)> 0, 1, 0),
    Threat24 = ifelse(sum(hur_Threat24)>0, 1, 0),
    Threat48 = ifelse(sum(hur_Threat48)>0, 1, 0),
    Threat72 = ifelse(sum(hur_Threat72)>0, 1, 0),
    Threat96 = ifelse(sum(hur_Threat96)>0, 1, 0),
    Threat120 = ifelse(sum(hur_Threat120)>0, 1, 0),
  )

hur <- hur %>% mutate(
  any_threat = ifelse(Threat24+Threat48+Threat72+Threat96+Threat120 >0, 1, 0)
)

landfall_counties <- unique(subset(hur, Landfall == 1)$fips)



# ONLY SAVE DF FOR HOUSEHOLDS THAT EVER PURCHASE at least once-------------

# 2008
df <- fread('Data/Bal_Choices_2008.csv')
df <- df %>% mutate(
  Fips_State_Cd = str_pad(Fips_State_Cd, 2, 'left', '0'),
  Fips_County_Cd = str_pad(Fips_County_Cd, 3, 'left', '0'),
  Fips_State_County = str_c(Fips_State_Cd, Fips_County_Cd, sep = ""),
  Fips_State_County = ifelse(Fips_State_County == 12025, 12086, Fips_State_County),
  week_end = as.Date(week_end)
)

df <- left_join(df, hur, by = c('Fips_State_County' = 'fips', 'week_end'))

df<- subset(df, Fips_State_County %in% landfall_counties)

df_all <- df[,c(1:5,7,10:32)]

gc()

# 2009
df <- fread('Data/Bal_Choices_2009.csv')
df <- df %>% mutate(
  Fips_State_Cd = str_pad(Fips_State_Cd, 2, 'left', '0'),
  Fips_County_Cd = str_pad(Fips_County_Cd, 3, 'left', '0'),
  Fips_State_County = str_c(Fips_State_Cd, Fips_County_Cd, sep = ""),
  Fips_State_County = ifelse(Fips_State_County == 12025, 12086, Fips_State_County),
  week_end = as.Date(week_end)
)

df <- left_join(df, hur, by = c('Fips_State_County' = 'fips', 'week_end'))

df<- subset(df, Fips_State_County %in% landfall_counties)

df <- df[,c(1:5,7,10:32)]


df_all <- rbind(df_all, df)

gc()


# 2010
df <- fread('Data/Bal_Choices_2010.csv')
df <- df %>% mutate(
  Fips_State_Cd = str_pad(Fips_State_Cd, 2, 'left', '0'),
  Fips_County_Cd = str_pad(Fips_County_Cd, 3, 'left', '0'),
  Fips_State_County = str_c(Fips_State_Cd, Fips_County_Cd, sep = ""),
  Fips_State_County = ifelse(Fips_State_County == 12025, 12086, Fips_State_County),
  week_end = as.Date(week_end)
)

df <- left_join(df, hur, by = c('Fips_State_County' = 'fips', 'week_end'))

df<- subset(df, Fips_State_County %in% landfall_counties)

df <- df[,c(1:5,7,10:32)]

df_all <- rbind(df_all, df)

gc()

# 2011
df <- fread('Data/Bal_Choices_2011.csv')
df <- df %>% mutate(
  Fips_State_Cd = str_pad(Fips_State_Cd, 2, 'left', '0'),
  Fips_County_Cd = str_pad(Fips_County_Cd, 3, 'left', '0'),
  Fips_State_County = str_c(Fips_State_Cd, Fips_County_Cd, sep = ""),
  Fips_State_County = ifelse(Fips_State_County == 12025, 12086, Fips_State_County),
  week_end = as.Date(week_end)
)

df <- left_join(df, hur, by = c('Fips_State_County' = 'fips', 'week_end'))

df<- subset(df, Fips_State_County %in% landfall_counties)

df <- df[,c(1:5,7,10:32)]

df_all <- rbind(df_all, df)

gc()


# 2012
df <- fread('Data/Bal_Choices_2012.csv')
df <- df %>% mutate(
  Fips_State_Cd = str_pad(Fips_State_Cd, 2, 'left', '0'),
  Fips_County_Cd = str_pad(Fips_County_Cd, 3, 'left', '0'),
  Fips_State_County = str_c(Fips_State_Cd, Fips_County_Cd, sep = ""),
  Fips_State_County = ifelse(Fips_State_County == 12025, 12086, Fips_State_County),
  week_end = as.Date(week_end)
)

df <- left_join(df, hur, by = c('Fips_State_County' = 'fips', 'week_end'))

df<- subset(df, Fips_State_County %in% landfall_counties)

df <- df[,c(1:5,7,10:32)]

df_all <- rbind(df_all, df)

gc()

# 2013
df <- fread('Data/Bal_Choices_2013.csv')
df <- df %>% mutate(
  Fips_State_Cd = str_pad(Fips_State_Cd, 2, 'left', '0'),
  Fips_County_Cd = str_pad(Fips_County_Cd, 3, 'left', '0'),
  Fips_State_County = str_c(Fips_State_Cd, Fips_County_Cd, sep = ""),
  Fips_State_County = ifelse(Fips_State_County == 12025, 12086, Fips_State_County),
  week_end = as.Date(week_end)
)

df <- left_join(df, hur, by = c('Fips_State_County' = 'fips', 'week_end'))

df<- subset(df, Fips_State_County %in% landfall_counties)

df <- df[,c(1:5,7,10:32)]

df_all <- rbind(df_all, df)

gc()

# 2014
df <- fread('Data/Bal_Choices_2014.csv')
df <- df %>% mutate(
  Fips_State_Cd = str_pad(Fips_State_Cd, 2, 'left', '0'),
  Fips_County_Cd = str_pad(Fips_County_Cd, 3, 'left', '0'),
  Fips_State_County = str_c(Fips_State_Cd, Fips_County_Cd, sep = ""),
  Fips_State_County = ifelse(Fips_State_County == 12025, 12086, Fips_State_County),
  week_end = as.Date(week_end)
)

df <- left_join(df, hur, by = c('Fips_State_County' = 'fips', 'week_end'))

df<- subset(df, Fips_State_County %in% landfall_counties)

df <- df[,c(1:5,7,10:32)]

df_all <- rbind(df_all, df)

gc()

# 2015
df <- fread('Data/Bal_Choices_2015.csv')
df <- df %>% mutate(
  Fips_State_Cd = str_pad(Fips_State_Cd, 2, 'left', '0'),
  Fips_County_Cd = str_pad(Fips_County_Cd, 3, 'left', '0'),
  Fips_State_County = str_c(Fips_State_Cd, Fips_County_Cd, sep = ""),
  Fips_State_County = ifelse(Fips_State_County == 12025, 12086, Fips_State_County),
  week_end = as.Date(week_end)
)

df <- left_join(df, hur, by = c('Fips_State_County' = 'fips', 'week_end'))

df<- subset(df, Fips_State_County %in% landfall_counties)

df <- df[,c(1:5,7,10:32)]

df_all <- rbind(df_all, df)

gc()

# 2016
df <- fread('Data/Bal_Choices_2016.csv')
df <- df %>% mutate(
  Fips_State_Cd = str_pad(Fips_State_Cd, 2, 'left', '0'),
  Fips_County_Cd = str_pad(Fips_County_Cd, 3, 'left', '0'),
  Fips_State_County = str_c(Fips_State_Cd, Fips_County_Cd, sep = ""),
  Fips_State_County = ifelse(Fips_State_County == 12025, 12086, Fips_State_County),
  week_end = as.Date(week_end)
)

df <- left_join(df, hur, by = c('Fips_State_County' = 'fips', 'week_end'))

df<- subset(df, Fips_State_County %in% landfall_counties)

df <- df[,c(1:5,7,10:32)]

df_all <- rbind(df_all, df)

df <- df_all
rm(df_all)
gc()


# further filter households if needed ------------------------------------------

# 2151 HH

purchases <- subset(df, quantity > 0)

# number of unique housholds that ever purchase
length(unique(purchases$Household_Cd))
# 1627


# remove households that never purchase water
df <- df %>% subset(Household_Cd %in% purchases$Household_Cd)
#  1627

# remove too many purhcases
# build test df of 10 HH that purchase very frequently
hh_df <- df %>% group_by(Household_Cd,week_end)%>% 
  summarize(
    total_q = sum(quantity)
  )

q_df <- hh_df %>% group_by(total_q) %>%
  summarize(
    count = n()
  )

hh_df <- hh_df %>% group_by(Household_Cd)%>%summarize(
  max_week = max(total_q)
)




summary(hh_df$max_week)
ub <- mean(hh_df$max_week)+3*sd(hh_df$max_week)
hh_df <- subset(hh_df, max_week <= ub)
# 1593 HH meets requirements

df <- df %>% subset(Household_Cd %in% hh_df$Household_Cd)
gc()


# remove households that dbuy water enough
purch_HH <- purchases %>% group_by(Household_Cd) %>% summarise(
  count = n()
)

summary(purch_HH$count)
#468weeks in 9 years

# limit to households that purchase every other year or more
purch_HH <- subset(purch_HH, count >= 4)
summary(purch_HH$count)
# 1019 households
# min 4, 1q = 6, 2q = 11, 3q = 26, max = 428


# Pull in House size data and match. 

SqFtDf <- fread("Data/Housing Sales Data.csv")

SqFtDf <- SqFtDf %>% mutate(
  fips = str_pad(county_fips, 5, 'left', '0'),
  year = as.integer(str_sub(month_date_yyyymm, start = 1, end = 4)),
  state_fips = str_sub(fips, start = 1, end = 2)
)

States <- c('01', '12', '13', '22', '28','37', '45','48')

SqFtDf <- subset(SqFtDf, year == 2016 & state_fips %in% States )

SqFtDf <- SqFtDf[, c("fips", "year", "median_square_feet")]
SqFtDf <- na.omit(SqFtDf)


SqFtDf <- SqFtDf %>% group_by(fips) %>%
  summarize(median_square_feet = mean(median_square_feet))

summary(SqFtDf$median_square_feet)
# min = 1118, 1771, 1915, 2115, Max = 8349
 
df <- left_join(df, SqFtDf, by = c("Fips_State_County" = "fips"))
summary(df$median_square_feet)
# min = 1375, 1735, 1925, 2317, 3098 = max

# Pull in county income and match. 

Income <- fread("Data/2010 County Income.csv")

library(janitor)
Income <- clean_names(Income)

Income <- Income %>% mutate(
  state_fips = str_pad(state_fips, 2, "left", "0"),
  county_fips = str_pad(county_fips, 3, "left", "0"),
  fips = str_c(state_fips, county_fips),
  median_household_income = as.numeric(median_household_income)
)

Income <- subset(Income,state_fips %in% States )

Income <- Income[, c("fips", "median_household_income")]
summary(Income$median_household_income)
# min = 21,611; 33211; 37540; 43465; 81629 = max

df <- left_join(df, Income, by = c("Fips_State_County" = "fips"))
summary(df$median_household_income)
# min = 24615, 42628, 46500, 50437, 76758 = max


#  958 meet purchase requirement

df <- subset(df, Household_Cd %in% purch_HH$Household_Cd)
#  958 left
gc()

#check
df <- df %>% mutate(
  Large_Family = ifelse(Household_Size >= 5, 1, 0),
  Nonwhite = ifelse(Race == 1, 0, 1),
  Annual_Income_Less_30k = ifelse(Household_Income <= 15, 1, 0)
)

df <- df %>% mutate(
  simple_q = ifelse(quantity > 4, 4, quantity),
  tfl_pur = round(total_fl_oz*quantity,2)
)

df <- df %>% mutate(
  Purchase_Made = ifelse(quantity >0, 1, 0)
)


summary(df$Annual_Income_Less_30k)
summary(df$Household_Size)
sd(df$Household_Size)


purchases = subset(df, df$quantity > 0)
summary(purchases$unit_price)
sd(purchases$unit_price)
summary(purchases$total_fl_oz)
sd(purchases$total_fl_oz)
summary(purchases$quantity)
sd(purchases$quantity)


brand_df <- purchases %>% group_by(Household_Cd) %>% summarise(
  brands = length(unique(brand_descr))
)

summary(brand_df$brands)
sd(brand_df$brands)

store_df <- purchases %>% group_by(Household_Cd) %>% summarise(
  stores = length(unique(store_code_uc))
)

summary(store_df$stores)
sd(store_df$stores)


# figure out most frequently purchased sizes. 

# bottle size
size_df <- purchases %>% group_by(total_fl_oz
                                  #, quantity
) %>% summarise(
  count = n()
)%>%ungroup()

size_df <- size_df %>% mutate(
  percent = round(count/sum(count)*100, 4)
)


size_df <- size_df[order(-size_df$count),]

max_sizes <- size_df$total_fl_oz[1:4]
# 101.4, 405.6, 96.0, 128.0
max_sizes <- sort(max_sizes)

cuts <- c(-Inf, max_sizes[-1]-diff(max_sizes)/2, Inf)

df <- df %>% mutate(
  tfl_loc = cut(total_fl_oz, breaks=cuts, labels=max_sizes),
  tfl_loc = as.double(tfl_loc)
)

df <- df %>% mutate(
  tfl_bin = ifelse(tfl_loc==1, 96.0, ifelse(
    tfl_loc==2, 101.4, ifelse(
      tfl_loc==3, 128.0, 405.6 
    )
  ))
)


brand_df <- df %>% group_by(brand_descr) %>% summarise(
  count = n()
)

brand_df <- brand_df %>% mutate(
  percent = round(count/sum(count), 4)*100
)

brand_df <- brand_df[order(-brand_df$count),]
max_brand <- brand_df$brand_descr[1:8]

df <- df %>% mutate(
  brand_descr_short = ifelse(brand_descr %in% max_brand, brand_descr, "other")
)

rm(purch_HH, purchases, size_df, brand_df, hh_df, hur, q_df, trips_df)
gc()


# add in options for households to purchase additional size combinations. 

sub_96_1 <- subset(df, tfl_bin == 96.0)
sub_96_1 <- sub_96_1 %>% mutate(
  Purchase_Made = ifelse(quantity == 1, 1, 0)
)

sub_96_2 <- subset(df, tfl_bin == 96.0)
sub_96_2 <- sub_96_2 %>% mutate(
  tfl_bin = tfl_bin*2,
  unit_price = unit_price*2,
  Purchase_Made = ifelse(quantity == 2, 1, 0)
)


sub_96_3 <- subset(df, tfl_bin == 96.0)
sub_96_3 <- sub_96_3 %>% mutate(
  tfl_bin = tfl_bin*3,
  unit_price = unit_price*3,
  Purchase_Made = ifelse(quantity == 3, 1, 0)
)

sub_96_4 <- subset(df, tfl_bin == 96.0)
sub_96_4 <- sub_96_4 %>% mutate(
  tfl_bin = tfl_bin*4,
  unit_price = unit_price*4,
  Purchase_Made = ifelse(quantity >= 4, 1, 0)
)


# 101.4
sub_101_1 <- subset(df, tfl_bin == 101.4)
sub_101_1 <- sub_101_1 %>% mutate(
  Purchase_Made = ifelse(quantity == 1, 1, 0)
)

sub_101_2 <- subset(df, tfl_bin == 101.4)
sub_101_2 <- sub_101_2 %>% mutate(
  tfl_bin = tfl_bin*2,
  unit_price = unit_price*2,
  Purchase_Made = ifelse(quantity == 2, 1, 0)
)


sub_101_3 <- subset(df, tfl_bin == 101.4)
sub_101_3 <- sub_101_3 %>% mutate(
  tfl_bin = tfl_bin*3,
  unit_price = unit_price*3,
  Purchase_Made = ifelse(quantity == 3, 1, 0)
)


sub_101_4 <- subset(df, tfl_bin == 101.4)
sub_101_4 <- sub_101_4 %>% mutate(
  tfl_bin = tfl_bin*4,
  unit_price = unit_price*4,
  Purchase_Made = ifelse(quantity >= 4, 1, 0)
)





# 128
sub_128_1 <- subset(df, tfl_bin == 128.0)
sub_128_1 <- sub_128_1 %>% mutate(
  Purchase_Made = ifelse(quantity == 1, 1, 0)
)

sub_128_2 <- subset(df, tfl_bin == 128.0)
sub_128_2 <- sub_128_2 %>% mutate(
  tfl_bin = tfl_bin*2,
  unit_price = unit_price*2,
  Purchase_Made = ifelse(quantity == 2, 1, 0)
)


sub_128_3 <- subset(df, tfl_bin == 128.0)
sub_128_3 <- sub_128_3 %>% mutate(
  tfl_bin = tfl_bin*3,
  unit_price = unit_price*3,
  Purchase_Made = ifelse(quantity == 3, 1, 0)
)

sub_128_4 <- subset(df, tfl_bin == 128.0)
sub_128_4 <- sub_128_4 %>% mutate(
  tfl_bin = tfl_bin*4,
  unit_price = unit_price*4,
  Purchase_Made = ifelse(quantity >= 4, 1, 0)
)



# 405
sub_405_1 <- subset(df, tfl_bin == 405.6)
sub_405_1 <- sub_405_1 %>% mutate(
  Purchase_Made = ifelse(quantity == 1, 1, 0)
)

sub_405_2 <- subset(df, tfl_bin == 405.6)
sub_405_2 <- sub_405_2 %>% mutate(
  tfl_bin = tfl_bin*2,
  unit_price = unit_price*2,
  Purchase_Made = ifelse(quantity == 2, 1, 0)
)


sub_405_3 <- subset(df, tfl_bin == 405.6)
sub_405_3 <- sub_405_3 %>% mutate(
  tfl_bin = tfl_bin*3,
  unit_price = unit_price*3,
  Purchase_Made = ifelse(quantity == 3, 1, 0)
)

sub_405_4 <- subset(df, tfl_bin == 405.6)
sub_405_4 <- sub_405_4 %>% mutate(
  tfl_bin = tfl_bin*4,
  unit_price = unit_price*4,
  Purchase_Made = ifelse(quantity >= 4, 1, 0)
)



df <- rbind(sub_96_1, sub_96_2)
df <- rbind(df, sub_96_3)
df <- rbind(df, sub_96_4)
gc()
df <- rbind(df, sub_101_1)
df <- rbind(df, sub_101_2)
df <- rbind(df, sub_101_3)
gc()
df <- rbind(df, sub_101_4)
df <- rbind(df, sub_128_1)
df <- rbind(df, sub_128_2)
gc()
df <- rbind(df, sub_128_3)
df <- rbind(df, sub_128_4)
df <- rbind(df, sub_405_1)
gc()
df <- rbind(df, sub_405_2)
df <- rbind(df, sub_405_3)
df <- rbind(df, sub_405_4)
gc()
rm(sub_96_1, sub_96_2, sub_96_3, sub_101_1, sub_101_2, sub_101_3,
   sub_128_1, sub_128_2, sub_128_3, sub_405_1, sub_405_2, sub_405_3,
   sub_96_4, sub_101_4, sub_128_4, sub_405_4)
gc()

# save data for step 1 logits -------------------------------------------------

# Subset data by median household size in county

hh_small <- unique(subset(df, median_square_feet <= 1735)$Household_Cd)
hh_medium <- unique(subset(df, median_square_feet > 1735 & median_square_feet <= 1925)$Household_Cd)
hh_large <- unique(subset(df, median_square_feet > 1925 & median_square_feet <= 2317)$Household_Cd)
hh_xlarge <- unique(subset(df, median_square_feet > 2317)$Household_Cd)


df <- df %>% mutate(
  sq_ft_group = ifelse(median_square_feet <= 1735, 1,
                          ifelse(median_square_feet > 1735 & median_square_feet <= 1925, 2,
                                 ifelse(median_square_feet > 1925 & median_square_feet <= 2317,3, 4)))
)

fwrite(df, "Data/Step1_Bal_DF.csv", row.names = F)
=======
# Combine Choice data frames to create
# brand-size options for step 1 regressions. 

library(pacman)
p_load(tidyverse, data.table, fastDummies,survival, stats, fixest)

# add in hurricane info ---------------------------------------------------------

hur <- fread('Data/Daily_Hurricanes.csv')

hur <- hur %>% mutate(
  fips = str_pad(fips, 5,'left', '0'),
  week_end =  ceiling_date(Date, "week", week_start=6),
  week_end = as.Date(week_end),
  hur_Landfall = ifelse(Landfall == 1 & Land_MaxWind >= 64, 1, 0),
  hur_Threat24 = ifelse(Threat24 == 1 & Pred_Wind_24 >= 64, 1, 0),
  hur_Threat48 = ifelse(Threat48 == 1 & Pred_Wind_48 >= 64, 1, 0),
  hur_Threat72 = ifelse(Threat72 == 1 & Pred_Wind_48 >= 64, 1, 0),
  hur_Threat96 = ifelse(Threat96 == 1 & Pred_Wind_48 >= 64, 1, 0),
  hur_Threat120 = ifelse(Threat120 == 1 & Pred_Wind_48 >= 64, 1, 0),
)

# GET RID OF EXCESS VARIABLES
#hur <- hur[,c(1,3:8,14,22)]

hur <- hur %>% group_by(fips, week_end) %>%
  summarize(
    Landfall = ifelse(sum(hur_Landfall)> 0, 1, 0),
    Threat24 = ifelse(sum(hur_Threat24)>0, 1, 0),
    Threat48 = ifelse(sum(hur_Threat48)>0, 1, 0),
    Threat72 = ifelse(sum(hur_Threat72)>0, 1, 0),
    Threat96 = ifelse(sum(hur_Threat96)>0, 1, 0),
    Threat120 = ifelse(sum(hur_Threat120)>0, 1, 0),
  )

hur <- hur %>% mutate(
  any_threat = ifelse(Threat24+Threat48+Threat72+Threat96+Threat120 >0, 1, 0)
)

landfall_counties <- unique(subset(hur, Landfall == 1)$fips)



# ONLY SAVE DF FOR HOUSEHOLDS THAT EVER PURCHASE at least once-------------

# 2008
df <- fread('Data/Bal_Choices_2008.csv')
df <- df %>% mutate(
  Fips_State_Cd = str_pad(Fips_State_Cd, 2, 'left', '0'),
  Fips_County_Cd = str_pad(Fips_County_Cd, 3, 'left', '0'),
  Fips_State_County = str_c(Fips_State_Cd, Fips_County_Cd, sep = ""),
  Fips_State_County = ifelse(Fips_State_County == 12025, 12086, Fips_State_County),
  week_end = as.Date(week_end)
)

df <- left_join(df, hur, by = c('Fips_State_County' = 'fips', 'week_end'))

df<- subset(df, Fips_State_County %in% landfall_counties)

df_all <- df[,c(1:5,7,10:32)]

gc()

# 2009
df <- fread('Data/Bal_Choices_2009.csv')
df <- df %>% mutate(
  Fips_State_Cd = str_pad(Fips_State_Cd, 2, 'left', '0'),
  Fips_County_Cd = str_pad(Fips_County_Cd, 3, 'left', '0'),
  Fips_State_County = str_c(Fips_State_Cd, Fips_County_Cd, sep = ""),
  Fips_State_County = ifelse(Fips_State_County == 12025, 12086, Fips_State_County),
  week_end = as.Date(week_end)
)

df <- left_join(df, hur, by = c('Fips_State_County' = 'fips', 'week_end'))

df<- subset(df, Fips_State_County %in% landfall_counties)

df <- df[,c(1:5,7,10:32)]


df_all <- rbind(df_all, df)

gc()


# 2010
df <- fread('Data/Bal_Choices_2010.csv')
df <- df %>% mutate(
  Fips_State_Cd = str_pad(Fips_State_Cd, 2, 'left', '0'),
  Fips_County_Cd = str_pad(Fips_County_Cd, 3, 'left', '0'),
  Fips_State_County = str_c(Fips_State_Cd, Fips_County_Cd, sep = ""),
  Fips_State_County = ifelse(Fips_State_County == 12025, 12086, Fips_State_County),
  week_end = as.Date(week_end)
)

df <- left_join(df, hur, by = c('Fips_State_County' = 'fips', 'week_end'))

df<- subset(df, Fips_State_County %in% landfall_counties)

df <- df[,c(1:5,7,10:32)]

df_all <- rbind(df_all, df)

gc()

# 2011
df <- fread('Data/Bal_Choices_2011.csv')
df <- df %>% mutate(
  Fips_State_Cd = str_pad(Fips_State_Cd, 2, 'left', '0'),
  Fips_County_Cd = str_pad(Fips_County_Cd, 3, 'left', '0'),
  Fips_State_County = str_c(Fips_State_Cd, Fips_County_Cd, sep = ""),
  Fips_State_County = ifelse(Fips_State_County == 12025, 12086, Fips_State_County),
  week_end = as.Date(week_end)
)

df <- left_join(df, hur, by = c('Fips_State_County' = 'fips', 'week_end'))

df<- subset(df, Fips_State_County %in% landfall_counties)

df <- df[,c(1:5,7,10:32)]

df_all <- rbind(df_all, df)

gc()


# 2012
df <- fread('Data/Bal_Choices_2012.csv')
df <- df %>% mutate(
  Fips_State_Cd = str_pad(Fips_State_Cd, 2, 'left', '0'),
  Fips_County_Cd = str_pad(Fips_County_Cd, 3, 'left', '0'),
  Fips_State_County = str_c(Fips_State_Cd, Fips_County_Cd, sep = ""),
  Fips_State_County = ifelse(Fips_State_County == 12025, 12086, Fips_State_County),
  week_end = as.Date(week_end)
)

df <- left_join(df, hur, by = c('Fips_State_County' = 'fips', 'week_end'))

df<- subset(df, Fips_State_County %in% landfall_counties)

df <- df[,c(1:5,7,10:32)]

df_all <- rbind(df_all, df)

gc()

# 2013
df <- fread('Data/Bal_Choices_2013.csv')
df <- df %>% mutate(
  Fips_State_Cd = str_pad(Fips_State_Cd, 2, 'left', '0'),
  Fips_County_Cd = str_pad(Fips_County_Cd, 3, 'left', '0'),
  Fips_State_County = str_c(Fips_State_Cd, Fips_County_Cd, sep = ""),
  Fips_State_County = ifelse(Fips_State_County == 12025, 12086, Fips_State_County),
  week_end = as.Date(week_end)
)

df <- left_join(df, hur, by = c('Fips_State_County' = 'fips', 'week_end'))

df<- subset(df, Fips_State_County %in% landfall_counties)

df <- df[,c(1:5,7,10:32)]

df_all <- rbind(df_all, df)

gc()

# 2014
df <- fread('Data/Bal_Choices_2014.csv')
df <- df %>% mutate(
  Fips_State_Cd = str_pad(Fips_State_Cd, 2, 'left', '0'),
  Fips_County_Cd = str_pad(Fips_County_Cd, 3, 'left', '0'),
  Fips_State_County = str_c(Fips_State_Cd, Fips_County_Cd, sep = ""),
  Fips_State_County = ifelse(Fips_State_County == 12025, 12086, Fips_State_County),
  week_end = as.Date(week_end)
)

df <- left_join(df, hur, by = c('Fips_State_County' = 'fips', 'week_end'))

df<- subset(df, Fips_State_County %in% landfall_counties)

df <- df[,c(1:5,7,10:32)]

df_all <- rbind(df_all, df)

gc()

# 2015
df <- fread('Data/Bal_Choices_2015.csv')
df <- df %>% mutate(
  Fips_State_Cd = str_pad(Fips_State_Cd, 2, 'left', '0'),
  Fips_County_Cd = str_pad(Fips_County_Cd, 3, 'left', '0'),
  Fips_State_County = str_c(Fips_State_Cd, Fips_County_Cd, sep = ""),
  Fips_State_County = ifelse(Fips_State_County == 12025, 12086, Fips_State_County),
  week_end = as.Date(week_end)
)

df <- left_join(df, hur, by = c('Fips_State_County' = 'fips', 'week_end'))

df<- subset(df, Fips_State_County %in% landfall_counties)

df <- df[,c(1:5,7,10:32)]

df_all <- rbind(df_all, df)

gc()

# 2016
df <- fread('Data/Bal_Choices_2016.csv')
df <- df %>% mutate(
  Fips_State_Cd = str_pad(Fips_State_Cd, 2, 'left', '0'),
  Fips_County_Cd = str_pad(Fips_County_Cd, 3, 'left', '0'),
  Fips_State_County = str_c(Fips_State_Cd, Fips_County_Cd, sep = ""),
  Fips_State_County = ifelse(Fips_State_County == 12025, 12086, Fips_State_County),
  week_end = as.Date(week_end)
)

df <- left_join(df, hur, by = c('Fips_State_County' = 'fips', 'week_end'))

df<- subset(df, Fips_State_County %in% landfall_counties)

df <- df[,c(1:5,7,10:32)]

df_all <- rbind(df_all, df)

df <- df_all
rm(df_all)
gc()


# further filter households if needed ------------------------------------------

# 2151 HH

purchases <- subset(df, quantity > 0)

# number of unique housholds that ever purchase
length(unique(purchases$Household_Cd))
# 1627


# remove households that never purchase water
df <- df %>% subset(Household_Cd %in% purchases$Household_Cd)
#  1627

# remove too many purhcases
# build test df of 10 HH that purchase very frequently
hh_df <- df %>% group_by(Household_Cd,week_end)%>% 
  summarize(
    total_q = sum(quantity)
  )

q_df <- hh_df %>% group_by(total_q) %>%
  summarize(
    count = n()
  )

hh_df <- hh_df %>% group_by(Household_Cd)%>%summarize(
  max_week = max(total_q)
)




summary(hh_df$max_week)
ub <- mean(hh_df$max_week)+3*sd(hh_df$max_week)
hh_df <- subset(hh_df, max_week <= ub)
# 1593 HH meets requirements

df <- df %>% subset(Household_Cd %in% hh_df$Household_Cd)
gc()


# remove households that dbuy water enough
purch_HH <- purchases %>% group_by(Household_Cd) %>% summarise(
  count = n()
)

summary(purch_HH$count)
#468weeks in 9 years

# limit to households that purchase every other year or more
purch_HH <- subset(purch_HH, count >= 4)
summary(purch_HH$count)
# 1019 households
# min 4, 1q = 6, 2q = 11, 3q = 26, max = 428


# Pull in House size data and match. 

SqFtDf <- fread("Data/Housing Sales Data.csv")

SqFtDf <- SqFtDf %>% mutate(
  fips = str_pad(county_fips, 5, 'left', '0'),
  year = as.integer(str_sub(month_date_yyyymm, start = 1, end = 4)),
  state_fips = str_sub(fips, start = 1, end = 2)
)

States <- c('01', '12', '13', '22', '28','37', '45','48')

SqFtDf <- subset(SqFtDf, year == 2016 & state_fips %in% States )

SqFtDf <- SqFtDf[, c("fips", "year", "median_square_feet")]
SqFtDf <- na.omit(SqFtDf)


SqFtDf <- SqFtDf %>% group_by(fips) %>%
  summarize(median_square_feet = mean(median_square_feet))

summary(SqFtDf$median_square_feet)
# min = 1118, 1771, 1915, 2115, Max = 8349
 
df <- left_join(df, SqFtDf, by = c("Fips_State_County" = "fips"))
summary(df$median_square_feet)
# min = 1375, 1735, 1925, 2317, 3098 = max

# Pull in county income and match. 

Income <- fread("Data/2010 County Income.csv")

library(janitor)
Income <- clean_names(Income)

Income <- Income %>% mutate(
  state_fips = str_pad(state_fips, 2, "left", "0"),
  county_fips = str_pad(county_fips, 3, "left", "0"),
  fips = str_c(state_fips, county_fips),
  median_household_income = as.numeric(median_household_income)
)

Income <- subset(Income,state_fips %in% States )

Income <- Income[, c("fips", "median_household_income")]
summary(Income$median_household_income)
# min = 21,611; 33211; 37540; 43465; 81629 = max

df <- left_join(df, Income, by = c("Fips_State_County" = "fips"))
summary(df$median_household_income)
# min = 24615, 42628, 46500, 50437, 76758 = max


#  958 meet purchase requirement

df <- subset(df, Household_Cd %in% purch_HH$Household_Cd)
#  958 left
gc()

#check
df <- df %>% mutate(
  Large_Family = ifelse(Household_Size >= 5, 1, 0),
  Nonwhite = ifelse(Race == 1, 0, 1),
  Annual_Income_Less_30k = ifelse(Household_Income <= 15, 1, 0)
)

df <- df %>% mutate(
  simple_q = ifelse(quantity > 4, 4, quantity),
  tfl_pur = round(total_fl_oz*quantity,2)
)

df <- df %>% mutate(
  Purchase_Made = ifelse(quantity >0, 1, 0)
)


summary(df$Annual_Income_Less_30k)
summary(df$Household_Size)
sd(df$Household_Size)


purchases = subset(df, df$quantity > 0)
summary(purchases$unit_price)
sd(purchases$unit_price)
summary(purchases$total_fl_oz)
sd(purchases$total_fl_oz)
summary(purchases$quantity)
sd(purchases$quantity)


brand_df <- purchases %>% group_by(Household_Cd) %>% summarise(
  brands = length(unique(brand_descr))
)

summary(brand_df$brands)
sd(brand_df$brands)

store_df <- purchases %>% group_by(Household_Cd) %>% summarise(
  stores = length(unique(store_code_uc))
)

summary(store_df$stores)
sd(store_df$stores)


# figure out most frequently purchased sizes. 

# bottle size
size_df <- purchases %>% group_by(total_fl_oz
                                  #, quantity
) %>% summarise(
  count = n()
)%>%ungroup()

size_df <- size_df %>% mutate(
  percent = round(count/sum(count)*100, 4)
)


size_df <- size_df[order(-size_df$count),]

max_sizes <- size_df$total_fl_oz[1:4]
# 101.4, 405.6, 96.0, 128.0
max_sizes <- sort(max_sizes)

cuts <- c(-Inf, max_sizes[-1]-diff(max_sizes)/2, Inf)

df <- df %>% mutate(
  tfl_loc = cut(total_fl_oz, breaks=cuts, labels=max_sizes),
  tfl_loc = as.double(tfl_loc)
)

df <- df %>% mutate(
  tfl_bin = ifelse(tfl_loc==1, 96.0, ifelse(
    tfl_loc==2, 101.4, ifelse(
      tfl_loc==3, 128.0, 405.6 
    )
  ))
)


brand_df <- df %>% group_by(brand_descr) %>% summarise(
  count = n()
)

brand_df <- brand_df %>% mutate(
  percent = round(count/sum(count), 4)*100
)

brand_df <- brand_df[order(-brand_df$count),]
max_brand <- brand_df$brand_descr[1:8]

df <- df %>% mutate(
  brand_descr_short = ifelse(brand_descr %in% max_brand, brand_descr, "other")
)

rm(purch_HH, purchases, size_df, brand_df, hh_df, hur, q_df, trips_df)
gc()


# add in options for households to purchase additional size combinations. 

sub_96_1 <- subset(df, tfl_bin == 96.0)
sub_96_1 <- sub_96_1 %>% mutate(
  Purchase_Made = ifelse(quantity == 1, 1, 0)
)

sub_96_2 <- subset(df, tfl_bin == 96.0)
sub_96_2 <- sub_96_2 %>% mutate(
  tfl_bin = tfl_bin*2,
  unit_price = unit_price*2,
  Purchase_Made = ifelse(quantity == 2, 1, 0)
)


sub_96_3 <- subset(df, tfl_bin == 96.0)
sub_96_3 <- sub_96_3 %>% mutate(
  tfl_bin = tfl_bin*3,
  unit_price = unit_price*3,
  Purchase_Made = ifelse(quantity == 3, 1, 0)
)

sub_96_4 <- subset(df, tfl_bin == 96.0)
sub_96_4 <- sub_96_4 %>% mutate(
  tfl_bin = tfl_bin*4,
  unit_price = unit_price*4,
  Purchase_Made = ifelse(quantity >= 4, 1, 0)
)


# 101.4
sub_101_1 <- subset(df, tfl_bin == 101.4)
sub_101_1 <- sub_101_1 %>% mutate(
  Purchase_Made = ifelse(quantity == 1, 1, 0)
)

sub_101_2 <- subset(df, tfl_bin == 101.4)
sub_101_2 <- sub_101_2 %>% mutate(
  tfl_bin = tfl_bin*2,
  unit_price = unit_price*2,
  Purchase_Made = ifelse(quantity == 2, 1, 0)
)


sub_101_3 <- subset(df, tfl_bin == 101.4)
sub_101_3 <- sub_101_3 %>% mutate(
  tfl_bin = tfl_bin*3,
  unit_price = unit_price*3,
  Purchase_Made = ifelse(quantity == 3, 1, 0)
)


sub_101_4 <- subset(df, tfl_bin == 101.4)
sub_101_4 <- sub_101_4 %>% mutate(
  tfl_bin = tfl_bin*4,
  unit_price = unit_price*4,
  Purchase_Made = ifelse(quantity >= 4, 1, 0)
)





# 128
sub_128_1 <- subset(df, tfl_bin == 128.0)
sub_128_1 <- sub_128_1 %>% mutate(
  Purchase_Made = ifelse(quantity == 1, 1, 0)
)

sub_128_2 <- subset(df, tfl_bin == 128.0)
sub_128_2 <- sub_128_2 %>% mutate(
  tfl_bin = tfl_bin*2,
  unit_price = unit_price*2,
  Purchase_Made = ifelse(quantity == 2, 1, 0)
)


sub_128_3 <- subset(df, tfl_bin == 128.0)
sub_128_3 <- sub_128_3 %>% mutate(
  tfl_bin = tfl_bin*3,
  unit_price = unit_price*3,
  Purchase_Made = ifelse(quantity == 3, 1, 0)
)

sub_128_4 <- subset(df, tfl_bin == 128.0)
sub_128_4 <- sub_128_4 %>% mutate(
  tfl_bin = tfl_bin*4,
  unit_price = unit_price*4,
  Purchase_Made = ifelse(quantity >= 4, 1, 0)
)



# 405
sub_405_1 <- subset(df, tfl_bin == 405.6)
sub_405_1 <- sub_405_1 %>% mutate(
  Purchase_Made = ifelse(quantity == 1, 1, 0)
)

sub_405_2 <- subset(df, tfl_bin == 405.6)
sub_405_2 <- sub_405_2 %>% mutate(
  tfl_bin = tfl_bin*2,
  unit_price = unit_price*2,
  Purchase_Made = ifelse(quantity == 2, 1, 0)
)


sub_405_3 <- subset(df, tfl_bin == 405.6)
sub_405_3 <- sub_405_3 %>% mutate(
  tfl_bin = tfl_bin*3,
  unit_price = unit_price*3,
  Purchase_Made = ifelse(quantity == 3, 1, 0)
)

sub_405_4 <- subset(df, tfl_bin == 405.6)
sub_405_4 <- sub_405_4 %>% mutate(
  tfl_bin = tfl_bin*4,
  unit_price = unit_price*4,
  Purchase_Made = ifelse(quantity >= 4, 1, 0)
)



df <- rbind(sub_96_1, sub_96_2)
df <- rbind(df, sub_96_3)
df <- rbind(df, sub_96_4)
gc()
df <- rbind(df, sub_101_1)
df <- rbind(df, sub_101_2)
df <- rbind(df, sub_101_3)
gc()
df <- rbind(df, sub_101_4)
df <- rbind(df, sub_128_1)
df <- rbind(df, sub_128_2)
gc()
df <- rbind(df, sub_128_3)
df <- rbind(df, sub_128_4)
df <- rbind(df, sub_405_1)
gc()
df <- rbind(df, sub_405_2)
df <- rbind(df, sub_405_3)
df <- rbind(df, sub_405_4)
gc()
rm(sub_96_1, sub_96_2, sub_96_3, sub_101_1, sub_101_2, sub_101_3,
   sub_128_1, sub_128_2, sub_128_3, sub_405_1, sub_405_2, sub_405_3,
   sub_96_4, sub_101_4, sub_128_4, sub_405_4)
gc()

# save data for step 1 logits -------------------------------------------------

# Subset data by median household size in county

hh_small <- unique(subset(df, median_square_feet <= 1735)$Household_Cd)
hh_medium <- unique(subset(df, median_square_feet > 1735 & median_square_feet <= 1925)$Household_Cd)
hh_large <- unique(subset(df, median_square_feet > 1925 & median_square_feet <= 2317)$Household_Cd)
hh_xlarge <- unique(subset(df, median_square_feet > 2317)$Household_Cd)


df <- df %>% mutate(
  sq_ft_group = ifelse(median_square_feet <= 1735, 1,
                          ifelse(median_square_feet > 1735 & median_square_feet <= 1925, 2,
                                 ifelse(median_square_feet > 1925 & median_square_feet <= 2317,3, 4)))
)

fwrite(df, "Data/Step1_Bal_DF.csv", row.names = F)
>>>>>>> 607fa7880706d4bd7031eda6172564e2fe9dcb84
