# get summary stats table
library(pacman)
p_load(tidyverse, data.table, fastDummies,survival, stats, fixest, lubridate,
       broom)


df <- fread("Data/Step1_df.csv")


# summary stats ------------------------------------------------------------------
Households <- unique(df$Household_Cd)

df <- subset(df, df$Household_Cd %in% Households)

summary(df$Annual_Income_Less_30k)
summary(df$Household_Size)
sd(df$Household_Size)
summary(df$Single_Family_Home)

purchases = subset(df, df$quantity > 0)
summary(purchases$unit_price)
sd(purchases$unit_price)
free_water <- subset(purchases, unit_price == 0.01)
summary(purchases$total_fl_oz)
sd(purchases$total_fl_oz)
summary(purchases$quantity)
sd(purchases$quantity)


brand_df <- purchases %>% group_by(Household_Cd) %>% summarise(
  brands = length(unique(brand_code_uc))
)

summary(brand_df$brands)
sd(brand_df$brands)

store_df <- purchases %>% group_by(Household_Cd) %>% summarise(
  stores = length(unique(store_code_uc))
)

summary(store_df$stores)
sd(store_df$stores)

# get summey stats for the group that is threatened
threat <- subset(df, df$Landfall > 0)
threat_HHID <- unique(threat$Household_Cd)
threat <- subset(df, Household_Cd %in% threat_HHID)


summary(threat$Annual_Income_Less_30k)
summary(threat$Household_Size)
sd(threat$Household_Size)
summary(threat$Single_Family_Home)

purchases = subset(threat, threat$quantity > 0)
summary(purchases$unit_price)
sd(purchases$unit_price)
free_water <- subset(purchases, unit_price == 0.01)
summary(purchases$total_fl_oz)
sd(purchases$total_fl_oz)
summary(purchases$quantity)
sd(purchases$quantity)


brand_df <- purchases %>% group_by(Household_Cd) %>% summarise(
  brands = length(unique(brand_code_uc))
)

summary(brand_df$brands)
sd(brand_df$brands)

store_df <- purchases %>% group_by(Household_Cd) %>% summarise(
  stores = length(unique(store_code_uc))
)

summary(store_df$stores)
sd(store_df$stores)




