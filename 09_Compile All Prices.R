<<<<<<< HEAD
# Condense df using output from file 08
library(pacman)
p_load(tidyverse, data.table, fastDummies,survival, stats, fixest, lubridate,
       broom)

# load in results
log_rep <- readRDS("Results/St1_Bal_rep.RDS")

log_hur <- readRDS("Results/St1_Bal_hur.RDS")

gc()

df <- fread("Data/Step1_Bal_DF.csv")

# allow multiple quantities of different sizes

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
  Purchase_Made = ifelse(quantity >= 3, 1, 0)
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
  Purchase_Made = ifelse(quantity >= 3, 1, 0)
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
df <- rbind(df, sub_101_1)
df <- rbind(df, sub_101_2)
df <- rbind(df, sub_101_3)
df <- rbind(df, sub_128_1)
df <- rbind(df, sub_128_2)
df <- rbind(df, sub_128_3)
df <- rbind(df, sub_128_4)
df <- rbind(df, sub_405_1)
df <- rbind(df, sub_405_2)
df <- rbind(df, sub_405_3)
df <- rbind(df, sub_405_4)
rm(sub_96_1, sub_96_2, sub_96_3, sub_101_1, sub_101_2, sub_101_3,
   sub_128_1, sub_128_2, sub_128_3, sub_405_1, sub_405_2, sub_405_3, sub_128_4,
   sub_405_4)
gc()



rep_pred_df <- df[,c(1,14,30:32,37,38)]
df$fitted_val_rep = predict(log_rep, rep_pred_df)
rm(rep_pred_df)
gc()

hur_pred_df <- df[,c(1,14,29:32,37,38)]
df$fitted_val_hur = predict(log_hur, hur_pred_df)
rm(hur_pred_df)
gc()


df <- na.omit(df)

# take the exponential of the fitted value
df <- df %>% mutate(
  exp_fit_val_rep = exp(fitted_val_rep),
  exp_fit_val_hur = exp(fitted_val_hur)
)

gc()

# subset by sizes
sub_96 <- subset(df, tfl_bin == 96)
sub_101 <- subset(df, tfl_bin == 101.4)
sub_128 <- subset(df, tfl_bin == 128)
sub_192 <- subset(df, round(tfl_bin,2) == 192.0)
sub_202 <- subset(df, tfl_bin == 202.8)
sub_256 <- subset(df, tfl_bin == 256.0)
sub_288 <- subset(df, tfl_bin == 288.0)
sub_304 <- subset(df, round(tfl_bin, 2) == 304.2)
sub_384 <- subset(df, tfl_bin == 384.0)
sub_405 <- subset(df, tfl_bin == 405.6)
sub_512 <- subset(df, round(tfl_bin, 2) == 512.0)
sub_811.2 <- subset(df, tfl_bin == 811.2)
sub_1216 <- subset(df, round(tfl_bin,2) == 1216.8)
sub_1622 <- subset(df, round(tfl_bin,2) == 1622.4)


rm(df)
gc()


# condense to weekly
om_df_96 <- sub_96 %>% group_by(Household_Cd, week_end) %>% summarize(
  om96_rep = log(sum(exp_fit_val_rep)),
  om96_hur = log(sum(exp_fit_val_hur))
)


om_df_101 <- sub_101 %>% group_by(Household_Cd, week_end) %>% summarize(
  om101_rep = log(sum(exp_fit_val_rep)),
  om101_hur = log(sum(exp_fit_val_hur))
)

om_df_128 <- sub_128 %>% group_by(Household_Cd, week_end) %>% summarize(
  om128_rep = log(sum(exp_fit_val_rep)),
  om128_hur = log(sum(exp_fit_val_hur))
)

om_df_192 <- sub_192 %>% group_by(Household_Cd, week_end) %>% summarize(
  om192_rep = log(sum(exp_fit_val_rep)),
  om192_hur = log(sum(exp_fit_val_hur))
)

om_df_202 <- sub_202 %>% group_by(Household_Cd, week_end) %>% summarize(
  om202_rep = log(sum(exp_fit_val_rep)),
  om202_hur = log(sum(exp_fit_val_hur))
)

om_df_256 <- sub_256 %>% group_by(Household_Cd, week_end) %>% summarize(
  om256_rep = log(sum(exp_fit_val_rep)),
  om256_hur = log(sum(exp_fit_val_hur))
)


om_df_288 <- sub_288 %>% group_by(Household_Cd, week_end) %>% summarize(
  om288_rep = log(sum(exp_fit_val_rep)),
  om288_hur = log(sum(exp_fit_val_hur))
)

om_df_304 <- sub_304 %>% group_by(Household_Cd, week_end) %>% summarize(
  om304_rep = log(sum(exp_fit_val_rep)),
  om304_hur = log(sum(exp_fit_val_hur))
)

om_df_384 <- sub_384 %>% group_by(Household_Cd, week_end) %>% summarize(
  om384_rep = log(sum(exp_fit_val_rep)),
  om384_hur = log(sum(exp_fit_val_hur))
)

om_df_405 <- sub_405 %>% group_by(Household_Cd, week_end) %>% summarize(
  om405_rep = log(sum(exp_fit_val_rep)),
  om405_hur = log(sum(exp_fit_val_hur))
)

om_df_512 <- sub_512 %>% group_by(Household_Cd, week_end) %>% summarize(
  om512_rep = log(sum(exp_fit_val_rep)),
  om512_hur = log(sum(exp_fit_val_hur))
)

om_df_811 <- sub_811.2 %>% group_by(Household_Cd, week_end) %>% summarize(
  om811_rep = log(sum(exp_fit_val_rep)),
  om811_hur = log(sum(exp_fit_val_hur))
)


om_df_1216 <- sub_1216 %>% group_by(Household_Cd, week_end) %>% summarize(
  om1216_rep = log(sum(exp_fit_val_rep)),
  om1216_hur = log(sum(exp_fit_val_hur))
)

om_df_1622 <- sub_1622 %>% group_by(Household_Cd, week_end) %>% summarize(
  om1622_rep = log(sum(exp_fit_val_rep)),
  om1622_hur = log(sum(exp_fit_val_hur))
)


rm(sub_96, sub_101, sub_128, sub_192, sub_202,
   sub_256, sub_288, sub_304, 
   sub_384 ,sub_405, sub_811.2, sub_1216,
   sub_512, sub_1622)
gc()

# combine all omegas into one df
omega_now <- full_join(om_df_96, om_df_101, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_128, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_192, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_202, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_256, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_288, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_304, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_384, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_405, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_512, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_811, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_1216, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_1622, by = c("Household_Cd", "week_end"))

rm(om_df_96, om_df_101, om_df_128, om_df_192, om_df_202,
   om_df_256, om_df_288, om_df_304, om_df_384,
   om_df_405, om_df_811, om_df_1216, om_df_512, om_df_1622)
gc()

omega_df <- omega_now

rm(omega_now)
# create lags -----------------------------------

omega_df <- omega_df[order(omega_df$Household_Cd, omega_df$week_end),]
# length 504,997
#omega_df <- distinct(omega_df)

#omega_df <- omega_df %>% group_by(Household_Cd,purchase_date)%>% summarize(
#  om96 = max(om96, na.rm=T),
#  om101.4 = max(om101.4, na.rm=T),
#  om128 = max(om128, na.rm=T),
#  om541 = max(om541, na.rm=T),
#  om592 = max(om592, na.rm=T)
#)

#omega_df[sapply(omega_df, is.infinite)] <-NaN
# new length = same

omega_df <- omega_df %>% group_by(Household_Cd) %>% mutate(
 week_end = as.Date(week_end),
  
  lag1_96_rep = lag(om96_rep, n=1),
  lag1_101_rep = lag(om101_rep, n=1),
  lag1_128_rep = lag(om128_rep, n=1),
  lag1_192_rep = lag(om192_rep, n=1),
  lag1_202_rep = lag(om202_rep, n=1),
  lag1_256_rep = lag(om256_rep, n=1),
  lag1_288_rep = lag(om288_rep, n=1),
  lag1_304_rep = lag(om304_rep, n=1),
  lag1_384_rep = lag(om384_rep, n=1),
  lag1_405_rep = lag(om405_rep, n=1),
  lag1_512_rep = lag(om512_rep, n=1),
  lag1_811_rep = lag(om811_rep, n=1),
  lag1_1216_rep = lag(om1216_rep, n=1),
  lag1_1622_rep = lag(om1622_rep, n=1),
  
  
  
  
  
  lag1_96_hur = lag(om96_hur, n=1),
  lag1_101_hur = lag(om101_hur, n=1),
  lag1_128_hur = lag(om128_hur, n=1),
  lag1_192_hur = lag(om192_hur, n=1),
  lag1_202_hur = lag(om202_hur, n=1),
  lag1_256_hur = lag(om256_hur, n=1),
  lag1_288_hur = lag(om288_hur, n=1),
  lag1_304_hur = lag(om304_hur, n=1),
  lag1_384_hur = lag(om384_hur, n=1),
  lag1_405_hur = lag(om405_hur, n=1),
  lag1_512_hur = lag(om512_hur, n=1),
  lag1_811_hur = lag(om811_hur, n=1),
  lag1_1216_hur = lag(om1216_hur, n=1),
  lag1_1622_hur = lag(om1622_hur, n=1),
  
  
  
)%>% ungroup()


# save data frame
#write.csv(omega_df, "Data/Step2_df.csv", row.names = F)

fwrite(omega_df, "Data/Step2_Bal.csv", row.names = F)
=======
# Condense df using output from file 08
library(pacman)
p_load(tidyverse, data.table, fastDummies,survival, stats, fixest, lubridate,
       broom)

# load in results
log_rep <- readRDS("Results/St1_Bal_rep.RDS")

log_hur <- readRDS("Results/St1_Bal_hur.RDS")

gc()

df <- fread("Data/Step1_Bal_DF.csv")

# allow multiple quantities of different sizes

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
  Purchase_Made = ifelse(quantity >= 3, 1, 0)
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
  Purchase_Made = ifelse(quantity >= 3, 1, 0)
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
df <- rbind(df, sub_101_1)
df <- rbind(df, sub_101_2)
df <- rbind(df, sub_101_3)
df <- rbind(df, sub_128_1)
df <- rbind(df, sub_128_2)
df <- rbind(df, sub_128_3)
df <- rbind(df, sub_128_4)
df <- rbind(df, sub_405_1)
df <- rbind(df, sub_405_2)
df <- rbind(df, sub_405_3)
df <- rbind(df, sub_405_4)
rm(sub_96_1, sub_96_2, sub_96_3, sub_101_1, sub_101_2, sub_101_3,
   sub_128_1, sub_128_2, sub_128_3, sub_405_1, sub_405_2, sub_405_3, sub_128_4,
   sub_405_4)
gc()



rep_pred_df <- df[,c(1,14,30:32,37,38)]
df$fitted_val_rep = predict(log_rep, rep_pred_df)
rm(rep_pred_df)
gc()

hur_pred_df <- df[,c(1,14,29:32,37,38)]
df$fitted_val_hur = predict(log_hur, hur_pred_df)
rm(hur_pred_df)
gc()


df <- na.omit(df)

# take the exponential of the fitted value
df <- df %>% mutate(
  exp_fit_val_rep = exp(fitted_val_rep),
  exp_fit_val_hur = exp(fitted_val_hur)
)

gc()

# subset by sizes
sub_96 <- subset(df, tfl_bin == 96)
sub_101 <- subset(df, tfl_bin == 101.4)
sub_128 <- subset(df, tfl_bin == 128)
sub_192 <- subset(df, round(tfl_bin,2) == 192.0)
sub_202 <- subset(df, tfl_bin == 202.8)
sub_256 <- subset(df, tfl_bin == 256.0)
sub_288 <- subset(df, tfl_bin == 288.0)
sub_304 <- subset(df, round(tfl_bin, 2) == 304.2)
sub_384 <- subset(df, tfl_bin == 384.0)
sub_405 <- subset(df, tfl_bin == 405.6)
sub_512 <- subset(df, round(tfl_bin, 2) == 512.0)
sub_811.2 <- subset(df, tfl_bin == 811.2)
sub_1216 <- subset(df, round(tfl_bin,2) == 1216.8)
sub_1622 <- subset(df, round(tfl_bin,2) == 1622.4)


rm(df)
gc()


# condense to weekly
om_df_96 <- sub_96 %>% group_by(Household_Cd, week_end) %>% summarize(
  om96_rep = log(sum(exp_fit_val_rep)),
  om96_hur = log(sum(exp_fit_val_hur))
)


om_df_101 <- sub_101 %>% group_by(Household_Cd, week_end) %>% summarize(
  om101_rep = log(sum(exp_fit_val_rep)),
  om101_hur = log(sum(exp_fit_val_hur))
)

om_df_128 <- sub_128 %>% group_by(Household_Cd, week_end) %>% summarize(
  om128_rep = log(sum(exp_fit_val_rep)),
  om128_hur = log(sum(exp_fit_val_hur))
)

om_df_192 <- sub_192 %>% group_by(Household_Cd, week_end) %>% summarize(
  om192_rep = log(sum(exp_fit_val_rep)),
  om192_hur = log(sum(exp_fit_val_hur))
)

om_df_202 <- sub_202 %>% group_by(Household_Cd, week_end) %>% summarize(
  om202_rep = log(sum(exp_fit_val_rep)),
  om202_hur = log(sum(exp_fit_val_hur))
)

om_df_256 <- sub_256 %>% group_by(Household_Cd, week_end) %>% summarize(
  om256_rep = log(sum(exp_fit_val_rep)),
  om256_hur = log(sum(exp_fit_val_hur))
)


om_df_288 <- sub_288 %>% group_by(Household_Cd, week_end) %>% summarize(
  om288_rep = log(sum(exp_fit_val_rep)),
  om288_hur = log(sum(exp_fit_val_hur))
)

om_df_304 <- sub_304 %>% group_by(Household_Cd, week_end) %>% summarize(
  om304_rep = log(sum(exp_fit_val_rep)),
  om304_hur = log(sum(exp_fit_val_hur))
)

om_df_384 <- sub_384 %>% group_by(Household_Cd, week_end) %>% summarize(
  om384_rep = log(sum(exp_fit_val_rep)),
  om384_hur = log(sum(exp_fit_val_hur))
)

om_df_405 <- sub_405 %>% group_by(Household_Cd, week_end) %>% summarize(
  om405_rep = log(sum(exp_fit_val_rep)),
  om405_hur = log(sum(exp_fit_val_hur))
)

om_df_512 <- sub_512 %>% group_by(Household_Cd, week_end) %>% summarize(
  om512_rep = log(sum(exp_fit_val_rep)),
  om512_hur = log(sum(exp_fit_val_hur))
)

om_df_811 <- sub_811.2 %>% group_by(Household_Cd, week_end) %>% summarize(
  om811_rep = log(sum(exp_fit_val_rep)),
  om811_hur = log(sum(exp_fit_val_hur))
)


om_df_1216 <- sub_1216 %>% group_by(Household_Cd, week_end) %>% summarize(
  om1216_rep = log(sum(exp_fit_val_rep)),
  om1216_hur = log(sum(exp_fit_val_hur))
)

om_df_1622 <- sub_1622 %>% group_by(Household_Cd, week_end) %>% summarize(
  om1622_rep = log(sum(exp_fit_val_rep)),
  om1622_hur = log(sum(exp_fit_val_hur))
)


rm(sub_96, sub_101, sub_128, sub_192, sub_202,
   sub_256, sub_288, sub_304, 
   sub_384 ,sub_405, sub_811.2, sub_1216,
   sub_512, sub_1622)
gc()

# combine all omegas into one df
omega_now <- full_join(om_df_96, om_df_101, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_128, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_192, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_202, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_256, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_288, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_304, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_384, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_405, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_512, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_811, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_1216, by = c("Household_Cd", "week_end"))
omega_now <- full_join(omega_now, om_df_1622, by = c("Household_Cd", "week_end"))

rm(om_df_96, om_df_101, om_df_128, om_df_192, om_df_202,
   om_df_256, om_df_288, om_df_304, om_df_384,
   om_df_405, om_df_811, om_df_1216, om_df_512, om_df_1622)
gc()

omega_df <- omega_now

rm(omega_now)
# create lags -----------------------------------

omega_df <- omega_df[order(omega_df$Household_Cd, omega_df$week_end),]
# length 504,997
#omega_df <- distinct(omega_df)

#omega_df <- omega_df %>% group_by(Household_Cd,purchase_date)%>% summarize(
#  om96 = max(om96, na.rm=T),
#  om101.4 = max(om101.4, na.rm=T),
#  om128 = max(om128, na.rm=T),
#  om541 = max(om541, na.rm=T),
#  om592 = max(om592, na.rm=T)
#)

#omega_df[sapply(omega_df, is.infinite)] <-NaN
# new length = same

omega_df <- omega_df %>% group_by(Household_Cd) %>% mutate(
 week_end = as.Date(week_end),
  
  lag1_96_rep = lag(om96_rep, n=1),
  lag1_101_rep = lag(om101_rep, n=1),
  lag1_128_rep = lag(om128_rep, n=1),
  lag1_192_rep = lag(om192_rep, n=1),
  lag1_202_rep = lag(om202_rep, n=1),
  lag1_256_rep = lag(om256_rep, n=1),
  lag1_288_rep = lag(om288_rep, n=1),
  lag1_304_rep = lag(om304_rep, n=1),
  lag1_384_rep = lag(om384_rep, n=1),
  lag1_405_rep = lag(om405_rep, n=1),
  lag1_512_rep = lag(om512_rep, n=1),
  lag1_811_rep = lag(om811_rep, n=1),
  lag1_1216_rep = lag(om1216_rep, n=1),
  lag1_1622_rep = lag(om1622_rep, n=1),
  
  
  
  
  
  lag1_96_hur = lag(om96_hur, n=1),
  lag1_101_hur = lag(om101_hur, n=1),
  lag1_128_hur = lag(om128_hur, n=1),
  lag1_192_hur = lag(om192_hur, n=1),
  lag1_202_hur = lag(om202_hur, n=1),
  lag1_256_hur = lag(om256_hur, n=1),
  lag1_288_hur = lag(om288_hur, n=1),
  lag1_304_hur = lag(om304_hur, n=1),
  lag1_384_hur = lag(om384_hur, n=1),
  lag1_405_hur = lag(om405_hur, n=1),
  lag1_512_hur = lag(om512_hur, n=1),
  lag1_811_hur = lag(om811_hur, n=1),
  lag1_1216_hur = lag(om1216_hur, n=1),
  lag1_1622_hur = lag(om1622_hur, n=1),
  
  
  
)%>% ungroup()


# save data frame
#write.csv(omega_df, "Data/Step2_df.csv", row.names = F)

fwrite(omega_df, "Data/Step2_Bal.csv", row.names = F)
>>>>>>> 607fa7880706d4bd7031eda6172564e2fe9dcb84
