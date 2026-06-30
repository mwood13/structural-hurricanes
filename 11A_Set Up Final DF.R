<<<<<<< HEAD
# set up data frames for the final stage
library(pacman)


p_load(tidyverse, data.table, fastDummies,survival, stats, fixest, lubridate,
       broom)

# add in columns ofr zise dummies
# pull in size an dhurricane infor 


full_df <- fread("Data/Step1_Bal_DF.csv")

full_df <- full_df %>% mutate(
  week_end =  as.Date(week_end),
  Fips_State_County = str_pad(Fips_State_County, 5, 'left', '0'),
)



temp_df <- fread("Data//weekly_weather.csv")

temp_df <- temp_df[,c(1,2,6)]

temp_df <- temp_df %>% mutate(
  fips = str_pad(fips, 5, 'left', '0'),
  week_end = as.Date(week_end)
)

full_df <- left_join(full_df, temp_df, by = c("Fips_State_County" = "fips", "week_end"))

rm(temp_df)
gc()

# pull in households trips/choices and condense to trip level purchases---------------

trip_df <- full_df %>% group_by(Household_Cd, week_end) %>% summarize(
  Fips_State_County = head(Fips_State_County, 1L),
  Landfall = max(Landfall),
  Threat = max(any_threat),
  tfl_bin = max(Purchase_Made*tfl_bin),
  temp_mean = head(temp_mean, 1L)
)

hh_df <- trip_df %>% group_by(Household_Cd) %>% summarize(
  count = n()
)
# min number of trips = 216. 


# add in price information ------------------------------------------------------
price_df <- fread("Data/ExpectedPrices.csv")
price_df <- price_df %>% mutate(
  week_end = as.Date(week_end)
)

trip_df <- trip_df %>% mutate(
  week_end = as.Date(week_end)
)



trip_df <- left_join(trip_df, price_df, by = c("Household_Cd", "week_end"))

rm(price_df, hh_df, full_df)
gc()


# create variable for observed price process by consumer -------------------

final_df <- tibble(
  id = rep(1:718, each = 470),
  trip = rep(1:470, time = 718),
  Household_Cd =rep(unique(trip_df$Household_Cd), each = 470),
  week_end = rep(unique(trip_df$week_end), time = 718)
)

final_df <- left_join(final_df, trip_df, by = c("Household_Cd", "week_end"))
final_df$tfl_bin[is.na(final_df$tfl_bin)] <- 0
final_df$Landfall[is.na(final_df$Landfall)] <- 0
final_df$temp_mean[is.na(final_df$temp_mean)] <- mean(final_df$temp_mean)

final_df <- final_df %>% mutate(
  
  om96_rep = ifelse(is.na(om96_rep), mean(om96_rep, na.rm=T), om96_rep),
  om101_rep = ifelse(is.na(om101_rep), mean(om101_rep, na.rm=T), om101_rep),
  om128_rep = ifelse(is.na(om128_rep), mean(om128_rep, na.rm=T), om128_rep),
  om192_rep = ifelse(is.na(om192_rep), mean(om192_rep, na.rm=T), om192_rep),
  om202_rep = ifelse(is.na(om202_rep), mean(om202_rep, na.rm=T),om202_rep),
  om256_rep = ifelse(is.na(om256_rep), mean(om256_rep, na.rm=T), om256_rep),
  om288_rep = ifelse(is.na(om288_rep), mean(om288_rep, na.rm=T), om288_rep),
  om304_rep = ifelse(is.na(om304_rep), mean(om304_rep, na.rm=T), om304_rep),
  om384_rep = ifelse(is.na(om384_rep), mean(om384_rep, na.rm=T), om384_rep),
  om405_rep = ifelse(is.na(om405_rep), mean(om405_rep, na.rm=T), om405_rep),
  om512_rep = ifelse(is.na(om512_rep), mean(om512_rep, na.rm=T), om512_rep),
  om811_rep = ifelse(is.na(om811_rep), mean(om811_rep, na.rm=T), om811_rep),
  om1216_rep = ifelse(is.na(om1216_rep), mean(om1216_rep, na.rm=T), om1216_rep),
  om1622_rep = ifelse(is.na(om1622_rep), mean(om1622_rep, na.rm=T), om1622_rep),

  
  ev96_rep = ifelse(is.na(ev96_rep), mean(ev96_rep, na.rm=T), ev96_rep),
  ev101_rep = ifelse(is.na(ev101_rep), mean(ev101_rep, na.rm=T), ev101_rep),
  ev128_rep = ifelse(is.na(ev128_rep), mean(ev128_rep, na.rm=T), ev128_rep),
  ev192_rep = ifelse(is.na(ev192_rep), mean(ev192_rep, na.rm=T), ev192_rep),
  ev202_rep = ifelse(is.na(ev202_rep), mean(ev202_rep, na.rm=T),ev202_rep),
  ev256_rep = ifelse(is.na(ev256_rep), mean(ev256_rep, na.rm=T), ev256_rep),
  ev288_rep = ifelse(is.na(ev288_rep), mean(ev288_rep, na.rm=T), ev288_rep),
  ev304_rep = ifelse(is.na(ev304_rep), mean(ev304_rep, na.rm=T), ev304_rep),
  ev384_rep = ifelse(is.na(ev384_rep), mean(ev384_rep, na.rm=T), ev384_rep),
  ev405_rep = ifelse(is.na(ev405_rep), mean(ev405_rep, na.rm=T), ev405_rep),
  ev512_rep = ifelse(is.na(ev512_rep), mean(ev512_rep, na.rm=T), ev512_rep),
  ev811_rep = ifelse(is.na(ev811_rep), mean(ev811_rep, na.rm=T), ev811_rep),
  ev1216_rep = ifelse(is.na(ev1216_rep), mean(ev1216_rep, na.rm=T), ev1216_rep),
  ev1622_rep = ifelse(is.na(ev1622_rep), mean(ev1622_rep, na.rm=T), ev1622_rep),

  
  
  om96_hur = ifelse(is.na(om96_hur), mean(om96_hur, na.rm=T), om96_hur),
  om101_hur = ifelse(is.na(om101_hur), mean(om101_hur, na.rm=T), om101_hur),
  om128_hur = ifelse(is.na(om128_hur), mean(om128_hur, na.rm=T), om128_hur),
  om192_hur = ifelse(is.na(om192_hur), mean(om192_hur, na.rm=T), om192_hur),
  om202_hur = ifelse(is.na(om202_hur), mean(om202_hur, na.rm=T),om202_hur),
  om256_hur = ifelse(is.na(om256_hur), mean(om256_hur, na.rm=T), om256_hur),
  om288_hur = ifelse(is.na(om288_hur), mean(om288_hur, na.rm=T), om288_hur),
  om304_hur = ifelse(is.na(om304_hur), mean(om304_hur, na.rm=T), om304_hur),
  om384_hur = ifelse(is.na(om384_hur), mean(om384_hur, na.rm=T), om384_hur),
  om405_hur = ifelse(is.na(om405_hur), mean(om405_hur, na.rm=T), om405_hur),
  om512_hur = ifelse(is.na(om512_hur), mean(om512_hur, na.rm=T), om512_hur),
  om811_hur = ifelse(is.na(om811_hur), mean(om811_hur, na.rm=T), om811_hur),
  om1216_hur = ifelse(is.na(om1216_hur), mean(om1216_hur, na.rm=T), om1216_hur),
  om1622_hur = ifelse(is.na(om1622_hur), mean(om1622_hur, na.rm=T), om1622_hur),
  
  
  ev96_hur = ifelse(is.na(ev96_hur), mean(ev96_hur, na.rm=T), ev96_hur),
  ev101_hur = ifelse(is.na(ev101_hur), mean(ev101_hur, na.rm=T), ev101_hur),
  ev128_hur = ifelse(is.na(ev128_hur), mean(ev128_hur, na.rm=T), ev128_hur),
  ev192_hur = ifelse(is.na(ev192_hur), mean(ev192_hur, na.rm=T), ev192_hur),
  ev202_hur = ifelse(is.na(ev202_hur), mean(ev202_hur, na.rm=T),ev202_hur),
  ev256_hur = ifelse(is.na(ev256_hur), mean(ev256_hur, na.rm=T), ev256_hur),
  ev288_hur = ifelse(is.na(ev288_hur), mean(ev288_hur, na.rm=T), ev288_hur),
  ev304_hur = ifelse(is.na(ev304_hur), mean(ev304_hur, na.rm=T), ev304_hur),
  ev384_hur = ifelse(is.na(ev384_hur), mean(ev384_hur, na.rm=T), ev384_hur),
  ev405_hur = ifelse(is.na(ev405_hur), mean(ev405_hur, na.rm=T), ev405_hur),
  ev512_hur = ifelse(is.na(ev512_hur), mean(ev512_hur, na.rm=T), ev512_hur),
  ev811_hur = ifelse(is.na(ev811_hur), mean(ev811_hur, na.rm=T), ev811_hur),
  ev1216_hur = ifelse(is.na(ev1216_hur), mean(ev1216_hur, na.rm=T), ev1216_hur),
  ev1622_hur = ifelse(is.na(ev1622_hur), mean(ev1622_hur, na.rm=T), ev1622_hur),

  
  obs_om_rep = ifelse(tfl_bin == 0, 0,ifelse(
    tfl_bin == 96,  om96_rep,ifelse(
      tfl_bin == 101.4, om101_rep,ifelse(
        tfl_bin == 128, om128_rep, ifelse(
          tfl_bin == 192, om192_rep, ifelse(
            tfl_bin == 202, om202_rep, ifelse(
              tfl_bin ==256, om256_rep, ifelse(
                tfl_bin == 288, om288_rep, ifelse(
                  tfl_bin == 304, om304_rep, ifelse(
                    tfl_bin == 384, om384_rep, ifelse(
                      tfl_bin == 405.6, om405_rep, ifelse(
                        tfl_bin == 811, om811_rep,  ifelse(
                          tfl_bin == 512.0, om512_rep, ifelse(
                            tfl_bin == 1216.8, om1216_rep, om1622_rep
                            )
                      )
                    )
                  )
                )
              )
            )
          
        )))))
    )),
  
  obs_om_hur = ifelse(tfl_bin == 0, 0,ifelse(
    tfl_bin == 96,  om96_hur,ifelse(
      tfl_bin == 101.4, om101_hur,ifelse(
        tfl_bin == 128, om128_hur, ifelse(
          tfl_bin == 192, om192_hur, ifelse(
            tfl_bin == 202, om202_hur, ifelse(
              tfl_bin ==256, om256_hur, ifelse(
                tfl_bin == 288, om288_hur, ifelse(
                  tfl_bin == 304, om304_hur, ifelse(
                    tfl_bin == 384, om384_hur, ifelse(
                      tfl_bin == 405.6, om405_hur, ifelse(
                        tfl_bin == 811, om811_hur, ifelse(
                          tfl_bin == 512.0, om512_hur, ifelse(
                            tfl_bin == 1216.8, om1216_hur, om1622_hur
                          )
                        ) 
                      )
                    )
                  )
                )
              )
            )
          )
        )))))
)



summary(final_df$ev101_hur)
#trip_df <- na.omit(trip_df)

summary(final_df)
rm(trip_df)

hur_df <- final_df[ , c(1:4,6:9,11,13,15,17,19,21,23,25,27,29,31,33,35,37,80:93,95)]
rep_df <-  final_df[ , c(1:4,6:9,10,12,14,16,18,20,22,24,26,28,30,32,34,36,66:79,94)]



# fill in temp data
rep_df <- rep_df |>
  group_by(Household_Cd) |>
  fill(temp_mean, .direction = "downup")


hur_df <- hur_df |>
  group_by(Household_Cd) |>
  fill(temp_mean, .direction = "downup")

summary(hur_df$temp_mean)

hur_df <- hur_df %>% mutate(
  temp_l = ifelse(temp_mean < 62, temp_mean, 0),
  temp_m = ifelse(temp_mean >=62 & temp_mean <80, temp_mean, 0),
  temp_h = ifelse(temp_mean >= 80, temp_mean, 0)
)

hur_df$Landfall[is.na(hur_df$Landfall)] <- 0
hur_df$Threat[is.na(hur_df$Threat)] <- 0


hur_df <- hur_df |> mutate(
  hstate = ifelse(Landfall == 1, 3, ifelse(
    Landfall == 0 & Threat == 1, 2, 1 
  )),
  tstate = ifelse(temp_l >0, 1, ifelse(
    temp_m>0, 2, 3
  ))
)

# save data
fwrite(hur_df, "Data/Step3_Hur.csv", row.names = F)
fwrite(rep_df, "Data/Step3_Rep.csv", row.names = F)

rm(rep_df)
gc()

# subset into purchase groups

df_st1 <- fread("Data/Step1_Bal_DF.csv")

df_st1 <- df_st1 %>% group_by(Household_Cd) %>% summarise(
  sq_ft_group = head(sq_ft_group, 1L)
)


hur_df <- left_join(hur_df, df_st1, by = "Household_Cd")

hur_df1 <- subset(hur_df, sq_ft_group == 1)
hur_df2 <- subset(hur_df, sq_ft_group == 2)
hur_df3 <- subset(hur_df, sq_ft_group == 3)
hur_df4 <- subset(hur_df, sq_ft_group == 4)



rm(hur_df)
gc()

T = length(unique(hur_df1$week_end))
N = length(unique(hur_df1$id)) 

hur_df1 <- hur_df1 %>% ungroup() %>% mutate(
  id = rep(1:N, each = 470)
)

fwrite(hur_df1, "Data/Step3_Hur_small.csv", row.names = F)

N = length(unique(hur_df2$id)) 
hur_df2 <- hur_df2 %>% ungroup() %>% mutate(
  id = rep(1:N, each = 470)
)

fwrite(hur_df2, "Data/Step3_Hur_medium.csv", row.names=F)

N = length(unique(hur_df3$id)) 
hur_df3 <- hur_df3 %>% ungroup() %>% mutate(
  id = rep(1:N, each = 470)
)

fwrite(hur_df3, "Data/Step3_Hur_large.csv", row.names = F)

N = length(unique(hur_df4$id)) 
hur_df4 <- hur_df4 %>% ungroup() %>% mutate(
  id = rep(1:N, each = 470)
)
fwrite(hur_df4, "Data/Step3_Hur_xlarge.csv", row.names = F)

=======
# set up data frames for the final stage
library(pacman)


p_load(tidyverse, data.table, fastDummies,survival, stats, fixest, lubridate,
       broom)

# add in columns ofr zise dummies
# pull in size an dhurricane infor 


full_df <- fread("Data/Step1_Bal_DF.csv")

full_df <- full_df %>% mutate(
  week_end =  as.Date(week_end),
  Fips_State_County = str_pad(Fips_State_County, 5, 'left', '0'),
)



temp_df <- fread("Data//weekly_weather.csv")

temp_df <- temp_df[,c(1,2,6)]

temp_df <- temp_df %>% mutate(
  fips = str_pad(fips, 5, 'left', '0'),
  week_end = as.Date(week_end)
)

full_df <- left_join(full_df, temp_df, by = c("Fips_State_County" = "fips", "week_end"))

rm(temp_df)
gc()

# pull in households trips/choices and condense to trip level purchases---------------

trip_df <- full_df %>% group_by(Household_Cd, week_end) %>% summarize(
  Fips_State_County = head(Fips_State_County, 1L),
  Landfall = max(Landfall),
  Threat = max(any_threat),
  tfl_bin = max(Purchase_Made*tfl_bin),
  temp_mean = head(temp_mean, 1L)
)

hh_df <- trip_df %>% group_by(Household_Cd) %>% summarize(
  count = n()
)
# min number of trips = 216. 


# add in price information ------------------------------------------------------
price_df <- fread("Data/ExpectedPrices.csv")
price_df <- price_df %>% mutate(
  week_end = as.Date(week_end)
)

trip_df <- trip_df %>% mutate(
  week_end = as.Date(week_end)
)



trip_df <- left_join(trip_df, price_df, by = c("Household_Cd", "week_end"))

rm(price_df, hh_df, full_df)
gc()


# create variable for observed price process by consumer -------------------

final_df <- tibble(
  id = rep(1:718, each = 470),
  trip = rep(1:470, time = 718),
  Household_Cd =rep(unique(trip_df$Household_Cd), each = 470),
  week_end = rep(unique(trip_df$week_end), time = 718)
)

final_df <- left_join(final_df, trip_df, by = c("Household_Cd", "week_end"))
final_df$tfl_bin[is.na(final_df$tfl_bin)] <- 0
final_df$Landfall[is.na(final_df$Landfall)] <- 0
final_df$temp_mean[is.na(final_df$temp_mean)] <- mean(final_df$temp_mean)

final_df <- final_df %>% mutate(
  
  om96_rep = ifelse(is.na(om96_rep), mean(om96_rep, na.rm=T), om96_rep),
  om101_rep = ifelse(is.na(om101_rep), mean(om101_rep, na.rm=T), om101_rep),
  om128_rep = ifelse(is.na(om128_rep), mean(om128_rep, na.rm=T), om128_rep),
  om192_rep = ifelse(is.na(om192_rep), mean(om192_rep, na.rm=T), om192_rep),
  om202_rep = ifelse(is.na(om202_rep), mean(om202_rep, na.rm=T),om202_rep),
  om256_rep = ifelse(is.na(om256_rep), mean(om256_rep, na.rm=T), om256_rep),
  om288_rep = ifelse(is.na(om288_rep), mean(om288_rep, na.rm=T), om288_rep),
  om304_rep = ifelse(is.na(om304_rep), mean(om304_rep, na.rm=T), om304_rep),
  om384_rep = ifelse(is.na(om384_rep), mean(om384_rep, na.rm=T), om384_rep),
  om405_rep = ifelse(is.na(om405_rep), mean(om405_rep, na.rm=T), om405_rep),
  om512_rep = ifelse(is.na(om512_rep), mean(om512_rep, na.rm=T), om512_rep),
  om811_rep = ifelse(is.na(om811_rep), mean(om811_rep, na.rm=T), om811_rep),
  om1216_rep = ifelse(is.na(om1216_rep), mean(om1216_rep, na.rm=T), om1216_rep),
  om1622_rep = ifelse(is.na(om1622_rep), mean(om1622_rep, na.rm=T), om1622_rep),

  
  ev96_rep = ifelse(is.na(ev96_rep), mean(ev96_rep, na.rm=T), ev96_rep),
  ev101_rep = ifelse(is.na(ev101_rep), mean(ev101_rep, na.rm=T), ev101_rep),
  ev128_rep = ifelse(is.na(ev128_rep), mean(ev128_rep, na.rm=T), ev128_rep),
  ev192_rep = ifelse(is.na(ev192_rep), mean(ev192_rep, na.rm=T), ev192_rep),
  ev202_rep = ifelse(is.na(ev202_rep), mean(ev202_rep, na.rm=T),ev202_rep),
  ev256_rep = ifelse(is.na(ev256_rep), mean(ev256_rep, na.rm=T), ev256_rep),
  ev288_rep = ifelse(is.na(ev288_rep), mean(ev288_rep, na.rm=T), ev288_rep),
  ev304_rep = ifelse(is.na(ev304_rep), mean(ev304_rep, na.rm=T), ev304_rep),
  ev384_rep = ifelse(is.na(ev384_rep), mean(ev384_rep, na.rm=T), ev384_rep),
  ev405_rep = ifelse(is.na(ev405_rep), mean(ev405_rep, na.rm=T), ev405_rep),
  ev512_rep = ifelse(is.na(ev512_rep), mean(ev512_rep, na.rm=T), ev512_rep),
  ev811_rep = ifelse(is.na(ev811_rep), mean(ev811_rep, na.rm=T), ev811_rep),
  ev1216_rep = ifelse(is.na(ev1216_rep), mean(ev1216_rep, na.rm=T), ev1216_rep),
  ev1622_rep = ifelse(is.na(ev1622_rep), mean(ev1622_rep, na.rm=T), ev1622_rep),

  
  
  om96_hur = ifelse(is.na(om96_hur), mean(om96_hur, na.rm=T), om96_hur),
  om101_hur = ifelse(is.na(om101_hur), mean(om101_hur, na.rm=T), om101_hur),
  om128_hur = ifelse(is.na(om128_hur), mean(om128_hur, na.rm=T), om128_hur),
  om192_hur = ifelse(is.na(om192_hur), mean(om192_hur, na.rm=T), om192_hur),
  om202_hur = ifelse(is.na(om202_hur), mean(om202_hur, na.rm=T),om202_hur),
  om256_hur = ifelse(is.na(om256_hur), mean(om256_hur, na.rm=T), om256_hur),
  om288_hur = ifelse(is.na(om288_hur), mean(om288_hur, na.rm=T), om288_hur),
  om304_hur = ifelse(is.na(om304_hur), mean(om304_hur, na.rm=T), om304_hur),
  om384_hur = ifelse(is.na(om384_hur), mean(om384_hur, na.rm=T), om384_hur),
  om405_hur = ifelse(is.na(om405_hur), mean(om405_hur, na.rm=T), om405_hur),
  om512_hur = ifelse(is.na(om512_hur), mean(om512_hur, na.rm=T), om512_hur),
  om811_hur = ifelse(is.na(om811_hur), mean(om811_hur, na.rm=T), om811_hur),
  om1216_hur = ifelse(is.na(om1216_hur), mean(om1216_hur, na.rm=T), om1216_hur),
  om1622_hur = ifelse(is.na(om1622_hur), mean(om1622_hur, na.rm=T), om1622_hur),
  
  
  ev96_hur = ifelse(is.na(ev96_hur), mean(ev96_hur, na.rm=T), ev96_hur),
  ev101_hur = ifelse(is.na(ev101_hur), mean(ev101_hur, na.rm=T), ev101_hur),
  ev128_hur = ifelse(is.na(ev128_hur), mean(ev128_hur, na.rm=T), ev128_hur),
  ev192_hur = ifelse(is.na(ev192_hur), mean(ev192_hur, na.rm=T), ev192_hur),
  ev202_hur = ifelse(is.na(ev202_hur), mean(ev202_hur, na.rm=T),ev202_hur),
  ev256_hur = ifelse(is.na(ev256_hur), mean(ev256_hur, na.rm=T), ev256_hur),
  ev288_hur = ifelse(is.na(ev288_hur), mean(ev288_hur, na.rm=T), ev288_hur),
  ev304_hur = ifelse(is.na(ev304_hur), mean(ev304_hur, na.rm=T), ev304_hur),
  ev384_hur = ifelse(is.na(ev384_hur), mean(ev384_hur, na.rm=T), ev384_hur),
  ev405_hur = ifelse(is.na(ev405_hur), mean(ev405_hur, na.rm=T), ev405_hur),
  ev512_hur = ifelse(is.na(ev512_hur), mean(ev512_hur, na.rm=T), ev512_hur),
  ev811_hur = ifelse(is.na(ev811_hur), mean(ev811_hur, na.rm=T), ev811_hur),
  ev1216_hur = ifelse(is.na(ev1216_hur), mean(ev1216_hur, na.rm=T), ev1216_hur),
  ev1622_hur = ifelse(is.na(ev1622_hur), mean(ev1622_hur, na.rm=T), ev1622_hur),

  
  obs_om_rep = ifelse(tfl_bin == 0, 0,ifelse(
    tfl_bin == 96,  om96_rep,ifelse(
      tfl_bin == 101.4, om101_rep,ifelse(
        tfl_bin == 128, om128_rep, ifelse(
          tfl_bin == 192, om192_rep, ifelse(
            tfl_bin == 202, om202_rep, ifelse(
              tfl_bin ==256, om256_rep, ifelse(
                tfl_bin == 288, om288_rep, ifelse(
                  tfl_bin == 304, om304_rep, ifelse(
                    tfl_bin == 384, om384_rep, ifelse(
                      tfl_bin == 405.6, om405_rep, ifelse(
                        tfl_bin == 811, om811_rep,  ifelse(
                          tfl_bin == 512.0, om512_rep, ifelse(
                            tfl_bin == 1216.8, om1216_rep, om1622_rep
                            )
                      )
                    )
                  )
                )
              )
            )
          
        )))))
    )),
  
  obs_om_hur = ifelse(tfl_bin == 0, 0,ifelse(
    tfl_bin == 96,  om96_hur,ifelse(
      tfl_bin == 101.4, om101_hur,ifelse(
        tfl_bin == 128, om128_hur, ifelse(
          tfl_bin == 192, om192_hur, ifelse(
            tfl_bin == 202, om202_hur, ifelse(
              tfl_bin ==256, om256_hur, ifelse(
                tfl_bin == 288, om288_hur, ifelse(
                  tfl_bin == 304, om304_hur, ifelse(
                    tfl_bin == 384, om384_hur, ifelse(
                      tfl_bin == 405.6, om405_hur, ifelse(
                        tfl_bin == 811, om811_hur, ifelse(
                          tfl_bin == 512.0, om512_hur, ifelse(
                            tfl_bin == 1216.8, om1216_hur, om1622_hur
                          )
                        ) 
                      )
                    )
                  )
                )
              )
            )
          )
        )))))
)



summary(final_df$ev101_hur)
#trip_df <- na.omit(trip_df)

summary(final_df)
rm(trip_df)

hur_df <- final_df[ , c(1:4,6:9,11,13,15,17,19,21,23,25,27,29,31,33,35,37,80:93,95)]
rep_df <-  final_df[ , c(1:4,6:9,10,12,14,16,18,20,22,24,26,28,30,32,34,36,66:79,94)]



# fill in temp data
rep_df <- rep_df |>
  group_by(Household_Cd) |>
  fill(temp_mean, .direction = "downup")


hur_df <- hur_df |>
  group_by(Household_Cd) |>
  fill(temp_mean, .direction = "downup")

summary(hur_df$temp_mean)

hur_df <- hur_df %>% mutate(
  temp_l = ifelse(temp_mean < 62, temp_mean, 0),
  temp_m = ifelse(temp_mean >=62 & temp_mean <80, temp_mean, 0),
  temp_h = ifelse(temp_mean >= 80, temp_mean, 0)
)

hur_df$Landfall[is.na(hur_df$Landfall)] <- 0
hur_df$Threat[is.na(hur_df$Threat)] <- 0


hur_df <- hur_df |> mutate(
  hstate = ifelse(Landfall == 1, 3, ifelse(
    Landfall == 0 & Threat == 1, 2, 1 
  )),
  tstate = ifelse(temp_l >0, 1, ifelse(
    temp_m>0, 2, 3
  ))
)

# save data
fwrite(hur_df, "Data/Step3_Hur.csv", row.names = F)
fwrite(rep_df, "Data/Step3_Rep.csv", row.names = F)

rm(rep_df)
gc()

# subset into purchase groups

df_st1 <- fread("Data/Step1_Bal_DF.csv")

df_st1 <- df_st1 %>% group_by(Household_Cd) %>% summarise(
  sq_ft_group = head(sq_ft_group, 1L)
)


hur_df <- left_join(hur_df, df_st1, by = "Household_Cd")

hur_df1 <- subset(hur_df, sq_ft_group == 1)
hur_df2 <- subset(hur_df, sq_ft_group == 2)
hur_df3 <- subset(hur_df, sq_ft_group == 3)
hur_df4 <- subset(hur_df, sq_ft_group == 4)



rm(hur_df)
gc()

T = length(unique(hur_df1$week_end))
N = length(unique(hur_df1$id)) 

hur_df1 <- hur_df1 %>% ungroup() %>% mutate(
  id = rep(1:N, each = 470)
)

fwrite(hur_df1, "Data/Step3_Hur_small.csv", row.names = F)

N = length(unique(hur_df2$id)) 
hur_df2 <- hur_df2 %>% ungroup() %>% mutate(
  id = rep(1:N, each = 470)
)

fwrite(hur_df2, "Data/Step3_Hur_medium.csv", row.names=F)

N = length(unique(hur_df3$id)) 
hur_df3 <- hur_df3 %>% ungroup() %>% mutate(
  id = rep(1:N, each = 470)
)

fwrite(hur_df3, "Data/Step3_Hur_large.csv", row.names = F)

N = length(unique(hur_df4$id)) 
hur_df4 <- hur_df4 %>% ungroup() %>% mutate(
  id = rep(1:N, each = 470)
)
fwrite(hur_df4, "Data/Step3_Hur_xlarge.csv", row.names = F)

>>>>>>> 607fa7880706d4bd7031eda6172564e2fe9dcb84
