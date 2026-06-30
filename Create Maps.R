# Load Packages

library(pacman)

p_load(tidyverse, stringr, viridis, reshape2, jtools, sf, tmap,
       data.table, dtplyr, lubridate, plm, estimatr, fixest)

# Load in household data and get hurricane info --------------------------------

df <- fread('Data\\Step1_df.csv')
HHID <- unique(df$Household_Cd)
rm(df)
gc()

# pull in data
scanner <- fread('Data/All_Choices_2008A.csv')
# filter for only households of interest
scanner <- subset(scanner, Household_Cd %in% HHID)
# get only columns of interest
scanner <- scanner[,c(1, 8, 9)]
# remove repeats
scanner <- unique(scanner)

# repeat for rest of years and bind
df <-fread('Data/All_Choices_2008B.csv')
df <- subset(df, Household_Cd %in% HHID)
df <- df[,c(1, 8, 9)]
df <- unique(df)

scanner <- rbind(scanner, df)
scanner <- unique(scanner)

scanner <- scanner %>% mutate(
  Fips_State_Cd = str_pad(Fips_State_Cd, 2, 'left', '0'),
  Fips_County_Cd = str_pad(Fips_County_Cd, 3, 'left', '0'),
  Fips_State_County = str_c(Fips_State_Cd, Fips_County_Cd, sep = ""),
 #Fips_State_County = ifelse(Fips_State_County == 12025, 12086, Fips_State_County)
)%>% as.data.frame()

gc()

# add in hurricane information to panelists -------------------------------------------------

hur <- fread('Data/Hur_daily.csv')


hur <- hur %>% mutate(
  fips = str_pad(fips, 5,'left', '0'),
)

hur <- hur %>% group_by(fips) %>% summarize(
  Landfall = sum(Landfall)
)

hur <- as.data.frame(hur)


scanner <- left_join(scanner, hur, by = c('Fips_State_County' = 'fips'))

gc()


storms_08 <- read_sf('C:\\Users\\mdwoo\\OneDrive - University Of Oregon\\Data_Analysis\\Field_Paper\\Hurricane Data\\Maps\\landfall_08.shp')
storms_09 <- read_sf('C:\\Users\\mdwoo\\OneDrive - University Of Oregon\\Data_Analysis\\Field_Paper\\Hurricane Data\\Maps\\landfall_09.shp')
storms_10 <- read_sf('C:\\Users\\mdwoo\\OneDrive - University Of Oregon\\Data_Analysis\\Field_Paper\\Hurricane Data\\Maps\\landfall_10.shp')
storms_11 <- read_sf('C:\\Users\\mdwoo\\OneDrive - University Of Oregon\\Data_Analysis\\Field_Paper\\Hurricane Data\\Maps\\landfall_11.shp')
storms_12 <- read_sf('C:\\Users\\mdwoo\\OneDrive - University Of Oregon\\Data_Analysis\\Field_Paper\\Hurricane Data\\Maps\\landfall_12.shp')
storms_13 <- read_sf('C:\\Users\\mdwoo\\OneDrive - University Of Oregon\\Data_Analysis\\Field_Paper\\Hurricane Data\\Maps\\landfall_13.shp')
storms_14 <- read_sf('C:\\Users\\mdwoo\\OneDrive - University Of Oregon\\Data_Analysis\\Field_Paper\\Hurricane Data\\Maps\\landfall_14.shp')
storms_15 <- read_sf('C:\\Users\\mdwoo\\OneDrive - University Of Oregon\\Data_Analysis\\Field_Paper\\Hurricane Data\\Maps\\landfall_15.shp')
storms_16 <- read_sf('C:\\Users\\mdwoo\\OneDrive - University Of Oregon\\Data_Analysis\\Field_Paper\\Hurricane Data\\Maps\\landfall_16.shp')

us_counties <- tigris::counties(state = c('01', '12', '13',
                                          '22', '28','37', '45',
                                          '48',  '51'))

us_counties <- us_counties %>% mutate(
  fips = paste(STATEFP, COUNTYFP, sep= ""),
  fips = str_pad(fips, 5,'left', '0')
)

image_df <- us_counties %>% filter(fips %in% scanner$Fips_State_County)


# Combine data frames
storms <- bind_rows(storms_08, storms_09)
storms <- bind_rows(storms, storms_10)
storms <- bind_rows(storms, storms_11)
storms <- bind_rows(storms, storms_12)
storms <- bind_rows(storms, storms_13)
storms <- bind_rows(storms, storms_14)
storms <- bind_rows(storms, storms_15)
storms <- bind_rows(storms, storms_16)

rm(storms_08, storms_09, storms_10, storms_11, storms_12,
   storms_13, storms_14, storms_15, storms_16)
gc()


# map of all storms that made landfall from 2008 - 2019
tm_shape(us_counties)+tm_borders()+tm_layout(frame=FALSE)+
  tm_shape(image_df)+tm_fill(col='pink')+tm_borders()+
  tm_shape(storms) + tm_fill(col ='black', alpha = 0.2)+tm_dots(size = 1)


small_df <- scanner %>% group_by(Fips_State_County) %>% summarise(
  Landfall = head(Landfall, 1L)
)%>% as.data.frame()


image_df <- left_join(image_df, small_df, by = c('fips' = 'Fips_State_County'))


tm_shape(us_counties)+tm_borders()+
  tm_shape(image_df)+
  tm_fill(col = 'Landfall', title = "Landfall Count", palette = 'viridis',
          breaks = c(0,1,3,6,8))+
         # label = c("0", "3 to 5", "6 to 8" ))+
  tm_borders()+
 tm_layout(frame=FALSE, legend.outside = T)# main.title = "Number of Landfalls per County")




# pull in scanner data to get map -----------------------------------------------

water <- fread("C:\\Users\\mdwoo\\OneDrive - University Of Oregon\\Data_Analysis\\Field_Paper\\Analysis\\Data Frames\\Water_Plain.csv")
water <-water %>% mutate(
  fips = str_pad(fips, 5,'left', '0')
)%>% as.data.frame

counties <- unique(water$fips)

rm(water)

hur <- fread('Data/Hur_daily.csv')


hur <- hur %>% mutate(
  fips = str_pad(fips, 5,'left', '0'),
)

hur <- hur %>% group_by(fips) %>% summarize(
  Landfall = sum(Landfall)
)

hur <- as.data.frame(hur)

scanner <- subset(hur, fips %in% counties)


us_counties <- tigris::counties(state = c('01', '12', '13',
                                          '22', '28','37', '45',
                                          '48',  '51'))

us_counties <- us_counties %>% mutate(
  fips = paste(STATEFP, COUNTYFP, sep= ""),
  fips = str_pad(fips, 5,'left', '0')
)

image_df <- us_counties %>% filter(fips %in% counties)


image_df <- left_join(image_df, scanner, by = c('fips'))

tm_shape(us_counties)+tm_borders()+
  tm_shape(image_df)+
  tm_fill(col = 'Landfall', title = "Landfall Count", palette = 'viridis',
          breaks = c(0,1,3,6,10))+
  # label = c("0", "3 to 5", "6 to 8" ))+
  tm_borders()+
  tm_layout(frame=FALSE, legend.outside = T)# main.title = "Number of Landfalls per County")

