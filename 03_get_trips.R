# get trips for the individuals In the states being analyzed. 
library(data.table)
library(tidyverse)

# load in panelists for merging.
panel <- read.csv("Data/bal_panelists.csv")

trips_08 <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\trips_2008.tsv", header=TRUE,sep="\t")
trips_09 <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\trips_2009.tsv", header=TRUE,sep="\t")
trips_10 <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\trips_2010.tsv", header=TRUE,sep="\t")
trips_11 <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\trips_2011.tsv", header=TRUE,sep="\t")
trips_12 <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\trips_2012.tsv", header=TRUE,sep="\t")
trips_13 <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\trips_2013.tsv", header=TRUE,sep="\t")
trips_14 <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\trips_2014.tsv", header=TRUE,sep="\t")
trips_15 <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\trips_2015.tsv", header=TRUE,sep="\t")
trips_16 <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\trips_2016.tsv", header=TRUE,sep="\t")


# Remove method of payment variable from 2013-2016
trips_13 <- trips_13[,c(1:8)]
trips_14 <- trips_14[,c(1:8)]
trips_15 <- trips_15[,c(1:8)]
trips_16 <- trips_16[,c(1:8)]

all_trips <- rbind(trips_08, trips_09)
all_trips <- rbind(all_trips, trips_10)
all_trips <- rbind(all_trips, trips_11)
all_trips <- rbind(all_trips, trips_12)
all_trips <- rbind(all_trips, trips_13)
all_trips <- rbind(all_trips, trips_14)
all_trips <- rbind(all_trips, trips_15)
all_trips <- rbind(all_trips, trips_16)

# filter for only the columns I need. 
final_trips <- all_trips[,c(1:6)]

rm(all_trips, trips_08, trips_09, trips_10, trips_11, trips_12, trips_13, trips_14, trips_15, trips_16)
gc()

hhid <- unique(panel$Household_Cd)

final_trips <- subset(final_trips, household_code %in% hhid)

# pull in retailer information and only keep grocery and mass merchandiser trips.
retailer <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\retailers.tsv")
g_and_m <- subset(retailer, channel_type == "Beverage Store" | channel_type == "Bodega" | 
                    channel_type=="Grocery" | channel_type == "Warehouse Club")
codes <- g_and_m$retailer_code

sub_trips <- subset(final_trips, final_trips$retailer_code %in% codes) 

rm(final_trips, g_and_m)

# merge to get all trips that each household went on during the entirety of the data. 
merged_df <- left_join(panel, sub_trips, by = c("Household_Cd"= "household_code", "Panel_Year"="panel_year"))

# Save data
write.csv(merged_df, "Data/bal_trips.csv", row.names=FALSE)

