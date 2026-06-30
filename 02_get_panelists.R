# Get Panelists. for each year. and save as separate years for now. 
library(data.table)
library(tidyverse)

# load in all products must get from Talapas and then delete afterwards.
panel_08 <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\panelists_2008.tsv", header=TRUE,sep="\t")
panel_09 <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\panelists_2009.tsv", header=TRUE,sep="\t")
panel_10 <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\panelists_2010.tsv", header=TRUE,sep="\t")
panel_11 <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\panelists_2011.tsv", header=TRUE,sep="\t")
panel_12 <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\panelists_2012.tsv", header=TRUE,sep="\t")
panel_13 <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\panelists_2013.tsv", header=TRUE,sep="\t")
panel_14 <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\panelists_2014.tsv", header=TRUE,sep="\t")
panel_15 <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\panelists_2015.tsv", header=TRUE,sep="\t")
panel_16 <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Panel\\panelists_2016.tsv", header=TRUE,sep="\t")

# Filter for individuals who live in the southeast. 
southeast <- c('TX', 'LA', 'MS', 'AL', 'FL', 'GA', 'SC', 'NC')

panel_08 <- subset(panel_08, panel_08$Fips_State_Desc  %in%southeast)
panel_09 <- subset(panel_09, panel_09$Fips_State_Desc %in% southeast)
panel_10 <- subset(panel_10, panel_10$Fips_State_Desc %in% southeast)
panel_11 <- subset(panel_11, panel_11$Fips_State_Desc %in% southeast)
panel_12 <- subset(panel_12, panel_12$Fips_State_Desc %in% southeast)
panel_13 <- subset(panel_13, panel_13$Fips_State_Desc %in% southeast)
panel_14 <- subset(panel_14, panel_14$Fips_State_Desc %in% southeast)
panel_15 <- subset(panel_15, panel_15$Fips_State_Desc %in% southeast)
panel_16 <- subset(panel_16, panel_16$Fips_State_Desc %in% southeast)


# Combine for full panel

full_panel <- rbind(panel_08,panel_09)
full_panel <- rbind(full_panel, panel_10)
full_panel <- rbind(full_panel, panel_11)
full_panel <- rbind(full_panel, panel_12)
full_panel <- rbind(full_panel, panel_13)
full_panel <- rbind(full_panel, panel_14)
full_panel <- rbind(full_panel, panel_15)
full_panel <- rbind(full_panel, panel_16)

# filter for columns I need
# Household id, year, income, size, type of residence, race, state, county
final_panel <- full_panel[,c(1,2,5,6,7,21,22,24,26)]


length(unique(full_panel$Household_Cd))
# 37,396 panelists in the southeast over 9 years

# save full panel
write.csv(final_panel, "Data/all_panelists.csv", row.names = FALSE)
rm(full_panel,final_panel)


# Create Balanced Panel
panelist_08 <- unique(panel_08$Household_Cd)
panelist_09 <- unique(panel_09$Household_Cd)
panelist_10 <- unique(panel_10$Household_Cd)
panelist_11 <- unique(panel_11$Household_Cd)
panelist_12 <- unique(panel_12$Household_Cd)
panelist_13 <- unique(panel_13$Household_Cd)
panelist_14 <- unique(panel_14$Household_Cd)
panelist_15 <- unique(panel_15$Household_Cd)
panelist_16 <- unique(panel_16$Household_Cd)


# filter for those who are in the data set the entire time. 
panel_08_nev_leave <- subset(panel_08,
                             panel_08$Household_Cd %in% panelist_09 & panel_08$Household_Cd %in% panelist_10 &
                               panel_08$Household_Cd %in% panelist_11 & panel_08$Household_Cd %in% panelist_12 &
                               panel_08$Household_Cd %in% panelist_13 & panel_08$Household_Cd %in% panelist_14 &
                               panel_08$Household_Cd %in% panelist_15 & panel_08$Household_Cd %in% panelist_16)

neve_leavers <- panel_08_nev_leave$Household_Cd
# 4,519

panel_09_nev_leave <- subset(panel_09, Household_Cd %in% neve_leavers)
panel_10_nev_leave <- subset(panel_10, panel_10$Household_Cd %in% neve_leavers)
panel_11_nev_leave <- subset(panel_11, panel_11$Household_Cd %in% neve_leavers)
panel_12_nev_leave <- subset(panel_12, panel_12$Household_Cd %in% neve_leavers)
panel_13_nev_leave <- subset(panel_13, panel_13$Household_Cd %in% neve_leavers)
panel_14_nev_leave <- subset(panel_14, panel_14$Household_Cd %in% neve_leavers)
panel_15_nev_leave <- subset(panel_15, panel_15$Household_Cd %in% neve_leavers)
panel_16_nev_leave <- subset(panel_16, panel_16$Household_Cd %in% neve_leavers)


# Combine in to one data frame
full_panel <- rbind(panel_08_nev_leave,panel_09_nev_leave)
full_panel <- rbind(full_panel, panel_10_nev_leave)
full_panel <- rbind(full_panel, panel_11_nev_leave)
full_panel <- rbind(full_panel, panel_12_nev_leave)
full_panel <- rbind(full_panel, panel_13_nev_leave)
full_panel <- rbind(full_panel, panel_14_nev_leave)
full_panel <- rbind(full_panel, panel_15_nev_leave)
full_panel <- rbind(full_panel, panel_16_nev_leave)

# filter for columns I need
final_panel <- full_panel[,c(1,2,5,6,7,21,22,24,26)]

length(unique(final_panel$Household_Cd))
# 4519

#save as a csv. 
fwrite(final_panel, "Data/bal_panelists.csv", row.names = FALSE)


