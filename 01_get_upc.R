# get bottled water UPCs

library(data.table)
library(tidyverse)

# load in all products must get from talapas and then delete afterwards.
products <- fread("C:\\Users\\mwood1\\Documents\\Raw Data\\Neilsen\\Scanner\\products.tsv", header=TRUE,sep="\t")

# Filter for only bottled water
products <- subset(products, product_module_code =='1487' & product_group_code=='1508')


multi_pack <- subset(products, multi > 1)
multi_pack <- subset(multi_pack, size1_units == "OZ")

# bottles per pack
summary(multi_pack$multi)
sd(multi_pack$multi)

# ounces per bottle
summary(multi_pack$size1_amount)
sd(multi_pack$size1_amount)

gallons <- subset(products, multi==1 & size1_amount == 128)


multi_and_gal <- subset(products, multi > 1 | (multi==1 & size1_amount == 128))
# same observations as multi + gallon

multi_and_gal <- subset(multi_and_gal, size1_units == "OZ")
u_bound <- mean(multi_pack$size1_amount) + 3*sd(multi_pack$size1_amount)
l_bound <- mean(multi_pack$size1_amount) - 3*sd(multi_pack$size1_amount)

# keep upc, upc version, brand_descr, multi, size 1 amount
prod_final <- multi_and_gal[,c(1,2,10,11,12, 14)]
prod_final <- subset(prod_final, size1_amount >=8)

rm(products,multi_pack)

fwrite(prod_final, "Data/products.csv", row.names =FALSE)
