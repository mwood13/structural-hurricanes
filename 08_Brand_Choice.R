# get static variables from logits. 

library(pacman)
p_load(tidyverse, data.table, fastDummies,survival, stats, fixest, broom)

# Balanced panel ---------------------------------------------------------------

df <- fread("Data/Step1_Bal_DF.csv")

# price on purchase Made
log_1 <- feglm(data = df,
               Purchase_Made ~ unit_price|
                 tfl_bin,
               family = 'binomial')

summary(log_1)



# add brand dummies
log_2 <- feglm(data = df,
               Purchase_Made ~ unit_price |
                 brand_descr_short + tfl_bin,
               family = 'binomial')

summary(log_2)

#fixef(log_2)


# add nonwhite, single family home, and large family
# Add large family when there are more than one year.
log_4 <- feglm(data = df,
               Purchase_Made ~ unit_price  +
                 unit_price:Nonwhite + 
                 unit_price:Large_Family+
                 unit_price:Annual_Income_Less_30k
               | brand_descr_short  + tfl_bin,
               family = 'binomial')

summary(log_4)

#fixef(log_4)

# add  brand + brand*demographic (poverty and household size) dummy
log_5 <- feglm(data = df,
               Purchase_Made ~ unit_price  +
                 unit_price:Nonwhite + 
                 unit_price:Large_Family+
                 unit_price:Annual_Income_Less_30k
               | brand_descr_short +
                 brand_descr_short[[Nonwhite]] +
                 brand_descr_short[[Large_Family]] + tfl_bin,
               family = 'binomial',
               glm.iter = 100)

summary(log_5)

#fixef(log_5)

# add brand*size dummy
log_6 <- feglm(data = df,
               Purchase_Made ~ unit_price  +
                 unit_price:Nonwhite + 
                 unit_price:Large_Family+
                 unit_price:Annual_Income_Less_30k
               | 
                 brand_descr_short[[tfl_bin]] + tfl_bin,
               family = 'binomial', 
               glm.iter = 1000)

summary(log_6)

#fixef(log_6)
# add brand-size dummy

log_7 <- feglm(data = df,
               Purchase_Made ~ unit_price  +
                 unit_price:Nonwhite + 
                 unit_price:Large_Family+
                 unit_price:Annual_Income_Less_30k| 
                 brand_descr_short^tfl_bin + tfl_bin,
               family = 'binomial',
               glm.iter = 1000)

summary(log_7)

#fixef(log_7)

# add brand-household dummy

log_8 <- feglm(data = df,
               Purchase_Made ~ unit_price  +
                 unit_price:Nonwhite + 
                 unit_price:Large_Family+
                 unit_price:Annual_Income_Less_30k
               | 
                 brand_descr_short^Household_Cd + tfl_bin,
               family = 'binomial',
               glm.iter = 1000)

summary(log_8)

#fixef(log_8)


log_9 <- feglm(data = df,
               Purchase_Made ~ unit_price +
                 unit_price:Nonwhite +
                 unit_price:Large_Family+
                 unit_price:Annual_Income_Less_30k  |
                 
                 brand_descr_short^Household_Cd[[tfl_bin]] + tfl_bin,
               family = 'binomial',
               combine.quick = F,
               glm.iter = 100)

summary(log_9)

#fixef(log_9)


esttex(log_1,  log_2, log_4, log_5,log_6,
       log_7, log_8,log_9,
       headers =  c("1", "2", "3", "4", "5", "6", "7","8"),
       title = "First Step: Results of Brand Choice Conditional on Size", 
       fitstat = ~n+r2)


saveRDS(log_9, "Results/St1_Bal_rep.RDS")

rm(log_2, log_4, log_5, log_6, log_7, log_8)
gc()


# hurricane logit on balanced panel --------------------------------------------

log_10 <- feglm(data = df,
                Purchase_Made ~ unit_price  +
                  unit_price:Nonwhite +
                  unit_price:Large_Family+
                  unit_price:Annual_Income_Less_30k+
                  any_threat|
                  
                  brand_descr_short^Household_Cd[[tfl_bin]] + tfl_bin,
                family = 'binomial',
                glm.iter = 100,
                mem.clean = T
)

summary(log_10)

log_11 <- feglm(data = df,
                Purchase_Made ~ unit_price  +
                  unit_price:Nonwhite +
                  unit_price:Large_Family + 
                  unit_price:Annual_Income_Less_30k+
                  Threat24 + Threat48 + Threat72 + Threat96 + Threat120|
                  
                  brand_descr_short^Household_Cd[[tfl_bin]] + tfl_bin,
                family = 'binomial',
                glm.iter = 100,
                mem.clean = T
)


summary(log_11)

#saveRDS(log_11, "Results/St1_hur_days_noint.RDS")

log_12 <- feglm(data = df,
                Purchase_Made ~ unit_price  +
                  unit_price:Nonwhite +
                  unit_price:Large_Family+
                  unit_price:Annual_Income_Less_30k+
                  # any_threat + 
                  unit_price:any_threat|
                  
                  brand_descr_short^Household_Cd[[tfl_bin]] + tfl_bin,
                family = 'binomial',
                glm.iter = 100,
                mem.clean = T,
                combine.quick = F
)

summary(log_12)

saveRDS(log_12, "Results/St1_Bal_hur.RDS")

log_13 <- feglm(data = df,
                Purchase_Made ~ unit_price  +
                  unit_price:Nonwhite +
                  unit_price:Large_Family + 
                  unit_price:Annual_Income_Less_30k+
                  #any_threat+
                  unit_price:Threat24 + 
                  unit_price:Threat48 + 
                  unit_price:Threat72 +
                  unit_price:Threat96 + 
                  unit_price:Threat120|
                  brand_descr_short^Household_Cd[[tfl_bin]] + tfl_bin,
                family = 'binomial',
                glm.iter = 100,
                mem.clean = T,
                combine.quick = T
)

summary(log_13)

esttex(log_9, log_12, log_13,
       headers =  c("1", "2", "3"),
       title = "First Step: Results of Brand Choice Conditional on Size", 
       fitstat = ~n+r2)
