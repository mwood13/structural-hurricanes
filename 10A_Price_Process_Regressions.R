<<<<<<< HEAD
# run price process regressions. 
library(pacman)
p_load(tidyverse, data.table, fastDummies,survival, stats, fixest, lubridate,
       broom)

df <- fread("Data/Step2_Bal.csv")

lm_96_rep <- feols(data = df,
               om96_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                  lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                 lag1_288_rep + lag1_304_rep + lag1_384_rep+
                 lag1_405_rep +  lag1_811_rep +
                 lag1_1216_rep +lag1_512_rep + lag1_1622_rep 
                 |Household_Cd ,
               cluster = c("Household_Cd", "week_end"),
               combine.quick = F
)

summary(lm_96_rep)

testdf<- data.frame(Household_Cd = df$Household_Cd,
                    lag1_96_rep = df$om96_rep,
                    lag1_101_rep = df$om101_rep,
                    lag1_128_rep = df$om128_rep,
                    lag1_192_rep = df$om192_rep,
                    lag1_202_rep = df$om202_rep,
                    lag1_256_rep = df$om256_rep,
                    lag1_288_rep = df$om288_rep,
                    lag1_304_rep = df$om304_rep,
                    lag1_384_rep = df$om384_rep,
                    lag1_405_rep = df$om405_rep,
                    lag1_512_rep = df$om512_rep,
                    lag1_811_rep = df$om811_rep,
                    lag1_1216_rep = df$om1216_rep,
                    lag1_1622_rep = df$om1622_rep
                    )

df <- df %>% mutate(
  ev96_rep = predict(lm_96_rep, testdf)
)


lm_101_rep <- feols(data = df,
                    om101_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep  +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_101_rep)

df <- df %>% mutate(
  ev101_rep = predict(lm_101_rep, testdf)
)

lm_128_rep <- feols(data = df,
                    om128_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_128_rep)

df <- df %>% mutate(
  ev128_rep = predict(lm_128_rep, testdf)
)


lm_192_rep <- feols(data = df,
                    om192_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_192_rep)

df <- df %>% mutate(
  ev192_rep = predict(lm_192_rep, testdf)
)


lm_202_rep <- feols(data = df,
                    om202_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_202_rep)

df <- df %>% mutate(
  ev202_rep = predict(lm_202_rep, testdf)
)

lm_256_rep <- feols(data = df,
                    om256_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_256_rep)

df <- df %>% mutate(
  ev256_rep = predict(lm_256_rep, testdf)
)

lm_288_rep <- feols(data = df,
                    om288_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_288_rep)

df <- df %>% mutate(
  ev288_rep = predict(lm_288_rep, testdf)
)

lm_304_rep <- feols(data = df,
                    om304_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_304_rep)

df <- df %>% mutate(
  ev304_rep = predict(lm_304_rep, testdf)
)

lm_384_rep <- feols(data = df,
                    om384_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_384_rep)

df <- df %>% mutate(
  ev384_rep = predict(lm_384_rep, testdf)
)

lm_405_rep <- feols(data = df,
                    om405_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_405_rep)

df <- df %>% mutate(
  ev405_rep = predict(lm_405_rep, testdf)
)


lm_512_rep <- feols(data = df,
                    om512_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_512_rep)

df <- df %>% mutate(
  ev512_rep = predict(lm_512_rep, testdf)
)




lm_811_rep <- feols(data = df,
                    om811_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_811_rep)

df <- df %>% mutate(
  ev811_rep = predict(lm_811_rep, testdf)
)


lm_1216_rep <- feols(data = df,
                    om1216_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_1216_rep)

df <- df %>% mutate(
  ev1216_rep = predict(lm_1216_rep, testdf)
)


lm_1622_rep <- feols(data = df,
                     om1622_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                       lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                       lag1_288_rep + lag1_304_rep + lag1_384_rep+
                       lag1_405_rep +  lag1_811_rep +
                       lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                     |Household_Cd ,
                     cluster = c("Household_Cd", "week_end"),
                     combine.quick = F
)

summary(lm_1622_rep)

df <- df %>% mutate(
  ev1622_rep = predict(lm_1622_rep, testdf)
)




esttex(lm_96_rep, lm_101_rep, lm_128_rep, lm_405_rep, 
       headers =  c("96", "101", "128", "405"),
       title = "Second Step: Pricing Process Same for all Households")


# repeat for hurricanes --------------------------------------------------------


lm_96_hur <- feols(data = df,
                   om96_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                     lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                     lag1_288_hur + lag1_304_hur + lag1_384_hur+
                     lag1_405_hur  + lag1_811_hur +
                     lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                   |Household_Cd ,
                   cluster = c("Household_Cd", "week_end"),
                   combine.quick = F
)

summary(lm_96_hur)

testdf<- data.frame(Household_Cd = df$Household_Cd,
                    lag1_96_hur = df$om96_hur,
                    lag1_101_hur = df$om101_hur,
                    lag1_128_hur = df$om128_hur,
                    lag1_192_hur = df$om192_hur,
                    lag1_202_hur = df$om202_hur,
                    lag1_256_hur = df$om256_hur,
                    lag1_288_hur = df$om288_hur,
                    lag1_304_hur = df$om304_hur,
                    lag1_384_hur = df$om384_hur,
                    lag1_405_hur = df$om405_hur,
                    lag1_512_hur = df$om512_hur,
                    lag1_811_hur = df$om811_hur,
                    lag1_1216_hur = df$om1216_hur,
                    lag1_1622_hur = df$om1622_hur
                    )
df <- df %>% mutate(
  ev96_hur = predict(lm_96_hur, testdf)
)


lm_101_hur <- feols(data = df,
                    om101_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                      lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                      lag1_288_hur + lag1_304_hur + lag1_384_hur+
                      lag1_405_hur  + lag1_811_hur +
                      lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_101_hur)

df <- df %>% mutate(
  ev101_hur = predict(lm_101_hur, testdf)
)

lm_128_hur <- feols(data = df,
                    om128_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                      lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                      lag1_288_hur + lag1_304_hur + lag1_384_hur+
                      lag1_405_hur  + lag1_811_hur +
                      lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_128_hur)

df <- df %>% mutate(
  ev128_hur = predict(lm_128_hur, testdf)
)


lm_192_hur <- feols(data = df,
                    om192_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                      lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                      lag1_288_hur + lag1_304_hur + lag1_384_hur+
                      lag1_405_hur  + lag1_811_hur +
                      lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_192_hur)

df <- df %>% mutate(
  ev192_hur = predict(lm_192_hur, testdf)
)


lm_202_hur <- feols(data = df,
                    om202_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                      lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                      lag1_288_hur + lag1_304_hur + lag1_384_hur+
                      lag1_405_hur  + lag1_811_hur +
                      lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_202_hur)

df <- df %>% mutate(
  ev202_hur = predict(lm_202_hur, testdf)
)

lm_256_hur <- feols(data = df,
                    om256_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                      lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                      lag1_288_hur + lag1_304_hur + lag1_384_hur+
                      lag1_405_hur  + lag1_811_hur +
                      lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_256_hur)

df <- df %>% mutate(
  ev256_hur = predict(lm_256_hur, testdf)
)

lm_288_hur <- feols(data = df,
                    om288_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                      lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                      lag1_288_hur + lag1_304_hur + lag1_384_hur+
                      lag1_405_hur  + lag1_811_hur +
                      lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_288_hur)

df <- df %>% mutate(
  ev288_hur = predict(lm_288_hur, testdf)
)

lm_304_hur <- feols(data = df,
                    om304_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                      lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                      lag1_288_hur + lag1_304_hur + lag1_384_hur+
                      lag1_405_hur  + lag1_811_hur +
                      lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_304_hur)

df <- df %>% mutate(
  ev304_hur = predict(lm_304_hur, testdf)
)

lm_384_hur <- feols(data = df,
                    om384_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                      lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                      lag1_288_hur + lag1_304_hur + lag1_384_hur+
                      lag1_405_hur  + lag1_811_hur +
                      lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_384_hur)

df <- df %>% mutate(
  ev384_hur = predict(lm_384_hur, testdf)
)

lm_405_hur <- feols(data = df,
                    om405_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                      lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                      lag1_288_hur + lag1_304_hur + lag1_384_hur+
                      lag1_405_hur  + lag1_811_hur +
                      lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_405_hur)

df <- df %>% mutate(
  ev405_hur = predict(lm_405_hur, testdf)
)


lm_512_hur <- feols(data = df,
                    om512_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                      lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                      lag1_288_hur + lag1_304_hur + lag1_384_hur+
                      lag1_405_hur  + lag1_811_hur +
                      lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_512_hur)

df <- df %>% mutate(
  ev512_hur = predict(lm_512_hur, testdf)
)


lm_811_hur <- feols(data = df,
                    om811_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                      lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                      lag1_288_hur + lag1_304_hur + lag1_384_hur+
                      lag1_405_hur  + lag1_811_hur +
                      lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_811_hur)

df <- df %>% mutate(
  ev811_hur = predict(lm_811_hur, testdf)
)


lm_1216_hur <- feols(data = df,
                     om1216_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                       lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                       lag1_288_hur + lag1_304_hur + lag1_384_hur+
                       lag1_405_hur  + lag1_811_hur +
                       lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                     |Household_Cd ,
                     cluster = c("Household_Cd", "week_end"),
                     combine.quick = F
)

summary(lm_1216_hur)

df <- df %>% mutate(
  ev1216_hur = predict(lm_1216_hur, testdf)
)


lm_1622_hur <- feols(data = df,
                     om1622_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                       lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                       lag1_288_hur + lag1_304_hur + lag1_384_hur+
                       lag1_405_hur  + lag1_811_hur +
                       lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                     |Household_Cd ,
                     cluster = c("Household_Cd", "week_end"),
                     combine.quick = F
)

summary(lm_1622_hur)

df <- df %>% mutate(
  ev1622_hur = predict(lm_1622_hur, testdf)
)





esttex(lm_96_hur, lm_101_hur, lm_128_hur, lm_405_hur, 
       headers =  c("96", "101", "128", "405"),
       title = "Second Step: Pricing Process Same for all Households")



#df <- df[,c(1:30,59:86)]

fwrite(df, "Data/ExpectedPrices.csv")

=======
# run price process regressions. 
library(pacman)
p_load(tidyverse, data.table, fastDummies,survival, stats, fixest, lubridate,
       broom)

df <- fread("Data/Step2_Bal.csv")

lm_96_rep <- feols(data = df,
               om96_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                  lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                 lag1_288_rep + lag1_304_rep + lag1_384_rep+
                 lag1_405_rep +  lag1_811_rep +
                 lag1_1216_rep +lag1_512_rep + lag1_1622_rep 
                 |Household_Cd ,
               cluster = c("Household_Cd", "week_end"),
               combine.quick = F
)

summary(lm_96_rep)

testdf<- data.frame(Household_Cd = df$Household_Cd,
                    lag1_96_rep = df$om96_rep,
                    lag1_101_rep = df$om101_rep,
                    lag1_128_rep = df$om128_rep,
                    lag1_192_rep = df$om192_rep,
                    lag1_202_rep = df$om202_rep,
                    lag1_256_rep = df$om256_rep,
                    lag1_288_rep = df$om288_rep,
                    lag1_304_rep = df$om304_rep,
                    lag1_384_rep = df$om384_rep,
                    lag1_405_rep = df$om405_rep,
                    lag1_512_rep = df$om512_rep,
                    lag1_811_rep = df$om811_rep,
                    lag1_1216_rep = df$om1216_rep,
                    lag1_1622_rep = df$om1622_rep
                    )

df <- df %>% mutate(
  ev96_rep = predict(lm_96_rep, testdf)
)


lm_101_rep <- feols(data = df,
                    om101_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep  +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_101_rep)

df <- df %>% mutate(
  ev101_rep = predict(lm_101_rep, testdf)
)

lm_128_rep <- feols(data = df,
                    om128_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_128_rep)

df <- df %>% mutate(
  ev128_rep = predict(lm_128_rep, testdf)
)


lm_192_rep <- feols(data = df,
                    om192_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_192_rep)

df <- df %>% mutate(
  ev192_rep = predict(lm_192_rep, testdf)
)


lm_202_rep <- feols(data = df,
                    om202_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_202_rep)

df <- df %>% mutate(
  ev202_rep = predict(lm_202_rep, testdf)
)

lm_256_rep <- feols(data = df,
                    om256_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_256_rep)

df <- df %>% mutate(
  ev256_rep = predict(lm_256_rep, testdf)
)

lm_288_rep <- feols(data = df,
                    om288_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_288_rep)

df <- df %>% mutate(
  ev288_rep = predict(lm_288_rep, testdf)
)

lm_304_rep <- feols(data = df,
                    om304_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_304_rep)

df <- df %>% mutate(
  ev304_rep = predict(lm_304_rep, testdf)
)

lm_384_rep <- feols(data = df,
                    om384_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_384_rep)

df <- df %>% mutate(
  ev384_rep = predict(lm_384_rep, testdf)
)

lm_405_rep <- feols(data = df,
                    om405_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_405_rep)

df <- df %>% mutate(
  ev405_rep = predict(lm_405_rep, testdf)
)


lm_512_rep <- feols(data = df,
                    om512_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_512_rep)

df <- df %>% mutate(
  ev512_rep = predict(lm_512_rep, testdf)
)




lm_811_rep <- feols(data = df,
                    om811_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_811_rep)

df <- df %>% mutate(
  ev811_rep = predict(lm_811_rep, testdf)
)


lm_1216_rep <- feols(data = df,
                    om1216_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                      lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                      lag1_288_rep + lag1_304_rep + lag1_384_rep+
                      lag1_405_rep +  lag1_811_rep +
                      lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_1216_rep)

df <- df %>% mutate(
  ev1216_rep = predict(lm_1216_rep, testdf)
)


lm_1622_rep <- feols(data = df,
                     om1622_rep ~ lag1_96_rep + lag1_101_rep + lag1_128_rep +
                       lag1_192_rep +lag1_202_rep + lag1_256_rep + 
                       lag1_288_rep + lag1_304_rep + lag1_384_rep+
                       lag1_405_rep +  lag1_811_rep +
                       lag1_1216_rep +lag1_512_rep + lag1_1622_rep
                     |Household_Cd ,
                     cluster = c("Household_Cd", "week_end"),
                     combine.quick = F
)

summary(lm_1622_rep)

df <- df %>% mutate(
  ev1622_rep = predict(lm_1622_rep, testdf)
)




esttex(lm_96_rep, lm_101_rep, lm_128_rep, lm_405_rep, 
       headers =  c("96", "101", "128", "405"),
       title = "Second Step: Pricing Process Same for all Households")


# repeat for hurricanes --------------------------------------------------------


lm_96_hur <- feols(data = df,
                   om96_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                     lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                     lag1_288_hur + lag1_304_hur + lag1_384_hur+
                     lag1_405_hur  + lag1_811_hur +
                     lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                   |Household_Cd ,
                   cluster = c("Household_Cd", "week_end"),
                   combine.quick = F
)

summary(lm_96_hur)

testdf<- data.frame(Household_Cd = df$Household_Cd,
                    lag1_96_hur = df$om96_hur,
                    lag1_101_hur = df$om101_hur,
                    lag1_128_hur = df$om128_hur,
                    lag1_192_hur = df$om192_hur,
                    lag1_202_hur = df$om202_hur,
                    lag1_256_hur = df$om256_hur,
                    lag1_288_hur = df$om288_hur,
                    lag1_304_hur = df$om304_hur,
                    lag1_384_hur = df$om384_hur,
                    lag1_405_hur = df$om405_hur,
                    lag1_512_hur = df$om512_hur,
                    lag1_811_hur = df$om811_hur,
                    lag1_1216_hur = df$om1216_hur,
                    lag1_1622_hur = df$om1622_hur
                    )
df <- df %>% mutate(
  ev96_hur = predict(lm_96_hur, testdf)
)


lm_101_hur <- feols(data = df,
                    om101_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                      lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                      lag1_288_hur + lag1_304_hur + lag1_384_hur+
                      lag1_405_hur  + lag1_811_hur +
                      lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_101_hur)

df <- df %>% mutate(
  ev101_hur = predict(lm_101_hur, testdf)
)

lm_128_hur <- feols(data = df,
                    om128_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                      lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                      lag1_288_hur + lag1_304_hur + lag1_384_hur+
                      lag1_405_hur  + lag1_811_hur +
                      lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_128_hur)

df <- df %>% mutate(
  ev128_hur = predict(lm_128_hur, testdf)
)


lm_192_hur <- feols(data = df,
                    om192_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                      lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                      lag1_288_hur + lag1_304_hur + lag1_384_hur+
                      lag1_405_hur  + lag1_811_hur +
                      lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_192_hur)

df <- df %>% mutate(
  ev192_hur = predict(lm_192_hur, testdf)
)


lm_202_hur <- feols(data = df,
                    om202_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                      lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                      lag1_288_hur + lag1_304_hur + lag1_384_hur+
                      lag1_405_hur  + lag1_811_hur +
                      lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_202_hur)

df <- df %>% mutate(
  ev202_hur = predict(lm_202_hur, testdf)
)

lm_256_hur <- feols(data = df,
                    om256_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                      lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                      lag1_288_hur + lag1_304_hur + lag1_384_hur+
                      lag1_405_hur  + lag1_811_hur +
                      lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_256_hur)

df <- df %>% mutate(
  ev256_hur = predict(lm_256_hur, testdf)
)

lm_288_hur <- feols(data = df,
                    om288_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                      lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                      lag1_288_hur + lag1_304_hur + lag1_384_hur+
                      lag1_405_hur  + lag1_811_hur +
                      lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_288_hur)

df <- df %>% mutate(
  ev288_hur = predict(lm_288_hur, testdf)
)

lm_304_hur <- feols(data = df,
                    om304_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                      lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                      lag1_288_hur + lag1_304_hur + lag1_384_hur+
                      lag1_405_hur  + lag1_811_hur +
                      lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_304_hur)

df <- df %>% mutate(
  ev304_hur = predict(lm_304_hur, testdf)
)

lm_384_hur <- feols(data = df,
                    om384_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                      lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                      lag1_288_hur + lag1_304_hur + lag1_384_hur+
                      lag1_405_hur  + lag1_811_hur +
                      lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_384_hur)

df <- df %>% mutate(
  ev384_hur = predict(lm_384_hur, testdf)
)

lm_405_hur <- feols(data = df,
                    om405_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                      lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                      lag1_288_hur + lag1_304_hur + lag1_384_hur+
                      lag1_405_hur  + lag1_811_hur +
                      lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_405_hur)

df <- df %>% mutate(
  ev405_hur = predict(lm_405_hur, testdf)
)


lm_512_hur <- feols(data = df,
                    om512_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                      lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                      lag1_288_hur + lag1_304_hur + lag1_384_hur+
                      lag1_405_hur  + lag1_811_hur +
                      lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_512_hur)

df <- df %>% mutate(
  ev512_hur = predict(lm_512_hur, testdf)
)


lm_811_hur <- feols(data = df,
                    om811_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                      lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                      lag1_288_hur + lag1_304_hur + lag1_384_hur+
                      lag1_405_hur  + lag1_811_hur +
                      lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                    |Household_Cd ,
                    cluster = c("Household_Cd", "week_end"),
                    combine.quick = F
)

summary(lm_811_hur)

df <- df %>% mutate(
  ev811_hur = predict(lm_811_hur, testdf)
)


lm_1216_hur <- feols(data = df,
                     om1216_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                       lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                       lag1_288_hur + lag1_304_hur + lag1_384_hur+
                       lag1_405_hur  + lag1_811_hur +
                       lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                     |Household_Cd ,
                     cluster = c("Household_Cd", "week_end"),
                     combine.quick = F
)

summary(lm_1216_hur)

df <- df %>% mutate(
  ev1216_hur = predict(lm_1216_hur, testdf)
)


lm_1622_hur <- feols(data = df,
                     om1622_hur ~ lag1_96_hur + lag1_101_hur + lag1_128_hur +
                       lag1_192_hur +lag1_202_hur + lag1_256_hur + 
                       lag1_288_hur + lag1_304_hur + lag1_384_hur+
                       lag1_405_hur  + lag1_811_hur +
                       lag1_1216_hur +lag1_512_hur + lag1_1622_hur
                     |Household_Cd ,
                     cluster = c("Household_Cd", "week_end"),
                     combine.quick = F
)

summary(lm_1622_hur)

df <- df %>% mutate(
  ev1622_hur = predict(lm_1622_hur, testdf)
)





esttex(lm_96_hur, lm_101_hur, lm_128_hur, lm_405_hur, 
       headers =  c("96", "101", "128", "405"),
       title = "Second Step: Pricing Process Same for all Households")



#df <- df[,c(1:30,59:86)]

fwrite(df, "Data/ExpectedPrices.csv")

>>>>>>> 607fa7880706d4bd7031eda6172564e2fe9dcb84
