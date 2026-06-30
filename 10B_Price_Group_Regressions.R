<<<<<<< HEAD
# run price process regressions. 
library(pacman)
p_load(tidyverse, data.table, fastDummies,survival, stats, fixest, lubridate,
       broom)

df_all <- fread("Data/Step2_Bal.csv")

df_st1 <- fread("Data/Step1_Bal_DF.csv")

df_st1 <- df_st1 %>% group_by(Household_Cd) %>% summarise(
  sq_ft_group = head(sq_ft_group, 1L)
)

df_all <- left_join(df_all, df_st1, by = "Household_Cd")

rm(df_st1)
gc()

# smallest house county --------------------------------------------------------
df <- df_all %>% subset(sq_ft_group == 1)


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
       title = "Second Step: Pricing Process for Small House Size")



#df <- df[,c(1:30,59:86)]

fwrite(df, "Data/ExpectedPrices_small.csv")

# medium house county --------------------------------------------------------
df <- df_all %>% subset(sq_ft_group == 2)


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
       title = "Second Step: Pricing Process for Medium House Size")



#df <- df[,c(1:30,59:86)]

fwrite(df, "Data/ExpectedPrices_medium.csv")


#  large hosue size ----------------------------------------------------------
df <- df_all %>% subset(sq_ft_group == 3)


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
       title = "Second Step: Pricing Process for Large Houses")



#df <- df[,c(1:30,59:86)]

fwrite(df, "Data/ExpectedPrices_large.csv")


# largest hosues  -------------------------------------------------------
df <- df_all %>% subset(sq_ft_group == 4)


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
       title = "Second Step: Pricing Process for largest houses")



#df <- df[,c(1:30,59:86)]

fwrite(df, "Data/ExpectedPrices_xlarge.csv")
=======
# run price process regressions. 
library(pacman)
p_load(tidyverse, data.table, fastDummies,survival, stats, fixest, lubridate,
       broom)

df_all <- fread("Data/Step2_Bal.csv")

df_st1 <- fread("Data/Step1_Bal_DF.csv")

df_st1 <- df_st1 %>% group_by(Household_Cd) %>% summarise(
  sq_ft_group = head(sq_ft_group, 1L)
)

df_all <- left_join(df_all, df_st1, by = "Household_Cd")

rm(df_st1)
gc()

# smallest house county --------------------------------------------------------
df <- df_all %>% subset(sq_ft_group == 1)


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
       title = "Second Step: Pricing Process for Small House Size")



#df <- df[,c(1:30,59:86)]

fwrite(df, "Data/ExpectedPrices_small.csv")

# medium house county --------------------------------------------------------
df <- df_all %>% subset(sq_ft_group == 2)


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
       title = "Second Step: Pricing Process for Medium House Size")



#df <- df[,c(1:30,59:86)]

fwrite(df, "Data/ExpectedPrices_medium.csv")


#  large hosue size ----------------------------------------------------------
df <- df_all %>% subset(sq_ft_group == 3)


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
       title = "Second Step: Pricing Process for Large Houses")



#df <- df[,c(1:30,59:86)]

fwrite(df, "Data/ExpectedPrices_large.csv")


# largest hosues  -------------------------------------------------------
df <- df_all %>% subset(sq_ft_group == 4)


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
       title = "Second Step: Pricing Process for largest houses")



#df <- df[,c(1:30,59:86)]

fwrite(df, "Data/ExpectedPrices_xlarge.csv")
>>>>>>> 607fa7880706d4bd7031eda6172564e2fe9dcb84
