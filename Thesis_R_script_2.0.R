complete_data <- Response_Data #renames response data as complete data 
View (complete_data)
names(complete_data) #gives you titles of variables



## Figure out how many people completed all the questions of my questionnaire ##
complete_data$complete_rel_loc_swb <- complete.cases(complete_data[, c("CRSi7 + 20_1", "CRSi7 + 20_2", "CRSi7 + 20_3", "CRSi7 + 20_4", "CRSi7 + 20_5", 
                                                                       "CRSi7 + 20_6", "Personal Mastery_1", "Personal Mastery_2", "Personal Mastery_3",
                                                                       "Personal Mastery_4", "Personal Mastery_5", "Personal Mastery_6", "Personal Mastery_7",
                                                                       "Life Satisfaction_1", "Life Satisfaction_2", "Life Satisfaction_3", "Life Satisfaction_4",
                                                                       "Life Satisfaction_5", "PA Scale_1", "PA Scale_2", "PA Scale_3", "PA Scale_4", "PA Scale_5",
                                                                       "PA Scale_6", "PA Scale_7", "PA Scale_8", "PA Scale_9", "PA Scale_10")])

table(complete_data$complete_rel_loc_swb) #gives true and false -> true = 315, so 315 people completed all my questions

mean(complete_data$complete_rel_loc_swb) * 100 #gives percentage -> 61.3%



## Create a subset of the usable participants ##
my_data_plus_preview <- complete_data[complete_data$complete_rel_loc_swb == TRUE, ]
table(my_data_plus_preview$complete_rel_loc_swb) #315 people completed my questions (plus survey preview trials)



## Exclude the survey preview trials and just keep actual participant data ##
my_data <- my_data_plus_preview[my_data_plus_preview$Status == "IP Address", ]

table(my_data$Status) #gives the number of actual participants that completed my entire questionnaires (excluding preview trials) #n = 296

View(my_data)



## Determining oldest aged participant, sd, and gender distribution ##
max(my_data$Age) #maximum age = 82

my_data$Age <- as.numeric(my_data$Age) #convert the age column from non-numeric to numeric
my_data$Age[my_data$Age > 100] <- NA #remove the person that mistakenly included their birth year instead of their age 
summary(my_data$Age) #mean age = 31.81

sd(my_data$Age, na.rm = TRUE) #standard deviation for age = 13.7

table(my_data$'Gender Identity') #190 female, 104 male, 2 non-binary 



## Converting labels into numeric information and then combining all items for a questionnaire into one variable ##
install.packages("dplyr")
library(dplyr)

my_data$'CRSi7 + 20_1' <- recode(my_data$`CRSi7 + 20_1`,
                                 "Never" = 1,
                                 "Rarely" = 2,
                                 "Occasionally" = 3,
                                 "Often" = 4,
                                 "Very often" = 5)
my_data$'CRSi7 + 20_2' <- recode(my_data$`CRSi7 + 20_2`,
                                 "Never" = 1,
                                 "Rarely" = 2,
                                 "Occasionally" = 3,
                                 "Often" = 4,
                                 "Very often" = 5)
my_data$'CRSi7 + 20_3' <- recode(my_data$`CRSi7 + 20_3`,
                                 "Never" = 1,
                                 "Rarely" = 2,
                                 "Occasionally" = 3,
                                 "Often" = 4,
                                 "Very often" = 5)
my_data$'CRSi7 + 20_4' <- recode(my_data$`CRSi7 + 20_4`,
                                 "Never" = 1,
                                 "Rarely" = 2,
                                 "Occasionally" = 3,
                                 "Often" = 4,
                                 "Very often" = 5)
my_data$'CRSi7 + 20_5' <- recode(my_data$`CRSi7 + 20_5`,
                                 "Never" = 1,
                                 "Rarely" = 2,
                                 "Occasionally" = 3,
                                 "Often" = 4,
                                 "Very often" = 5)
my_data$'CRSi7 + 20_6' <- recode(my_data$`CRSi7 + 20_6`,
                                 "Never" = 1,
                                 "Rarely" = 2,
                                 "Occasionally" = 3,
                                 "Often" = 4,
                                 "Very often" = 5)
my_data$religiosity <- rowMeans(my_data[, c("CRSi7 + 20_1", "CRSi7 + 20_2", "CRSi7 + 20_3", "CRSi7 + 20_4", "CRSi7 + 20_5", "CRSi7 + 20_6")], na.rm = TRUE)


my_data$`Personal Mastery_1` <- recode(my_data$`Personal Mastery_1`,
                                       "Strongly Agree" = 1,
                                       "Agree" = 2,
                                       "Disagree" = 3,
                                       "Strongly disagree" = 4)
my_data$`Personal Mastery_2` <- recode(my_data$`Personal Mastery_2`,
                                       "Strongly Agree" = 1,
                                       "Agree" = 2,
                                       "Disagree" = 3,
                                       "Strongly disagree" = 4)
my_data$`Personal Mastery_3` <- recode(my_data$`Personal Mastery_3`,
                                       "Strongly Agree" = 1,
                                       "Agree" = 2,
                                       "Disagree" = 3,
                                       "Strongly disagree" = 4)
my_data$`Personal Mastery_4` <- recode(my_data$`Personal Mastery_4`,
                                       "Strongly Agree" = 1,
                                       "Agree" = 2,
                                       "Disagree" = 3,
                                       "Strongly disagree" = 4)
my_data$`Personal Mastery_5` <- recode(my_data$`Personal Mastery_5`,
                                       "Strongly Agree" = 1,
                                       "Agree" = 2,
                                       "Disagree" = 3,
                                       "Strongly disagree" = 4)
my_data$`Personal Mastery_7` <- recode(my_data$`Personal Mastery_7`,
                                       "Strongly Agree" = 1,
                                       "Agree" = 2,
                                       "Disagree" = 3,
                                       "Strongly disagree" = 4)
my_data$`Personal Mastery_4` <- 5 - my_data$`Personal Mastery_4`  #reverse coding items 4 and 6 so a higher score indicated higher internal LOC
my_data$`Personal Mastery_6` <- 5 - my_data$`Personal Mastery_6`
my_data$internal_loc <- rowMeans(my_data[, c("Personal Mastery_1", "Personal Mastery_2", "Personal Mastery_3", "Personal Mastery_4", "Personal Mastery_5",
                                             "Personal Mastery_6", "Personal Mastery_7")], na.rm = TRUE)

my_data$`Life Satisfaction_1` <- recode(my_data$`Life Satisfaction_1`,
                                        "Strongly disagree" = 1,
                                        "Disagree" = 2,
                                        "Somewhat disagree" = 3,
                                        "Neither disagree or agree" = 4,
                                        "Somewhat agree" = 5,
                                        "Agree" = 6,
                                        "Strongly agree" = 7)
my_data$`Life Satisfaction_2` <- recode(my_data$`Life Satisfaction_2`,
                                        "Strongly disagree" = 1,
                                        "Disagree" = 2,
                                        "Somewhat disagree" = 3,
                                        "Neither disagree or agree" = 4,
                                        "Somewhat agree" = 5,
                                        "Agree" = 6,
                                        "Strongly agree" = 7)
my_data$`Life Satisfaction_3` <- recode(my_data$`Life Satisfaction_3`,
                                        "Strongly disagree" = 1,
                                        "Disagree" = 2,
                                        "Somewhat disagree" = 3,
                                        "Neither disagree or agree" = 4,
                                        "Somewhat agree" = 5,
                                        "Agree" = 6,
                                        "Strongly agree" = 7)
my_data$`Life Satisfaction_4` <- recode(my_data$`Life Satisfaction_4`,
                                        "Strongly disagree" = 1,
                                        "Disagree" = 2,
                                        "Somewhat disagree" = 3,
                                        "Neither disagree or agree" = 4,
                                        "Somewhat agree" = 5,
                                        "Agree" = 6,
                                        "Strongly agree" = 7)
my_data$`Life Satisfaction_5` <- recode(my_data$`Life Satisfaction_5`,
                                        "Strongly disagree" = 1,
                                        "Disagree" = 2,
                                        "Somewhat disagree" = 3,
                                        "Neither disagree or agree" = 4,
                                        "Somewhat agree" = 5,
                                        "Agree" = 6,
                                        "Strongly agree" = 7)
my_data$`PA Scale_1` <- recode(my_data$`PA Scale_1`,
                               "Very slightly or not at all" = 1,
                               "A little" = 2,
                               "Moderately" = 3,
                               "Quite a bit" = 4,
                               "Extremely" = 5)
my_data$`PA Scale_2` <- recode(my_data$`PA Scale_2`,
                               "Very slightly or not at all" = 1,
                               "A little" = 2,
                               "Moderately" = 3,
                               "Quite a bit" = 4,
                               "Extremely" = 5)
my_data$`PA Scale_3` <- recode(my_data$`PA Scale_3`,
                               "Very slightly or not at all" = 1,
                               "A little" = 2,
                               "Moderately" = 3,
                               "Quite a bit" = 4,
                               "Extremely" = 5)
my_data$`PA Scale_4` <- recode(my_data$`PA Scale_4`,
                               "Very slightly or not at all" = 1,
                               "A little" = 2,
                               "Moderately" = 3,
                               "Quite a bit" = 4,
                               "Extremely" = 5)
my_data$`PA Scale_5` <- recode(my_data$`PA Scale_5`,
                               "Very slightly or not at all" = 1,
                               "A little" = 2,
                               "Moderately" = 3,
                               "Quite a bit" = 4,
                               "Extremely" = 5)
my_data$`PA Scale_6` <- recode(my_data$`PA Scale_6`,
                               "Very slightly or not at all" = 1,
                               "A little" = 2,
                               "Moderately" = 3,
                               "Quite a bit" = 4,
                               "Extremely" = 5)
my_data$`PA Scale_7` <- recode(my_data$`PA Scale_7`,
                               "Very slightly or not at all" = 1,
                               "A little" = 2,
                               "Moderately" = 3,
                               "Quite a bit" = 4,
                               "Extremely" = 5)
my_data$`PA Scale_8` <- recode(my_data$`PA Scale_8`,
                               "Very slightly or not at all" = 1,
                               "A little" = 2,
                               "Moderately" = 3,
                               "Quite a bit" = 4,
                               "Extremely" = 5)
my_data$`PA Scale_9` <- recode(my_data$`PA Scale_9`,
                               "Very slightly or not at all" = 1,
                               "A little" = 2,
                               "Moderately" = 3,
                               "Quite a bit" = 4,
                               "Extremely" = 5)
my_data$`PA Scale_10` <- recode(my_data$`PA Scale_10`,
                               "Very slightly or not at all" = 1,
                               "A little" = 2,
                               "Moderately" = 3,
                               "Quite a bit" = 4,
                               "Extremely" = 5)
my_data$swls <- rowMeans(my_data[, c("Life Satisfaction_1", "Life Satisfaction_2", "Life Satisfaction_3", "Life Satisfaction_4", "Life Satisfaction_5")], 
                         na.rm = TRUE)  #combining all items of SWLS into one variable 
my_data$pa_scale <- rowMeans(my_data[, c("PA Scale_1", "PA Scale_2", "PA Scale_3", "PA Scale_4", "PA Scale_5", "PA Scale_6", "PA Scale_7", "PA Scale_8",
                                         "PA Scale_9", "PA Scale_10")], na.rm = TRUE)  # combining all items of PA Scale into one variable 
my_data$swls_z <- as.numeric(scale(my_data$swls))  #standardizing the SWLS scale (computing z scores)
my_data$pa_scale_z <- as.numeric(scale(my_data$pa_scale))  #standardizing the PA scale (computing z scores)
my_data$swb <- rowMeans(my_data[, c("swls_z", "pa_scale_z")], na.rm = TRUE)  #combining the SWLS and PA scale into one SWB scale #presented as z score 



## Determining mean and SD of all three variables ##
mean(my_data$religiosity, na.rm = TRUE)
sd(my_data$religiosity, na.rm = TRUE)

mean(my_data$internal_loc, na.rm = TRUE)
sd(my_data$internal_loc, na.rm = TRUE)

mean(my_data$swb, na.rm = TRUE)
sd(my_data$swb, na.rm = TRUE)



## Determining the Cronbach's alpha of all three variables ##
install.packages("psych")
library(psych)

alpha(my_data[, c("CRSi7 + 20_1", "CRSi7 + 20_2", "CRSi7 + 20_3", "CRSi7 + 20_4","CRSi7 + 20_5", "CRSi7 + 20_6")])  
          # Religiosity alpha = 0.83
alpha(my_data[, c("Personal Mastery_1", "Personal Mastery_2", "Personal Mastery_3","Personal Mastery_4", 
                  "Personal Mastery_5", "Personal Mastery_6", "Personal Mastery_7")])
          # internal LOC alpha = 0.77
alpha(my_data[, c("Life Satisfaction_1", "Life Satisfaction_2", "Life Satisfaction_3", "Life Satisfaction_4",
                  "Life Satisfaction_5")])
          # SWLS alpha = 0.85
alpha(my_data[, c("PA Scale_1", "PA Scale_2", "PA Scale_3", "PA Scale_4", "PA Scale_5","PA Scale_6", "PA Scale_7", 
                  "PA Scale_8", "PA Scale_9", "PA Scale_10")])
          # PA scale alpha = 0.85



## Checking Assumptions ##

## Assumption 1: No multicollinearity ##
#First create the linear models
lm_xy <- lm(swb ~ religiosity, data = my_data) #linear model x to y -> total effect -> path c
lm_xm <- lm(internal_loc ~ religiosity, data = my_data) #linear model x to m -> indirect effect pt 1 -> path a
lm_xmy <- lm(swb ~ religiosity + internal_loc, data = my_data) #linear model x + m to y -> indirect effect pt 2 -> paths b and c'

#Then check for multicollinearity
install.packages("car")
library(car)
vif(lm_xmy) #VIF = 1.000391 for both religiosity and internal LOC -> no multicollinearity -> assumption met 

## Assumption 2: Linearity ##
plot(my_data$religiosity, my_data$internal_loc,
     main = "Linearity Check: Path a",
     xlab = "Religiosity",
     ylab = "Internal LOC")
abline(lm(internal_loc ~ religiosity, data = my_data))  #linearity check for path a (religiosity to internal LOC) -> no curvature, assumption met

plot(my_data$religiosity, my_data$swb,
     main = "Linearity Check: Path c'",
     xlab = "Religiosity",
     ylab = "Subjective Well-Being")
abline(lm(swb ~ religiosity, data = my_data))  #linearity check for path c' (religiosity to SWB) -> no curvature, assumption met

plot(my_data$internal_loc, my_data$swb,
     main = "Linearity Check: Path b",
     xlab = "Internal LOC",
     ylab = "Subjective Well-Being")
abline(lm(swb ~ internal_loc, data = my_data))  #linearity check for path b (internal LOC to SWB) -> no curvature, assumption met 

## Assumption 3: Homoscedasticity ##
plot(lm_xm, which = 1,
     main = "Homoscedasticity Check: Path a") #slight heteroscedastic pattern but nothing too extreme -> assumption met 
plot(lm_xmy, which = 1,
     main = "Homoscedasticity Check: Paths b and c'") #homoscedastic pattern -> assumption met 

## Assumption 4: Normality of residuals ##
plot(lm_xm, which = 2,
     main = "Normality Check: Path a") #shows the most deviation out of the three plots, but no dramatic S-shape -> assumption met (??)
plot(lm_xmy, which = 2,
     main = "Normality Check: Paths b and c'") #sticks very close to the line -> assumption met



## Computing the Pearson Correlation ##
cor.test(my_data$religiosity, my_data$swb) 



## Carrying out the mediation analysis ##
#Mediation analysis without bootstrapping
summary(lm_xy)
summary(lm_xm)
summary(lm_xmy)

#With bootstrapping
install.packages("mediation")
library(mediation)

mediation_model <- mediate(model.m = lm_xm,
                           model.y = lm_xmy,
                           sims = 5000,
                           boot = TRUE,
                           mediator = "internal_loc",
                           treat = "religiosity")
summary(mediation_model)
summary (lm_xm)
confint(lm_xm)
summary(lm_xmy)
confint(lm_xmy)


## Computing the BF10 ##
install.packages("BayesFactor")
library(BayesFactor)

bf_xm <- regressionBF(internal_loc ~ religiosity, data = my_data)
extractBF(bf_xm) #path a -> BF10 = 0.1351058 -> less than 1 = evidence for NO effect 

bf_full <-regressionBF(swb ~ religiosity + internal_loc, data = my_data)
bf_reduced <- regressionBF(swb ~ religiosity, data = my_data)
bf_full/bf_reduced #path b -> BF10 = 4.037e+13 -> way more than 10 = evidence for very strong effect -> (???)

bf_xy <- regressionBF(swb ~ religiosity, data = my_data)
extractBF(bf_xy) #path c (total effect) -> BF10 = 0.7757905 -> less than 1 = evidence for NO effect



## Descriptives/Correlation table ##
install.packages("psych")
library(psych)
vars <- my_data [, c("religiosity", "internal_loc", "swb")]
descriptives <- describe(vars)[, c("mean", "sd")]
correlations <- corr.test(vars)
cor_matrix <- round(correlations$r, 2)

table <- cbind(
  descriptives,
  cor_matrix
)
round(table, 2)

install.packages("apaTables")
library(apaTables)
apa.cor.table(vars)




