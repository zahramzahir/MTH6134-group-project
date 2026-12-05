# WEEK 9 - CONTINGENCY TABLES II

#Following on from Week 8 (contingency_tables.R), which showed injury is
#linked to training load but not position. Age was linked to injury in
#the binomial models, so here I swap position for age and do the same
#log-linear steps on age group x training load x injury.

#Read in the data
players <- read.csv("league_players.csv")

#Injured as a factor (No/Yes), same as Week 8
players$injured_f <- factor(players$injured, levels = c(0, 1),
                            labels = c("No", "Yes"))

#Training load grouped the same way as Week 8 (only 20 players have load 1)
players$load_group <- cut(players$training_load,
                          breaks = c(0, 2, 3, 5),
                          labels = c("Low", "Medium", "High"))

#Age grouped into three bands of similar size (ages go from 17 to 36)
players$age_group <- cut(players$age,
                         breaks = c(0, 22, 26, 40),
                         labels = c("17-22", "23-26", "27-36"))
table(players$age_group)   # 160, 246, 214 players

#TWO-WAY TABLE: AGE GROUP AND INJURY

age_tab <- table(players$age_group, players$injured_f)
age_tab
round(prop.table(age_tab, margin = 1), 3)#proportion injured in each age group

age_test <- chisq.test(age_tab)
age_test
round(age_test$expected, 1)   # all expected counts above 5, so the test is OK
#X^2 = 12.54 on 2 df, p = 0.002 -> injury is linked to age
#Injured: 11.9% (17-22), 16.7% (23-26), 25.7% (27-36)

#THREE-WAY TABLE: AGE GROUP, TRAINING LOAD AND INJURY

#Count every combination (one row per cell)
ct3 <- as.data.frame(xtabs(~ age_group + load_group + injured_f,
                           data = players))
names(ct3) <- c("age_group", "load_group", "injured", "Freq")
ftable(xtabs(Freq ~ age_group + load_group + injured, data = ct3))

#Proportion injured for each age group and load group
round(prop.table(xtabs(Freq ~ age_group + load_group + injured, data = ct3),
                 margin = c(1, 2))[, , "Yes"], 3)

#Start with the saturated model (all interactions)
ct_sat <- glm(Freq ~ age_group * load_group * injured,
              family = poisson, data = ct3)

#Is the three-way interaction needed?
drop1(ct_sat, test = "Chisq")
# No (p = 0.095), so the effect of training load on injury doesn't clearly
# change with age

#Drop it and check the two-way interactions
ct_2way <- update(ct_sat, . ~ . - age_group:load_group:injured)
drop1(ct_2way, test = "Chisq")
# age_group:load_group not needed (p = 0.65)
# age_group:injured needed (p = 0.004)
# load_group:injured needed (p = 0.002)

#Drop age_group:load_group
ct_final <- update(ct_2way, . ~ . - age_group:load_group)
drop1(ct_final, test = "Chisq")
# both remaining interactions are needed (p = 0.002 and p = 0.001)

#Compare the models
AIC(ct_sat, ct_2way, ct_final)   # final model has the lowest AIC


#Does the final model fit?
deviance(ct_final); df.residual(ct_final)
pchisq(deviance(ct_final), df.residual(ct_final), lower.tail = FALSE)
# Deviance 10.38 on 8 df, p = 0.24 -> fits well

#Pearson residuals
ct_res <- residuals(ct_final, type = "pearson")
sum(ct_res^2)
range(ct_res)   # between -1.5 and 1.3, so no badly fitted cells

#Observed vs fitted counts
cbind(ct3, Fitted = round(fitted(ct_final), 1))
#only one fitted count is under 5 (17-22, low load, injured: 3.0)


#Odds ratios: exp() of the :injuredYes terms
summary(ct_final)
or_rows <- c("age_group23-26:injuredYes", "age_group27-36:injuredYes",
             "load_groupMedium:injuredYes", "load_groupHigh:injuredYes")
round(exp(cbind(OR = coef(ct_final)[or_rows],
                confint.default(ct_final)[or_rows, ])), 2)
#Same training load, compared with ages 17-22, odds of injury are:
#1.5x for 23-26 (95% CI 0.83 to 2.66)
#2.6x for 27-36 (95% CI 1.45 to 4.53)
#Same age, compared with low load, odds of injury are:
#1.4x for medium load (95% CI 0.78 to 2.59)
#2.6x for high load   (95% CI 1.47 to 4.65)

#Independence graph: age group - injury - training load
#(age and training load are independent given injury; injury is linked
#to both). The training load odds ratios are the same as Week 8.

#LINK WITH LOGISTIC REGRESSION

#A logistic model with injury as the response should give the same
#estimates as the :injuredYes terms in the two-way model (ct_2way)
logit_check <- glm(injured ~ age_group + load_group,
                   family = binomial, data = players)
summary(logit_check)

cbind(log_linear = coef(ct_2way)[or_rows],
      logistic = coef(logit_check)[c("age_group23-26", "age_group27-36",
                                     "load_groupMedium", "load_groupHigh")])
#They match, and agree with the binomial file (age and load significant)

#BAR CHART: PROPORTION INJURED BY TRAINING LOAD, FOR EACH AGE GROUP

inj_prop <- prop.table(xtabs(Freq ~ age_group + load_group + injured,
                             data = ct3), margin = c(1, 2))[, , "Yes"]
barplot(t(inj_prop), beside = TRUE,
        main = "Injured by training load and age group", cex.main = 0.9,
        xlab = "Age group", ylab = "Proportion injured",
        ylim = c(0, 0.45), col = c("green", "orange", "red"),
        legend.text = c("Low load", "Medium load", "High load"),
        args.legend = list(x = "topleft", bty = "n", cex = 0.8))
#At high load, injury goes up with age: 10%, 22%, 39%





## Simplified model (using discrete, categorical data)
matches <- read.csv("ashford_matches.csv")
players <- read.csv("league_players.csv")

# The log-linear model: Are position, injury and training load associated with eachother?

# Select the players dataset with variables: position, injured, training_load and convert into factors
players$position <- factor(players$position,
                           levels = c("GK", "DEF", "MID", "FWD"))
players$injured <- factor(players$injured, 
                          levels = c(0, 1), labels = c("No", "Yes"))
players$training_load <- factor(players$training_load,
                                levels = c("1", "2", "3", "4", "5"))

# Convert data into the familiar format (frequency)
injury_counts <- as.data.frame(xtabs(~ position + injured + training_load, data = players))

# Case 1: fit the saturated model (full model), a log-linear model
sat_glm <- glm(Freq ~ position * injured * training_load, family = poisson, data = injury_counts)
summary(sat_glm)

# Check if the 3-way interaction is significant
drop1(sat_glm, test = "Chisq")  # not significant, drop this term
1 - pchisq(sat_glm$deviance, 0)

# Case 2: fit the reduced model, we drop the 3-way interaction 
red_glm <- glm(Freq ~ position * injured + injured * training_load + position * training_load, family = poisson, data = injury_counts)
summary(red_glm)

# Check if the 2-way interactions are significant
drop1(red_glm, test = "Chisq") # drop position:injured as it's not significant

# Case 3: remove the interaction which isn't significant 
red_2_glm <- update(red_glm, . ~ . - position:injured)
summary(red_2_glm)
drop1(red_2_glm, test = "Chisq")

# Assess goodness of fit with H0: the model fits the data adequately
1 - pchisq(red_2_glm$deviance, red_2_glm$df.residual) # 0.8 > 0.05
# We fail to reject H0, there is insufficient evidence to suggest the data doesn't fit the model adequately 

# Select final model: red_2_glm
loglin_final <- red_2_glm 

# Observed and fitted values for the final model
cbind(injury_counts, round = fitted((loglin_final), 1))

# Produce a table of findings
tab_load <- xtabs(~ training_load + injured, data = players)

injury_table <- data.frame(
  `Training load` = rownames(tab_load),
  Injured         = as.vector(tab_load[, 2]),   # 2nd column = injured
  Total           = as.vector(rowSums(tab_load)),
  `Injured (%)`   = as.vector(round(100 * prop.table(tab_load, 1)[, 2], 1)),
  check.names = FALSE
)

print(injury_table, row.names = FALSE)


# The logistic model: How do the odds of injury depend on position and training load?

# Perform logistic regression where injury is the response variable 
anova(glm(injured ~ position * training_load,
          family = binomial, data = players),
      test = "Chisq")
# Since both position, position:training_load are not significant, we may consider dropping them

# Model with the main effects only
injury.bin <- glm(injured ~ position + training_load, 
                  family = binomial, data = players)
drop1(injury.bin, test = "Chisq")
# We notice that the position term is not significant here too

# Consider the preferred model: injured ~ training_load
logit_final <- glm(injured ~ training_load, family = binomial, data = players)

