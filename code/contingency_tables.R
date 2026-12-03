# WEEK 8 - CONTINGENCY TABLES I
# Rayyan

# Import the players dataset
players <- read.csv("league_players.csv")

# Injured as a factor so it can be used as a table variable
players$injured_f <- factor(players$injured, levels = c(0, 1),
                            labels = c("No", "Yes"))

# Position as a factor with defenders as the reference (same as binomial file)
players$position <- relevel(factor(players$position), ref = "DEF")

# Group training load into three levels, because only 20 players have a load of 1
# Low = 1-2, Medium = 3, High = 4-5
players$load_group <- cut(players$training_load,
                          breaks = c(0, 2, 3, 5),
                          labels = c("Low", "Medium", "High"))
table(players$load_group)



# TWO-WAY TABLE: POSITION AND INJURY

# Contingency table and proportion injured in each position
pos_tab <- table(players$position, players$injured_f)
pos_tab
round(prop.table(pos_tab, margin = 1), 3)

# Chi-squared test of association
pos_test <- chisq.test(pos_tab)
pos_test
round(pos_test$expected, 1)   # all expected counts are above 5
# X^2 = 4.38 on 3 df, p = 0.22, so no evidence that injury depends on position

# Same question as a log-linear model:
# independence model vs the saturated model
pos_df <- as.data.frame(pos_tab)
names(pos_df) <- c("position", "injured", "Freq")

pos_indep <- glm(Freq ~ position + injured,
                 family = poisson, data = pos_df)
pos_sat <- glm(Freq ~ position * injured,
               family = poisson, data = pos_df)
anova(pos_indep, pos_sat, test = "Chisq")
# Deviance 4.11 on 3 df (p = 0.25), same conclusion as the chi-squared test


# Bar charts of the proportion injured
par(mfrow = c(1, 2))
barplot(prop.table(pos_tab, margin = 1)[, "Yes"],
        main = "Injured by position", cex.main = 0.9,
        xlab = "Position", ylab = "Proportion injured",
        ylim = c(0, 0.35), col = "lightblue", cex.names = 0.8)
barplot(prop.table(table(players$load_group, players$injured_f),
                   margin = 1)[, "Yes"],
        main = "Injured by training load", cex.main = 0.9,
        xlab = "Training load group", ylab = "Proportion injured",
        ylim = c(0, 0.35), col = "salmon", cex.names = 0.8)
par(mfrow = c(1, 1))



# THREE-WAY TABLE: POSITION, TRAINING LOAD AND INJURY

# Cell counts for every combination
ct3 <- as.data.frame(xtabs(~ position + load_group + injured_f,
                           data = players))
names(ct3) <- c("position", "load_group", "injured", "Freq")
ftable(xtabs(Freq ~ position + load_group + injured, data = ct3))

# Start from the saturated log-linear model
ct_sat <- glm(Freq ~ position * load_group * injured,
              family = poisson, data = ct3)

# Do we need the three-way interaction?
drop1(ct_sat, test = "Chisq")
# No (LRT = 4.97 on 6 df, p = 0.55)

# Model with all two-way interactions
ct_2way <- update(ct_sat, . ~ . - position:load_group:injured)
drop1(ct_2way, test = "Chisq")
# position:injured can go (p = 0.41)
# load_group:injured is needed (p = 0.002)

# Drop position:injured
ct_final <- update(ct_2way, . ~ . - position:injured)
drop1(ct_final, test = "Chisq")
# load_group:injured is clearly needed (p = 0.001)
# position:load_group is borderline (p = 0.059). We keep it because it
# has the lowest AIC (149.98 vs 150.11) and it doesn't change anything
# about injury, it just reflects that positions train differently

# AIC for each model we looked at
AIC(ct_sat, ct_2way, ct_final,
    update(ct_final, . ~ . - position:load_group))


# Goodness of fit of the final model
deviance(ct_final); df.residual(ct_final)
pchisq(deviance(ct_final), df.residual(ct_final), lower.tail = FALSE)
# Deviance 7.85 on 9 df (p = 0.55), so the model fits well

# Pearson residuals
ct_res <- residuals(ct_final, type = "pearson")
sum(ct_res^2)
range(ct_res)   # all between -1.4 and 1.4, no badly fitted cells

# Observed and fitted counts side by side
cbind(ct3, Fitted = round(fitted(ct_final), 1))
# 3 cells have fitted counts under 5 (all goalkeepers/forwards on low load),
# so the chi-squared approximation is a bit rough for those cells


# Interpretation: the load_group:injured terms are log odds ratios
summary(ct_final)
or_rows <- c("load_groupMedium:injuredYes", "load_groupHigh:injuredYes")
round(exp(cbind(OR = coef(ct_final)[or_rows],
                confint.default(ct_final)[or_rows, ])), 2)
# Compared with low training load, the odds of injury are:
#   about 1.4 times higher for medium load (95% CI 0.78 to 2.59)
#   about 2.6 times higher for high load   (95% CI 1.48 to 4.65)

# The final model says injury and position are independent given training load
# (independence graph: position - training load - injury).
# By the collapsibility condition, the load/injury odds ratios are the same
# in the two-way load x injury table, so we can look at that table directly
load_tab <- table(players$load_group, players$injured_f)
load_tab
round(prop.table(load_tab, margin = 1), 3)
chisq.test(load_tab)
# Injured: 11.8% on low load, 15.9% on medium, 25.9% on high
# X^2 = 13.88 on 2 df, p = 0.001



# LINK WITH LOGISTIC REGRESSION

# Treating injury as the response, a logistic model with training load
# should give exactly the same estimates as the load_group:injured terms
logit_check <- glm(injured ~ load_group, family = binomial, data = players)
summary(logit_check)

# The two sets of estimates match (0.349 and 0.963)
cbind(log_linear = coef(ct_final)[or_rows],
      logistic = coef(logit_check)[c("load_groupMedium", "load_groupHigh")])

# This agrees with the binomial regression file, where training load was
# significant and position was not
