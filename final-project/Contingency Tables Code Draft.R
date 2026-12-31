# MTH6134 STATISTICAL MODELLING II
# How are injury status, age and previous injuries jointly associated, and how do the odds of injury vary across these factors?

# Import and prepare data
players <- read.csv("league_players.csv")

players$injured <- factor(players$injured,
                          levels = c(0, 1), labels = c("No", "Yes"))
players$prev_injuries <- factor(players$prev_injuries,
                                levels = c("0", "1", "2", "3", "4"))
players$age <- cut(players$age, 
                   breaks = c(16, 22, 26, 36),
                   labels = c("17-22", "23-26", "27-36"))


# Exploratory analysis: marginal associations with injury status

## Plots of injury proportions
prop_prev <- prop.table(xtabs(~ prev_injuries + injured, data = players), margin = 1)
prop_age  <- prop.table(xtabs(~ age + injured, data = players), margin = 1)

par(mfrow = c(1, 2))

barplot(prop_prev[, "Yes"], ylim = c(0, 0.5),
        xlab = "Previous injuries", ylab = "Proportion injured",
        main = "Injury by previous injuries")

barplot(prop_age[, "Yes"], ylim = c(0, 0.5),
        xlab = "Age group (years)", ylab = "Proportion injured",
        main = "Injury by age group")

par(mfrow = c(1, 1))

## Build two-way 5x2 contingency table
tab_marginal <- as.data.frame(xtabs(~ prev_injuries + injured, data = players))

## Fit the additive and saturated models 
m1 <- glm(Freq ~ prev_injuries + injured, family = poisson, data = tab_marginal)
m2 <- glm(Freq ~ prev_injuries * injured, family = poisson, data = tab_marginal)

tab_marginal
## Likelihood ratio test  
anova(m1, m2, test = "Chisq")


# Three-way analysis: joint association between previous injuries, injured and age

## Build three-way 5x2x3 contingency table 
tab_joint <- as.data.frame(xtabs(~ prev_injuries + injured + age, data = players))

## Log-linear model selection by backward elimination
m3 <- glm(Freq ~ prev_injuries * injured * age, family = poisson, data = tab_joint)
drop1(m3, test = "Chisq")

m4 <- glm(Freq ~ (prev_injuries + injured  + age)^2, family = poisson, data = tab_joint)
drop1(m4, test = "Chisq")

m5 <- update(m4, . ~ . -prev_injuries:age)
drop1(m5, test = "Chisq")

tab_joint


# Goodness of fit
pchisq(deviance(m5), df.residual(m5), lower.tail = FALSE)

## Residual analysis
res <- rstandard(m5, type = "pearson")
tab_joint[abs(res) > 2, ]
round(res[20], 2)

final <- m5

# Model interpretation: odds ratios and 95% confidence intervals
round(exp(coef(final)), 2)
round(exp(confint.default(final)), 2)


# Supporting analysis: logistic regression

## Logistic model selection
lg1 <- glm(injured ~ prev_injuries * age, family = binomial, data = players)
drop1(lg1, test = "Chisq")

lg2 <- glm(injured ~ prev_injuries + age, family = binomial, data = players)
drop1(lg2, test = "Chisq")

logit <- lg2

## Odds ratios and 95% confidence intervals
round(exp(coef(logit)), 2)
round(exp(confint.default(logit)), 2)


## Proportion injured
prop_prev <- prop.table(xtabs(~ prev_injuries + injured, data = players), margin = 1)
prop_age  <- prop.table(xtabs(~ age + injured, data = players), margin = 1)

par(mfrow = c(1, 2))

barplot(prop_prev[, "Yes"], ylim = c(0, 0.5),
        xlab = "Previous injuries", ylab = "Proportion injured",
        main = "Injury by previous injuries")

barplot(prop_age[, "Yes"], ylim = c(0, 0.5),
        xlab = "Age group (years)", ylab = "Proportion injured",
        main = "Injury by age group")

par(mfrow = c(1, 1))