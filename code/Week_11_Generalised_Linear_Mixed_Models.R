# ===== DECISIONS RECORD: Generalised linear mixed models =====
# Response: injured (1 if injured during the season, 0 otherwise).
# Model: binomial logistic regression with a random intercept for team.
# Method: penalised quasi-likelihood (PQL), using MASS and nlme.
# Players are grouped within 24 teams, so players in the same team may
# have similar injury risks due to shared training and club conditions.
# Fixed effects: position, age, minutes played, training load,
# previous injuries and BMI.
# DEF is the reference position; age and minutes played are scaled.
# Compare the GLM and GLMM using the same explanatory variables.
# Examine the team variance, model fit and sensitivity to one team.
# =============================================================

library(MASS)
if (file.exists("league_players.csv")) {
  players <- read.csv("league_players.csv")
} else {
  players <- read.csv("league_players(4).csv")
}
head(players)
summary(players)

# ---- Prepare variables and inspect data ----
players$team <- factor(players$team)
players$position <- relevel(factor(players$position), ref = "DEF")

players$age5 <- (players$age - 25) / 5
players$minutes1000 <- (players$minutes_played - 2500) / 1000
players$load_c <- players$training_load - 3
players$bmi_c <- players$bmi - 23.5

dim(players)
str(players)
colSums(is.na(players))
table(players$injured)
table(players$team)

# Compare observed injury proportions across the 24 teams.
team_size <- table(players$team)
team_rate <- tapply(players$injured, players$team, mean)
round(cbind(players = team_size, injury_rate = team_rate), 3)

par(mar = c(9, 4, 3, 1))
barplot(team_rate, las = 2, col = "skyblue", cex.names = 0.65,
        ylab = "Proportion injured", main = "Injury rates by team",
        ylim = c(0, 0.5))
abline(h = mean(players$injured), col = "red", lty = 2)
par(mar = c(5, 4, 4, 2) + 0.1)

# ---- Fit binomial GLM ----
# This model assumes that players are independent given the predictors.
model <- glm(injured ~ position + age5 + minutes1000 + load_c +
               prev_injuries + bmi_c, data = players, family = binomial)
summary(model)

# ---- Fit generalised linear mixed model ----
# random = ~ 1 | team gives each club its own random intercept.
# Team intercepts follow a normal distribution on the log-odds scale.
# glmmPQL fits the model approximately using penalised quasi-likelihood.
mixed <- glmmPQL(injured ~ position + age5 + minutes1000 + load_c +
                   prev_injuries + bmi_c, random = ~ 1 | team,
                 data = players, family = binomial)
summary(mixed)

# ---- Model comparison and interpretation ----
# Compare the fixed effects with and without a team random intercept.
# PQL does not provide a comparable likelihood, so AIC, BIC and
# likelihood ratio tests cannot be used to compare the GLM and GLMM.
cbind(GLM = coef(model), GLMM = fixef(mixed))

VarCorr(mixed)
team_var <- as.numeric(VarCorr(mixed)["(Intercept)", "Variance"])
team_var
icc <- team_var / (team_var + pi^2 / 3)
icc

# Small variance and similar fixed effects suggest little impact from team.
# PQL may underestimate variance components for binary outcomes.
# There is no isSingular() check for a glmmPQL model.

# Exponentiated coefficients give adjusted odds ratios.
b <- fixef(mixed)
se <- sqrt(diag(vcov(mixed)))[names(b)]
round(exp(cbind(OR = b, lower = b - 1.96 * se,
                upper = b + 1.96 * se)), 3)
round(cbind(GLM = exp(coef(model)), GLMM = exp(fixef(mixed))), 3)

# The summary gives approximate Wald tests of the fixed effects in the GLMM.
summary(mixed)$tTable

# For comparison, test training load and previous injuries in the GLM.
model1 <- update(model, . ~ . - load_c)
model2 <- update(model, . ~ . - prev_injuries)
anova(model1, model, test = "Chisq")
anova(model2, model, test = "Chisq")

# ---- Goodness of fit ----
# Compare observed and fitted injury rates for each team.
# Fitted GLMM probabilities include the estimated team intercepts.
p <- predict(mixed, level = 1, type = "response")
expected <- tapply(p, players$team, mean)
round(cbind(observed = team_rate, fitted = expected), 3)

plot(team_rate, expected, pch = 19, col = "steelblue",
     xlab = "Observed injury rate", ylab = "Fitted injury rate",
     main = "Observed and fitted team rates", xlim = c(0, 0.5),
     ylim = c(0, 0.5))
abline(0, 1, col = "red", lty = 2)

# ---- Diagnostics ----
# Pearson residuals can be inspected against fitted values and by team.
# Binary responses naturally give two bands in a residual vs fitted plot.
# Unlike the normal linear mixed model, binary residuals need not be normal.
# Calculate binomial Pearson residuals from the fitted probabilities.
r <- (players$injured - p) / sqrt(p * (1 - p))
par(mfrow = c(1, 2), mar = c(5, 4, 4, 2) + 0.1)
plot(p, r, pch = 19, col = "grey40", xlab = "Fitted probability",
     ylab = "Pearson residuals", main = "Residuals vs fitted")
abline(h = 0, col = "red", lty = 2)

# Compare mean residuals for the 24 clubs.
team_res <- tapply(r, players$team, mean)
plot(seq_along(team_res), team_res, pch = 19, col = "steelblue",
     xlab = "Team index (alphabetical)", ylab = "Mean Pearson residual",
     main = "Residuals by team")
abline(h = 0, col = "red", lty = 2)
par(mfrow = c(1, 1))

# QQ plot of the estimated team random intercepts, only if variance > 0.
# When the estimated variance is near zero the QQ plot is uninformative.
if (team_var > 1e-6) {
  team_effects <- ranef(mixed)[, 1]
  qqnorm(team_effects, main = "QQ plot of team random intercepts")
  qqline(team_effects, col = "red")
} else {
  message("Team variance is near zero: random-effects QQ plot omitted.")
}

# ---- Sensitivity analysis ----
# Refit after excluding the team with the highest observed injury proportion.
# This is a check of the results, not a reason to remove the team permanently.
high_team <- names(which.max(team_rate))
high_team
players_sens <- droplevels(players[players$team != high_team, ])
sensitivity <- glmmPQL(injured ~ position + age5 + minutes1000 + load_c +
                         prev_injuries + bmi_c, random = ~ 1 | team,
                       data = players_sens, family = binomial)
summary(sensitivity)
VarCorr(sensitivity)
as.numeric(VarCorr(sensitivity)["(Intercept)", "Variance"])
round(exp(cbind(full = fixef(mixed),
                sensitivity = fixef(sensitivity))), 3)

# ---- Conclusion ----
# There are 620 players in 24 teams, of whom 115 (18.5%) were injured.
# Compare the fitted team variance, ICC and coefficients with the GLM.
# The GLM suggests that adjusted injury odds increase with age,
# training load and previous injuries.
# If the team variance is near zero and coefficients are similar,
# there is little evidence from PQL that allowing for teams changes
# Check the sensitivity results and GLMM summary before drawing conclusions.
# PQL is approximate, particularly for a binary response.
# The simulated, observational data show associations rather than causation.
# Total minutes played during the season may itself be affected by injury.
