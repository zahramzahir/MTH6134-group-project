# ===== DECISIONS RECORD: Poisson regression =====
# Response: goals_conceded, a non-negative count of goals per match.
# Model: Poisson regression with a log link, which keeps expected counts positive.
# Variables: home_away and opponent_rank.
# Goals conceded is used to investigate defensive performance rather than scoring.
# Home is the reference category for comparing home and away matches.
# Check dispersion, residuals, leverage and Cook's distance before interpreting.
# Do not automatically remove unusual matches: inspect them first.
# ================================================

# ---- Read data ----
# Run from the main project folder containing ashford_matches.csv.
matches <- read.csv("ashford_matches.csv")

# ---- Prepare variables and inspect data ----
matches$home_away <- relevel(factor(matches$home_away), ref = "Home")
dim(matches)
str(matches)
colSums(is.na(matches))
summary(matches$goals_conceded)

# ---- Fit Poisson model ----
# Estimate expected goals conceded using match location and opponent rank.
model <- glm(goals_conceded ~ home_away + opponent_rank,
             data = matches, family = poisson(link = "log"))
summary(model)

# ---- Model selection and interpretation ----
# Likelihood ratio tests assess the contribution of each predictor.
drop1(model, test = "Chisq")
AIC(model)
# Exponentiated coefficients give expected count ratios.
exp(coef(model))
exp(confint.default(model))

# ---- Goodness of fit and dispersion ----
# Values far from 1 may indicate a departure from Poisson variance.
dispersion <- sum(residuals(model, type = "pearson")^2) / df.residual(model)
print(dispersion)
# Approximate deviance goodness-of-fit test; interpret cautiously for small counts.
pchisq(deviance(model), df.residual(model), lower.tail = FALSE)

# ---- Diagnostics ----
res <- rstandard(model, type = "deviance")
lev <- hatvalues(model)
cook <- cooks.distance(model)
n <- nobs(model)
p <- length(coef(model))
par(mfrow = c(2, 2))
plot(fitted(model), res, xlab = "Fitted counts", ylab = "Standardised residuals")
abline(h = c(-2, 0, 2), lty = 2)
plot(lev, type = "h", ylab = "Leverage")
abline(h = 2*p/n, lty = 2)
plot(cook, type = "h", ylab = "Cook's distance")
abline(h = 4/n, lty = 2)
plot(fitted(model), model.response(model.frame(model)),
     xlab = "Fitted counts", ylab = "Observed counts")
abline(0, 1, lty = 2)
par(mfrow = c(1, 1))

# ---- Sensitivity analysis ----
# Compare the model after excluding the most influential observation.
# This is a check, not a decision to delete the match permanently.
i <- which.max(cook)
print(model.frame(model)[i, ])
print(cook[i])
sensitivity <- glm(formula(model), data = model.frame(model)[-i, ],
                   family = poisson(link = "log"))
summary(sensitivity)
cbind(full = coef(model), sensitivity = coef(sensitivity))
