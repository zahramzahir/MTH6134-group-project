# ===== DECISIONS RECORD: Specialised models =====
# Response: match result (Loss, Draw or Win), an ordered categorical variable.
# Model: ordinal logistic regression using a proportional odds model.
# Variables: home_away and opponent_rank.
# Home is the reference category for comparing home and away matches.
# Opponent rank is scaled so the coefficient represents five league places.
# Compare the cumulative models and observed and fitted results.
# Check sensitivity to the least probable observed result.
# ================================================

# ---- Read data ----
library(MASS)
matches <- read.csv("ashford_matches.csv")
head(matches)
summary(matches)

# ---- Prepare variables and inspect data ----
# Create match results using goals scored and conceded.
matches$home_away <- relevel(factor(matches$home_away), ref = "Home")

matches$result <- ifelse(matches$goals_scored > matches$goals_conceded, "Win",
                         ifelse(matches$goals_scored == matches$goals_conceded,
                                "Draw", "Loss"))

matches$result <- ordered(matches$result, levels = c("Loss", "Draw", "Win"))
matches$rank5 <- (matches$opponent_rank - 12) / 5

dim(matches)
str(matches)
colSums(is.na(matches))
table(matches$home_away, matches$result)

# ---- Fit ordinal logistic model ----
# The response is ordered, so an ordinal model is more suitable than a Poisson model.
model <- polr(result ~ home_away + rank5, data = matches,
              method = "logistic", Hess = TRUE)
summary(model)

# ---- Model selection and interpretation ----
# Likelihood ratio tests assess the contribution of each predictor.
model1 <- polr(result ~ rank5, data = matches, Hess = TRUE)
model2 <- polr(result ~ home_away, data = matches, Hess = TRUE)

anova(model1, model)
anova(model2, model)
AIC(model)

# Exponentiated coefficients give the odds ratios for a better result.
b <- coef(model)
se <- sqrt(diag(vcov(model)))[names(b)]
exp(b)
exp(cbind(lower = b - 1.96 * se, upper = b + 1.96 * se))

# ---- Proportional odds check ----
# Compare the slopes from the two cumulative binary logistic models.
matches$not_loss <- as.integer(matches$result != "Loss")
matches$is_win <- as.integer(matches$result == "Win")

fit1 <- glm(not_loss ~ home_away + rank5, data = matches, family = binomial)
fit2 <- glm(is_win ~ home_away + rank5, data = matches, family = binomial)

cbind(not_loss = coef(fit1)[-1], win = coef(fit2)[-1], ordinal = coef(model))

# ---- Goodness of fit ----
# Compare the observed and expected number of results at each venue.
p <- predict(model, type = "probs")
observed <- table(matches$home_away, matches$result)
expected <- rowsum(p, matches$home_away)

observed
round(expected, 2)

# ---- Diagnostics ----
# Plot observed and fitted results, and the fitted probabilities by opponent rank.
par(mfrow = c(2, 2))
for (loc in c("Home", "Away")) {
  barplot(rbind(observed[loc, ], expected[loc, ]), beside = TRUE,
          col = c("grey", "skyblue"), main = loc, ylab = "Matches",
          ylim = c(0, 18))
  legend("topright", c("Observed", "Fitted"),
         fill = c("grey", "skyblue"), bty = "n", cex = 0.8)
}

for (loc in c("Home", "Away")) {
  ranks <- 1:24
  newdata <- data.frame(home_away = factor(rep(loc, 24),
                                           levels = levels(matches$home_away)),
                        rank5 = (ranks - 12) / 5)
  pred <- predict(model, newdata = newdata, type = "probs")
  matplot(ranks, pred, type = "l", lty = 1, col = c("red", "grey", "blue"),
          xlab = "Opponent rank", ylab = "Probability",
          main = loc, ylim = c(0, 1))
  legend("topright", c("Loss", "Draw", "Win"),
         col = c("red", "grey", "blue"), lty = 1, bty = "n", cex = 0.8)
}
par(mfrow = c(1, 1))

# ---- Sensitivity analysis ----
# Refit the model after excluding the least likely observed match result.
# This is a check, not a decision to remove the match permanently.
actual <- p[cbind(1:nrow(matches), as.integer(matches$result))]
i <- which.min(actual)
matches[i, ]
actual[i]

sensitivity <- update(model, data = matches[-i, ], Hess = TRUE)
summary(sensitivity)
cbind(full = coef(model), sensitivity = coef(sensitivity))

# ---- Conclusion ----
# Away games have lower odds of a better result.
# Higher opponent rank numbers are linked to better results.
# The assumption check is limited by the small number of matches.
# Opponent rank is the final league position, so the analysis is retrospective.
