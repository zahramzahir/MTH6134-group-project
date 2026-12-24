# MTH6134 Statistical Modelling II - Group Project
# Expected previous injury counts by age and playing position, adjusting for BMI.
# Based on Week 6 Poisson regression. No additional R packages required.
# Model diagnostics and final model confirmation are handled separately.

# ---- Read and prepare data ----
# Select league_players.csv (or league_players(3).csv) when prompted.
players <- read.csv(file.choose())
players <- players[complete.cases(players[c("prev_injuries", "age",
                                            "position", "bmi")]), ]
players$position <- relevel(factor(players$position), ref = "DEF")
mean_age <- mean(players$age)
players$age_c <- players$age - mean_age

# ---- Exploratory analysis ----
print(summary(players[c("prev_injuries", "age", "bmi")]))
print(table(players$position))
print(table(players$prev_injuries))
print(aggregate(prev_injuries ~ position, data = players, FUN = mean))

# ---- Poisson regression ----
# Model 1: Main effects
m1 <- glm(prev_injuries ~ age_c + position + bmi,
          family = poisson(link = "log"), data = players)

# Model 2: Age-by-position interaction
m2 <- glm(prev_injuries ~ age_c * position + bmi,
          family = poisson(link = "log"), data = players)

print(summary(m1))
print(summary(m2))

# Test whether the age association differs across positions.
print(anova(m1, m2, test = "Chisq"))
print(AIC(m1, m2))

# ---- Check for a nonlinear age relationship ----
m3 <- glm(prev_injuries ~ age_c + I(age_c^2) + position + bmi,
          family = poisson(link = "log"), data = players)

m4 <- glm(prev_injuries ~ age_c * position + I(age_c^2) + bmi,
          family = poisson(link = "log"), data = players)

print(AIC(m1, m2, m3, m4))
print(anova(m1, m3, test = "Chisq"))
print(anova(m2, m4, test = "Chisq"))

# Age-by-position interaction test with common quadratic age term.
print(anova(m3, m4, test = "Chisq"))

# ---- Provisional model ----
# Select from the candidate Poisson models by minimum AIC.
# Confirm the suitability of this choice using your partner's diagnostics.
models <- list(m1 = m1, m2 = m2, m3 = m3, m4 = m4)
best <- which.min(sapply(models, AIC))
model <- models[[best]]
cat("Lowest-AIC Poisson model:", names(models)[best], "\n")
print(summary(model))

# ---- Optional alternative if diagnostics indicate overdispersion ----
# Quasi-Poisson also comes with base R and adjusts uncertainty.
# Uncomment the relevant lines if requested by your partner.
# q1 <- update(m1, family = quasipoisson(link = "log"))
# q2 <- update(m2, family = quasipoisson(link = "log"))
# q3 <- update(m3, family = quasipoisson(link = "log"))
# q4 <- update(m4, family = quasipoisson(link = "log"))
# anova(q1, q2, test = "F")
# anova(q3, q4, test = "F")
# model <- q4
# Do not use AIC to compare quasi-Poisson models.

# ---- Expected count ratios and 95% confidence intervals ----
# For a quadratic age term, age effects depend on age and position.
print(exp(coef(model)))
print(exp(confint.default(model)))

# ---- BMI-adjusted predicted injury counts ----
# Predict within the observed age range for each position.
positions <- levels(players$position)
predictions <- do.call(rbind, lapply(positions, function(pos) {
  a <- players$age[players$position == pos]
  age <- seq(min(a), max(a), length.out = 100)
  data.frame(age = age, age_c = age - mean_age,
             position = factor(pos, levels = positions),
             bmi = mean(players$bmi))
}))

pred <- predict(model, newdata = predictions, type = "link", se.fit = TRUE)
predictions$expected <- exp(pred$fit)
predictions$lower <- exp(pred$fit - 1.96 * pred$se.fit)
predictions$upper <- exp(pred$fit + 1.96 * pred$se.fit)

# ---- Base R plot ----
# Solid lines: expected injury counts. Shading: pointwise 95% CIs.
colours <- c(DEF = "steelblue", FWD = "darkorange",
             GK = "darkgreen", MID = "purple")

plot(range(players$age), c(0, max(predictions$upper)),
     type = "n", xlab = "Age (years)",
     ylab = "Expected number of previous injuries",
     main = "Expected previous injuries by age and position",
     sub = paste("BMI held at", round(mean(players$bmi), 2)))

for (pos in positions) {
  d <- predictions[predictions$position == pos, ]
  polygon(c(d$age, rev(d$age)), c(d$lower, rev(d$upper)),
          col = adjustcolor(colours[pos], alpha.f = 0.12), border = NA)
}
for (pos in positions) {
  d <- predictions[predictions$position == pos, ]
  lines(d$age, d$expected, col = colours[pos], lwd = 2)
}
legend("topright", legend = positions, col = colours[positions],
       lwd = 2, bty = "n")
