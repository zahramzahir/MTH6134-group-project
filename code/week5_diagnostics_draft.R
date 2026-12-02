# Task: return to a model we have fitted and check it.
# Model checked: fit1 from Week 2 (linear model for minutes_played).

   #Read in the data and refit the Week 2 model 
players <- read.csv("league_players.csv")

fit1 <- lm(minutes_played ~ position + age + as.factor(training_load) +
             prev_injuries, data = players)
summary(fit1)

n <- nobs(fit1)            # number of players used in the model (620)
p <- length(coef(fit1))    # number of parameters in the model (10)

# Observed vs fitted value
# Points should lie close to the line y = x
plot(players$minutes_played, fitted(fit1),
     main = "Observed vs fitted minutes played",
     xlab = "Observed minutes played", ylab = "Fitted minutes played")
abline(0, 1)

#  Residuals: constant variance and normality:
plot(fitted(fit1), rstudent(fit1),
     main = "Studentised residuals vs fitted values",
     xlab = "Fitted values", ylab = "Studentised residuals")
abline(h = 0)

qqnorm(rstudent(fit1))
qqline(rstudent(fit1))

# Possible outliers: studentised residuals larger than 3 in absolute value
rstudent(fit1)[abs(rstudent(fit1)) > 3]
range(rstudent(fit1))

# Leverage:
# Leverages larger than 2p/n deserve a closer look
2 * p / n
high_lev <- which(hatvalues(fit1) > 2 * p / n)
length(high_lev)
table(players$training_load[high_lev])   # which training load groups they come from

#  Cook's distance (influence):
# Rule of thumb: Cook's distance larger than 8/(n - 2p)
cut_off <- 8 / (n - 2 * p)
plot(cooks.distance(fit1), type = "h",
     main = "Cook's distance", xlab = "Obs. number", ylab = "Cook's distance")
abline(h = cut_off, lty = 2)

influential <- which(cooks.distance(fit1) > cut_off)
influential
players[influential, ]     # who are these players?

# Refit without the influential players
# For checking only: does removing them change the conclusions?
fit1_drop <- lm(minutes_played ~ position + age + as.factor(training_load) +
                  prev_injuries, data = players[-influential, ])
summary(fit1_drop)

# Coefficients side by side: all players vs influential players removed
round(cbind(all = coef(fit1), dropped = coef(fit1_drop)), 1)