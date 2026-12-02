#reading in the data:
matches <- read.csv("ashford_matches.csv")
players <- read.csv("league_players.csv")

#printing every column and storing it:
str(matches)
str(players)
# checking data is clean:
head(players)

sum(is.na(matches))
sum(is.na(players))

sum(duplicated(players))

#Classifying each variable by type:
#R only knows how a column is STORED. The real type depends on what
# the numbers MEAN.
#
# matches
# home_away      : binary (Home / Away)
# goals_scored   : discrete count
# goals_conceded : discrete count
# opponent_rank  : ordinal (league position 1-24; 9 never appears,
#                  presumably Ashford's own position)
#
# players
# team           : nominal categorical (24 team names, no order)
# position       : nominal categorical (DEF, FWD, GK, MID)
# age            : continuous (time, recorded in whole years)
# minutes_played : continuous (time, hundreds of distinct values)
# training_load  : ordinal (rating 1-5)
# prev_injuries  : discrete count
# bmi            : continuous
# injured        : binary (0 = not injured, 1 = injured)

# Tell R which columns are categories. as.factor() converts a column
# into a "factor" = R's word for a categorical variable.

#  Summaries and plots:

# Continuous: summary + sd + histogram
summary(players$age)
sd(players$age)
hist(players$age, main = "Player age", xlab = "Age (years)")

summary(players$minutes_played)
sd(players$minutes_played)
hist(players$minutes_played, main = "Minutes played", xlab = "Minutes")

summary(players$bmi)
sd(players$bmi)
hist(players$bmi, main = "Player BMI", xlab = "BMI")

# Discrete counts: summary + table + bar chart
summary(matches$goals_scored)
table(matches$goals_scored)
barplot(table(matches$goals_scored), main = "Goals scored per match",
        xlab = "Goals scored", ylab = "Number of matches")

summary(matches$goals_conceded)
table(matches$goals_conceded)
barplot(table(matches$goals_conceded), main = "Goals conceded per match",
        xlab = "Goals conceded", ylab = "Number of matches")

summary(players$prev_injuries)
table(players$prev_injuries)
barplot(table(players$prev_injuries), main = "Previous injuries",
        xlab = "Number of previous injuries", ylab = "Number of players")

# Ordinal: table + bar chart
table(players$training_load)
barplot(table(players$training_load), main = "Training load",
        xlab = "Training load (1 = lowest, 5 = highest)", ylab = "Number of players")

table(matches$opponent_rank)   # every rank appears twice, so no plot needed

# Nominal: table + bar chart
table(players$position)
barplot(table(players$position), main = "Player positions",
        xlab = "Position", ylab = "Number of players")

table(players$team)
barplot(table(players$team), main = "Players per team",
        ylab = "Number of players", las = 2, cex.names = 0.6)

# Binary: table + bar chart
table(matches$home_away)
barplot(table(matches$home_away), main = "Home and away matches",
        ylab = "Number of matches")

table(players$injured)
prop.table(table(players$injured))   # proportions: about 18.5% injured
barplot(table(players$injured), main = "Injury status",
        names.arg = c("Not injured", "Injured"), ylab = "Number of players")

#  Linear model for a continuous outcome (minutes_played):
boxplot(minutes_played ~ position, data = players,
        main = "Minutes played by position", xlab = "Position", ylab = "Minutes played")

fit1 <- lm(minutes_played ~ position + age + as.factor(training_load) +
             prev_injuries, data = players)
summary(fit1)

# Check the assumptions
plot(fitted(fit1), rstudent(fit1), main = "Residuals vs fitted values",
     xlab = "Fitted values", ylab = "Studentised residuals")
abline(h = 0, lty = 2)

qqnorm(rstudent(fit1))
qqline(rstudent(fit1))