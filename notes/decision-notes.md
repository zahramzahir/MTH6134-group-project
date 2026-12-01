## Zahra Z – Normal Linear Regression

- The guidelines specified using a linear regression model, requiring a continuous response variable. I chose minutes played to investigate how a player's age, BMI, training load intensity and injury status relate to their playing time.
- I also considered age and BMI as alternative response variables, but ultimately chose minutes played to make the investigation more football-focused, rather than focusing solely on players' physical characteristics.

## Iman – Linear Regression Diagnostics

- I treated training load as a factor so the model did not assume each step from 1 to 5 has the same effect.
- I checked the model for outliers, leverage and influential points. No outliers were found, but four players were influential. Removing them weakened the training-load effect, so I noted that this result depends on a few players.
- I also noted that 16 players reached the maximum of 3960 minutes, which the linear model does not account for.
