## Zahra Z – Normal Linear Regression

- The guidelines specified using a linear regression model, requiring a continuous response variable. I chose minutes played to investigate how a player's age, BMI, training load intensity and injury status relate to their playing time.
- I also considered age and BMI as alternative response variables, but ultimately chose minutes played to make the investigation more football-focused, rather than focusing solely on players' physical characteristics.

## Iman – Linear Regression Diagnostics

- I treated training load as a factor so the model did not assume each step from 1 to 5 has the same effect.
- I checked the model for outliers, leverage and influential points. No outliers were found, but four players were influential. Removing them weakened the training-load effect, so I noted that this result depends on a few players.
- I also noted that 16 players reached the maximum of 3960 minutes, which the linear model does not account for.

## Rayyan – Binomial Regression Diagnostics

- I ran the diagnostics on model2 (age, training load and previous injuries) because it had the lower AIC and adding position was not significant (likelihood ratio test p = 0.43).
- The residual plots show two bands because the response is 0/1, which is expected. 11 players were just over the Cook's distance cut-off of 8/(n - 2p), but the largest value was only about 0.025, so I did not remove anyone.

## Rayyan – Contingency Tables I

- I grouped training load into Low (1-2), Medium (3) and High (4-5) because only 20 players had a load of 1.
- Position on its own wasn't linked to injury. In the log-linear model I dropped the position:injury term but kept training load:injury, so injury depends on training load, not position.
- A few cells had small fitted counts (under 5), so those parts of the table are less reliable.
