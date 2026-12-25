# Individual reports outline (worked together in person)

## Iman

### Section 1: Import and prepare data

### Section 2: Exploratory analysis

- Explain why we analyse the marginal association to explore the data
- Define the additive and saturated models in the context of the question
- Outline the hypotheses for the likelihood ratio test and interpret the `anova` result (the interaction `prev_injuries:injured` is significant)

### Section 3: Three-way analysis

- Explain the process of testing the interaction terms and dropping them to achieve the final, reduced model (drop the following interactions: `prev_injuries:injured:age`, `prev_injuries:age`)
  - Also known as backward elimination using the likelihood ratio test

## Zahra Z

### Section 4: Goodness of fit

- Explain the goodness of fit test using its hypotheses, interpret its result and clarify that `m5` is the chosen final model
- Interpret the results from the residual analysis

### Section 5: Model interpretation

- Interpret the relevant odds ratios in the context of the question and evaluate their respective confidence intervals

### Section 6: Logistic regression analysis

- Explain the purpose of performing logistic regression
  - The log-linear models tested the association between variables
  - The logistic regression model investigates how age and previous injuries affect the odds of injury
- Test whether the interaction term is needed using the likelihood ratio test, stating its hypotheses. Does this align with the results from the log-linear models?
- Explain why we choose the main effects model
- Compare odds ratios and confidence intervals with results from the log-linear model
  - Consider answering: do the odds of injury still rise with previous injuries and age?
