## 01_exploratory-analysis.R

## Load packages

library(tidyverse)
library(np)


## Load cleaned data

cleaned_data <- read_csv(
  "data/cleaned_data.csv",
  show_col_types = FALSE
)


## Prepare variables for modeling

cleaned_data <- cleaned_data |>
  mutate(
    school_level = relevel(
      factor(school_level),
      ref = "Elementary"
    ),
    log_enrollment = log(enrollment)
  )


## Exploratory analysis

## Distribution of stability rate

ggplot(cleaned_data, aes(x = stability_pct)) +
  geom_histogram(bins = 30) +
  labs(
    title = "Distribution of Student Stability Rates",
    x = "Stability Rate (%)",
    y = "Number of Schools"
  )


## Stability rate vs. socioeconomic disadvantage

ggplot(
  cleaned_data,
  aes(x = sed_pct, y = stability_pct)
) +
  geom_point(alpha = 0.2) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "Student Stability and Socioeconomic Disadvantage",
    x = "Socioeconomically Disadvantaged Students (%)",
    y = "Stability Rate (%)"
  )


## Relationship for schools with at least 50 students

ggplot(
  cleaned_data |>
    filter(adjusted_enrollment >= 50),
  aes(x = sed_pct, y = stability_pct)
) +
  geom_point(alpha = 0.2) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "Student Stability and Socioeconomic Disadvantage",
    subtitle = "Schools with adjusted cumulative enrollment of at least 50",
    x = "Socioeconomically Disadvantaged Students (%)",
    y = "Stability Rate (%)"
  )


## SED and stability by school level

ggplot(
  cleaned_data,
  aes(x = sed_pct, y = stability_pct)
) +
  geom_point(alpha = 0.15) +
  geom_smooth(method = "lm", se = FALSE) +
  facet_wrap(~ school_level) +
  labs(
    title = "Student Stability and Socioeconomic Disadvantage by School Level",
    x = "Socioeconomically Disadvantaged Students (%)",
    y = "Stability Rate (%)"
  )


## Summary statistics by school level

cleaned_data |>
  group_by(school_level) |>
  summarise(
    n = n(),
    mean_stability = mean(stability_pct),
    median_stability = median(stability_pct),
    mean_sed = mean(sed_pct),
    median_sed = median(sed_pct)
  )


## Correlation between SED and stability by school level

cleaned_data |>
  group_by(school_level) |>
  summarise(
    correlation = cor(sed_pct, stability_pct)
  )


## Correlations among quantitative predictors

cleaned_data |>
  select(sed_pct, el_pct, swd_pct, enrollment) |>
  cor()


## Summary of quantitative predictors

cleaned_data |>
  summarise(
    mean_el = mean(el_pct),
    median_el = median(el_pct),
    mean_swd = mean(swd_pct),
    median_swd = median(swd_pct),
    median_enrollment = median(enrollment)
  )


## Initial regression models

## Simple linear regression

model_simple <- lm(
  stability_pct ~ sed_pct,
  data = cleaned_data
)

summary(model_simple)


## Multiple regression model

model_multiple <- lm(
  stability_pct ~ sed_pct + el_pct + swd_pct +
    enrollment + school_level,
  data = cleaned_data
)

summary(model_multiple)


## Interaction model

model_interaction <- lm(
  stability_pct ~ sed_pct * school_level +
    el_pct + swd_pct + enrollment,
  data = cleaned_data
)

summary(model_interaction)


## Test whether the SED-school level interaction improves model fit

anova(model_multiple, model_interaction)


## Diagnostics for interaction model

plot(model_interaction, which = 1)
plot(model_interaction, which = 2)
plot(model_interaction, which = 3)
plot(model_interaction, which = 5)


## Examine residual variability and school size

diagnostic_data <- cleaned_data |>
  mutate(
    residual = residuals(model_interaction),
    fitted = fitted(model_interaction),
    squared_residual = residual^2
  )

ggplot(
  diagnostic_data,
  aes(x = adjusted_enrollment, y = abs(residual))
) +
  geom_point(alpha = 0.15) +
  geom_smooth(se = FALSE) +
  scale_x_log10() +
  labs(
    title = "Residual Magnitude and School Enrollment",
    x = "Adjusted Cumulative Enrollment (log scale)",
    y = "Absolute Residual"
  )

cor(
  diagnostic_data$adjusted_enrollment,
  diagnostic_data$squared_residual
)


## Examine enrollment relationship

## Stability rate vs. enrollment

ggplot(
  cleaned_data,
  aes(x = enrollment, y = stability_pct)
) +
  geom_point(alpha = 0.15) +
  geom_smooth(se = FALSE) +
  labs(
    title = "Student Stability and School Enrollment",
    x = "Total Enrollment",
    y = "Stability Rate (%)"
  )


## Stability rate vs. log enrollment

ggplot(
  cleaned_data,
  aes(x = enrollment, y = stability_pct)
) +
  geom_point(alpha = 0.15) +
  geom_smooth(se = FALSE) +
  scale_x_log10() +
  labs(
    title = "Student Stability and School Enrollment",
    subtitle = "Enrollment shown on a log scale",
    x = "Total Enrollment (log scale)",
    y = "Stability Rate (%)"
  )


## Interaction model with log enrollment

model_interaction_log <- lm(
  stability_pct ~ sed_pct * school_level +
    el_pct + swd_pct + log_enrollment,
  data = cleaned_data
)

summary(model_interaction_log)


## Compare fitted-value ranges

range(fitted(model_interaction))
range(fitted(model_interaction_log))


## Count fitted values outside the possible response range

sum(
  fitted(model_interaction) < 0 |
    fitted(model_interaction) > 100
)

sum(
  fitted(model_interaction_log) < 0 |
    fitted(model_interaction_log) > 100
)


## Diagnostics for interaction model with log enrollment

plot(model_interaction_log, which = 1)
plot(model_interaction_log, which = 3)


## Examine variance as a function of fitted values

diagnostic_log <- cleaned_data |>
  mutate(
    fitted_log = fitted(model_interaction_log),
    residual_log = residuals(model_interaction_log),
    squared_residual_log = residual_log^2
  )

ggplot(
  diagnostic_log,
  aes(x = fitted_log, y = squared_residual_log)
) +
  geom_point(alpha = 0.1) +
  geom_smooth(se = FALSE) +
  labs(
    title = "Residual Variance Across Fitted Stability Rates",
    x = "Fitted Stability Rate (%)",
    y = "Squared Residual"
  )


## Examine fitted values above 100%

diagnostic_log |>
  filter(fitted_log > 100) |>
  summarise(
    n = n(),
    min_fitted = min(fitted_log),
    median_fitted = median(fitted_log),
    max_fitted = max(fitted_log)
  )

diagnostic_log |>
  filter(fitted_log > 100) |>
  count(school_level, sort = TRUE)


## Residual variance by fitted-value group

diagnostic_log |>
  mutate(
    fitted_group = cut(
      fitted_log,
      breaks = seq(0, 110, by = 10),
      include.lowest = TRUE
    )
  ) |>
  group_by(fitted_group) |>
  summarise(
    n = n(),
    mean_fitted = mean(fitted_log),
    residual_variance = var(residual_log)
  )


## Estimate variance function for WLS

variance_model <- npreg(
  squared_residual_log ~ fitted_log,
  data = diagnostic_log
)

summary(variance_model)


## Add estimated variance

diagnostic_log <- diagnostic_log |>
  mutate(
    estimated_variance = fitted(variance_model)
  )

range(diagnostic_log$estimated_variance)


## Plot estimated variance function

ggplot(
  diagnostic_log,
  aes(x = fitted_log, y = estimated_variance)
) +
  geom_point(alpha = 0.2) +
  labs(
    title = "Estimated Error Variance",
    x = "Fitted Stability Rate (%)",
    y = "Estimated Variance"
  )


## Create inverse-variance weights

diagnostic_log <- diagnostic_log |>
  mutate(
    wls_weight = 1 / estimated_variance
  )

range(diagnostic_log$wls_weight)


## Weighted least squares model

model_wls <- lm(
  stability_pct ~ sed_pct * school_level +
    el_pct + swd_pct + log_enrollment,
  data = diagnostic_log,
  weights = wls_weight
)

summary(model_wls)


## Diagnostics for WLS model

plot(model_wls, which = 1)
plot(model_wls, which = 3)


## Check fitted values from WLS model

range(fitted(model_wls))

sum(
  fitted(model_wls) < 0 |
    fitted(model_wls) > 100
)


## Influence diagnostics for WLS model

cooks_d <- cooks.distance(model_wls)

summary(cooks_d)


## Number of observations exceeding Cook's distance threshold

which(cooks_d > 4 / nrow(diagnostic_log)) |>
  length()


## Ten observations with largest Cook's distances

order(cooks_d, decreasing = TRUE)[1:10]


## Inspect most influential schools

diagnostic_log |>
  mutate(
    cooks_d = cooks_d,
    row_id = row_number()
  ) |>
  arrange(desc(cooks_d)) |>
  select(
    row_id,
    school_name,
    school_level,
    stability_pct,
    sed_pct,
    enrollment,
    adjusted_enrollment,
    cooks_d
  ) |>
  slice_head(n = 10)