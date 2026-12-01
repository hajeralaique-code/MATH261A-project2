## 02_final-analysis.R

## Load packages

library(tidyverse)
library(np)


## Load cleaned data

analysis_data <- read_csv(
  "data/cleaned_data.csv",
  show_col_types = FALSE
)


## Prepare variables

analysis_data <- analysis_data |>
  mutate(
    school_level = relevel(
      factor(school_level),
      ref = "Elementary"
    ),
    log_enrollment = log(enrollment)
  )


## Fit OLS interaction model

model_ols <- lm(
  stability_pct ~ sed_pct * school_level +
    el_pct + swd_pct + log_enrollment,
  data = analysis_data
)


## Estimate variance function

variance_data <- analysis_data |>
  mutate(
    fitted_ols = fitted(model_ols),
    residual_ols = residuals(model_ols),
    squared_residual_ols = residual_ols^2
  )

variance_model <- npreg(
  squared_residual_ols ~ fitted_ols,
  data = variance_data
)


## Create inverse-variance weights

variance_data <- variance_data |>
  mutate(
    estimated_variance = fitted(variance_model),
    wls_weight = 1 / estimated_variance
  )


## Fit final weighted least squares model

model_final <- lm(
  stability_pct ~ sed_pct * school_level +
    el_pct + swd_pct + log_enrollment,
  data = variance_data,
  weights = wls_weight
)

summary(model_final)

## Estimated SED slopes by school level

coef_final <- coef(model_final)

sed_slopes <- tibble(
  school_level = c(
    "Elementary",
    "Elem-High Combo",
    "High",
    "Middle",
    "Ungraded"
  ),
  sed_slope = c(
    coef_final["sed_pct"],
    
    coef_final["sed_pct"] +
      coef_final["sed_pct:school_levelElem-High Combo"],
    
    coef_final["sed_pct"] +
      coef_final["sed_pct:school_levelHigh"],
    
    coef_final["sed_pct"] +
      coef_final["sed_pct:school_levelMiddle"],
    
    coef_final["sed_pct"] +
      coef_final["sed_pct:school_levelUngraded"]
  )
)

sed_slopes

## SED effect for a 10-percentage-point increase

sed_slopes <- sed_slopes |>
  mutate(
    effect_10pct = sed_slope * 10
  )

sed_slopes

## 95% confidence intervals for SED slopes

V <- vcov(model_final)

slope_info <- function(interaction_term = NULL) {
  
  if (is.null(interaction_term)) {
    estimate <- unname(coef(model_final)["sed_pct"])
    variance <- V["sed_pct", "sed_pct"]
  } else {
    estimate <- unname(
      coef(model_final)["sed_pct"] +
        coef(model_final)[interaction_term]
    )
    
    variance <- V["sed_pct", "sed_pct"] +
      V[interaction_term, interaction_term] +
      2 * V["sed_pct", interaction_term]
  }
  
  se <- sqrt(variance)
  
  c(
    estimate = estimate,
    lower = estimate - 1.96 * se,
    upper = estimate + 1.96 * se
  )
}

sed_ci <- bind_rows(
  Elementary = slope_info(),
  `Elem-High Combo` = slope_info(
    "sed_pct:school_levelElem-High Combo"
  ),
  High = slope_info(
    "sed_pct:school_levelHigh"
  ),
  Middle = slope_info(
    "sed_pct:school_levelMiddle"
  ),
  Ungraded = slope_info(
    "sed_pct:school_levelUngraded"
  ),
  .id = "school_level"
)

sed_ci

## Convert effects to a 10-percentage-point increase in SED

sed_results <- sed_ci |>
  mutate(
    effect_10pct = estimate * 10,
    lower_10pct = lower * 10,
    upper_10pct = upper * 10
  )

sed_results

## Final figure: SED effect by school level

sed_results <- sed_results |>
  mutate(
    school_level = factor(
      school_level,
      levels = c(
        "Elementary",
        "Middle",
        "High",
        "Elem-High Combo",
        "Ungraded"
      )
    )
  )

sed_effect_plot <- ggplot(
  sed_results,
  aes(
    x = school_level,
    y = effect_10pct,
    ymin = lower_10pct,
    ymax = upper_10pct
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  geom_pointrange() +
  labs(
    title = "Association Between Socioeconomic Disadvantage and Student Stability",
    subtitle = "Estimated effect of a 10-percentage-point increase in socioeconomic disadvantage",
    x = "School Level",
    y = "Change in Stability Rate (percentage points)"
  ) +
  theme_minimal()

sed_effect_plot

ggsave(
  "paper/sed_effect_plot.png",
  plot = sed_effect_plot,
  width = 8,
  height = 5,
  dpi = 300
)

## Descriptive statistics for analysis variables

descriptive_stats <- analysis_data |>
  summarise(
    `Stability Rate (%)` =
      sprintf(
        "%.1f (%.1f); %.1f",
        mean(stability_pct),
        sd(stability_pct),
        median(stability_pct)
      ),
    
    `Socioeconomically Disadvantaged (%)` =
      sprintf(
        "%.1f (%.1f); %.1f",
        mean(sed_pct),
        sd(sed_pct),
        median(sed_pct)
      ),
    
    `English Learner (%)` =
      sprintf(
        "%.1f (%.1f); %.1f",
        mean(el_pct),
        sd(el_pct),
        median(el_pct)
      ),
    
    `Students with Disabilities (%)` =
      sprintf(
        "%.1f (%.1f); %.1f",
        mean(swd_pct),
        sd(swd_pct),
        median(swd_pct)
      ),
    
    Enrollment =
      sprintf(
        "%.1f (%.1f); %.1f",
        mean(enrollment),
        sd(enrollment),
        median(enrollment)
      )
  ) |>
  pivot_longer(
    everything(),
    names_to = "Variable",
    values_to = "Mean (SD); Median"
  )

descriptive_stats

## School-level distribution

school_level_counts <- analysis_data |>
  count(school_level) |>
  mutate(
    percent = 100 * n / sum(n)
  )

school_level_counts
