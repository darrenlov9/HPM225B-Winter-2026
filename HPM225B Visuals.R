library(tidyverse)
library(survey)
library(srvyr)
library(ggeffects)
library(broom)
library(modelsummary)
library(patchwork)

# Create survey design
df_225b <- df %>% filter(!is.na(WTMEC2YR))
nhanes_design <- svydesign(
  id = ~SDMVPSU,
  strata = ~SDMVSTRA,
  weights = ~WTMEC2YR,
  nest = TRUE,
  data = df_225b
)

# Optional srvyr version for dplyr workflow
nhanes_srvyr <- as_survey(nhanes_design)


age_sex_dist <- nhanes_srvyr %>%
  group_by(age_cat, RIAGENDR) %>%
  summarise(p = survey_mean(vartype = "ci"))

ggplot(age_sex_dist,
       aes(x = age_cat, y = p, fill = factor(RIAGENDR))) +
  geom_col(position = "dodge") +
  geom_errorbar(aes(ymin = p_low, ymax = p_upp),
                position = position_dodge(.9),
                width = .2) +
  labs(y = "Weighted Proportion",
       fill = "Sex",
       title = "Weighted Age Distribution by Sex") +
  theme_minimal()


food_race <- nhanes_srvyr %>%
  group_by(race, food_security_cat) %>%
  summarise(p = survey_mean(vartype = "ci"))

ggplot(food_race,
       aes(x = race, y = p, fill = food_security_cat)) +
  geom_col(position = "fill") +
  labs(y = "Proportion",
       title = "Food Security Status by Race") +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    legend.position = "bottom"
  )

# Relationship in data ----

ggplot(df, aes(x = sugar_pct_kcal, y = BMXBMI)) +
  geom_point(alpha = 0.2) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(title = "Sugar Intake (% kcal) and BMI",
       x = "Sugar (% of kcal)",
       y = "BMI") +
  theme_minimal()

ggplot(df, aes(x = factor(fiber_t), y = BMXBMI)) +
  geom_boxplot() +
  labs(title = "BMI by Fiber Intake Tertile",
       x = "Fiber Tertile",
       y = "BMI") +
  theme_minimal()


# Multivariate ----

model1 <- svyglm(diabetes ~ factor(plant_forward_tertile) +
                   RIDAGEYR + factor(RIAGENDR) +
                   race + pir_q,
                 design = nhanes_design,
                 family = quasibinomial())

tidy_model <- broom::tidy(model1, exponentiate = TRUE, conf.int = TRUE)

forest_data <- tidy_model %>%
  filter(str_detect(term, "plant_forward_tertile"))

ggplot(forest_data,
       aes(x = estimate, y = term)) +
  geom_point() +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.2) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  labs(x = "Adjusted Odds Ratio",
       y = "",
       title = "Adjusted Association Between Plant-Forward Diet and Diabetes") +
  theme_minimal()

pred <- ggpredict(model1, terms = "plant_forward_tertile")

ggplot(pred,
       aes(x = x, y = predicted)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high),
                width = .2) +
  labs(y = "Predicted Probability of Diabetes",
       x = "Plant-Forward Diet Tertile") +
  theme_minimal()
bmi_trend <- nhanes_srvyr %>%
  group_by(cycle) %>%
  summarise(mean_bmi = survey_mean(BMXBMI, vartype = "ci"))

# Trends ----

bmi_trend <- nhanes_srvyr %>%
  group_by(cycle) %>%
  summarise(mean_bmi = survey_mean(BMXBMI, vartype = "ci",na.rm = T))

ggplot(bmi_trend,
       aes(x = cycle, y = mean_bmi, group = 1)) +
  geom_line() +
  geom_point() +
  geom_ribbon(aes(ymin = mean_bmi_low,
                  ymax = mean_bmi_upp),
              alpha = 0.2) +
  labs(title = "Trend in Mean BMI Across NHANES Cycles",
       y = "Mean BMI") +
  theme_minimal()


diab_trend <- nhanes_srvyr %>%
  group_by(cycle, race) %>%
  summarise(prev = survey_mean(diabetes, vartype = "ci",na.rm=T))

ggplot(diab_trend,
       aes(x = cycle, y = prev, group = race)) +
  geom_line() +
  geom_point() +
  facet_wrap(~ race) +
  labs(y = "Diabetes Prevalence",
       title = "Diabetes Trends by Race") +
  theme_minimal()


# Causal Assumptions ----

library(dagitty)
library(ggdag)

dag <- dagitty("
dag {
  sugar -> diabetes
  age -> sugar
  age -> diabetes
  pir_q -> sugar
  pir_q -> diabetes
  mvpa_min_wk -> diabetes
}
")

ggdag(dag, layout = "circle") +
  theme_dag()

# Model credibility ----

# Unweighted prevalence
mean(df$diabetes, na.rm = TRUE)

# Weighted prevalence
svymean(~diabetes, nhanes_design,na.rm = T)


# Decision making ----

pred_df <- as.data.frame(pred)

ggplot(pred_df,
       aes(x = x, y = predicted)) +
  geom_col() +
  labs(y = "Predicted Probability",
       title = "Absolute Risk of Diabetes by Diet Pattern") +
  theme_minimal()



model_lin <- svyglm(BMXBMI ~ sugar_pct_kcal + RIDAGEYR +
                      factor(RIAGENDR) + race,
                    design = nhanes_design)

library(ggeffects)
pred_lin <- ggpredict(model_lin, terms = "sugar_pct_kcal [all]")

ggplot(pred_lin, aes(x = x, y = predicted)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2) +
  labs(x = "Sugar (% kcal)",
       y = "Predicted BMI",
       title = "Predicted BMI Across Sugar Intake") +
  theme_minimal(base_size = 14)
