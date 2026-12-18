library(tidyverse)
library(broom)
library(skimr)
library(janitor)
library(glue)
library(expm)
library(MASS)
library(AER)

rm(list = ls())

select <- dplyr::select

# 1. Load Data and Create Helpers ----
## a. Data ----
ncds <- readRDS("ncds.Rds")
next_steps <- readRDS("next_steps.Rds")

## b. Helpers ----
tidy_model <- function(model, term, ...){ 
  tidy(model, conf.int = TRUE, ...) %>%
    filter(term == !!term) %>%
    select(beta = estimate,
           se = std.error,
           lci = conf.low, 
           uci = conf.high)
}


format_value <- function(value, dp){
  round(value, dp) %>% format(nsmall = dp)
}

format_estimate <- function(res, dp = 2, reverse_sign = FALSE){
  if(reverse_sign){
    res <- res %>%
      mutate(across(c(beta, lci, uci), ~ .x * -1))
  }
  glue("{format_value(res$beta, dp)} (95% CI = {format_value(res$lci, dp)}, {format_value(res$uci, dp)})")
}

# 2. Counterfactual Simulation ----
## a. Standard Models ----
rc_basic_models <- list(
  raw = lm(finance_situation_55 ~ comp_use_50, data = ncds) %>% 
    tidy_model("comp_use_50"),
  ind = lm(finance_situation_55 ~ comp_use_50 + mode_tel_55, data = ncds) %>% 
    tidy_model("comp_use_50"),
  iv = ivreg(finance_situation_55 ~ comp_use_50 + mode_tel_55 |
               comp_use_50 + arm_tel_55, 
             data = ncds) %>% 
    tidy_model("comp_use_50")
)

map(rc_basic_models, format_estimate)

## b. Counterfactual Simulation ----
finance_situation_sd <- ncds %>%
  filter(mode_tel_55 == 0) %>%
  summarise(sd = sd(finance_situation_55, na.rm = TRUE)) %>%
  pull(sd)

run_finenet_sim <- function(input_sd){
  ncds_sim <- ncds %>% 
    mutate(
      finance_situation_sim = ifelse(
        mode_tel_55 == 0,
        finance_situation_55,
        finance_situation_55 - !!input_sd*finance_situation_sd
      )
    )
  
  lm(finance_situation_sim ~ comp_use_50, 
     data = ncds_sim) %>%
    tidy_model("comp_use_50")
}

rc_fine <- tibble(input_sd = seq(from = 0, to = 0.5, by = 0.1)) %>%
  mutate(res = map(input_sd, run_finenet_sim)) %>%
  unnest(res)

rc_fine %>%
  filter(input_sd == 0.2) %>%
  format_estimate()

## c. Mode Effect Size ----
ivreg(finance_situation_55 ~ comp_use_50 + mode_tel_55 |
        comp_use_50 + arm_tel_55, 
      data = ncds) %>% 
  tidy_model("mode_tel_55") %>%
  mutate(
    across(everything(), ~ .x / !!finance_situation_sd)
  ) %>%
  format_estimate()

## d. Plot ----
mod_dict <- c(raw = "No Mode Adjustment",
              ind = "Adjustment for Mode Indicator",
              iv = "Instrumental Variables")

bind_rows(rc_basic_models, .id = "mod") %>%
  bind_rows(rc_fine) %>%
  mutate(mod = ifelse(is.na(mod),
                      glue("{input_sd} SD"),
                      mod_dict[mod]) %>%
           str_wrap(16) %>%
           fct_inorder(),
         type = ifelse(is.na(input_sd),
                       "",
                       "Counterfactual Simulation")) %>%
  ggplot() +
  aes(x = mod, y = beta, ymin = lci, ymax = uci) +
  facet_wrap(~ type, scales = "free_x", 
             strip.position = "bottom") +
  geom_hline(yintercept = 0) +
  geom_pointrange() +
  theme_minimal() +
  theme(strip.placement = "outside",
        axis.title = element_text(size = 10),
        axis.text  = element_text(size = 9),
        strip.text  = element_text(size = 9),
        axis.text.x = element_text(angle = 45, hjust = 1),
        axis.title.y = element_text(angle = 0, vjust = 0.5)) +
  labs(x = NULL,
       y = "Difference\nin Mean\nFinancial\nSecurity\n(+ 95% CIs)")
ggsave("images/counterfactual_simulation_plot.png",
       width = 16, height = 9.9, 
       dpi = 300, units = "cm")

# 3. MC-SIMEX ----
## a. Step 1: Misclassification Matrix ----
misclass_matrix <- matrix(
  c(1, 1 - 1/1.13,
    0, 1/1.13),
  ncol = 2,
  byrow = TRUE,
  dimnames = list(c("Non-Case", "Case"),
                  c("Non-Case", "Case"))
)

misclass_matrix

## b. Step 2: Simulation ----
run_mcsimex <- function(k, b){
  set.seed(b)
  
  misclass_y <- expm(k * logm(misclass_matrix))
  
  ncds_sim <- ncds %>%
    mutate(
      rand_sim = runif(n()),
      finance_difficulty_sim = case_when(
        mode_tel_55 == 0 ~ finance_difficulty_55,
        finance_difficulty_55 == 1 & rand_sim < misclass_y[1, 2] ~ 0,
        TRUE ~ finance_difficulty_55
      )
    )
  
  lm(finance_difficulty_sim ~ comp_use_50, 
     data = ncds_sim) %>%
    tidy_model("comp_use_50")
}

mcsimex_step1 <- expand_grid(k = seq(from = 0, to = 2.5, by = 0.25),
                             b = 1:500) %>%
  mutate(map2_dfr(k, b, run_mcsimex))

mcsimex_step2_input_withvar <- mcsimex_step1 %>%
  group_by(k) %>%
  summarise(
    estimate = mean(beta),
    naive_var = mean(se^2),
    sim_var = var(beta),
    jack_var = naive_var - sim_var
  ) %>%
  rename(beta = estimate) %>%
  mutate(k_plus = k + 1)

## c. Step 3: Extrapolation ----
mcsimex_beta_mod <- lm(beta ~ k_plus + I(k_plus^2),
                       data = mcsimex_step2_input_withvar)
mcsimex_var_mod <- lm(jack_var ~ k_plus + I(k_plus^2),
                      data = mcsimex_step2_input_withvar)

mcsimex_estimate <- coef(mcsimex_beta_mod)["(Intercept)"]
mcsimex_variance <- coef(mcsimex_var_mod)["(Intercept)"]
mcsimex_se <- sqrt(mcsimex_variance)


mcsimex_res <- tibble(
  beta = mcsimex_estimate,
  se = mcsimex_se,
  lci = beta - qnorm(0.975) * se, # Wald-type 95% confidence interval
  uci = beta + qnorm(0.975) * se
)

## d. Results Text ----
lm(finance_difficulty_55 ~ comp_use_50, 
   data = ncds) %>%
  tidy_model("comp_use_50") %>%
  mutate(across(everything(), ~ .x * 100)) %>%
  format_estimate(reverse_sign = TRUE)

mode_binary_model <- lm(finance_difficulty_55 ~ comp_use_50 + mode_tel_55, 
                        data = ncds) %>%
  tidy_model("comp_use_50")

mode_binary_model %>%
  mutate(across(everything(), ~ .x * 100)) %>%
  format_estimate(reverse_sign = TRUE)

mcsimex_res %>%
  mutate(across(everything(), ~ .x * 100)) %>%
  format_estimate(reverse_sign = TRUE)

## e. Plot Results ----
mcsimex_curve <- tibble(k_plus = seq(from = 0, to = 3.5, by = 0.001)) %>%
  mutate(
    .fitted = predict(mcsimex_beta_mod, newdata = .), # Predicted beta at each k_plus
    fitted_var = predict(mcsimex_var_mod, newdata = .), # Predicted variance at each k_plus
    fitted_se = sqrt(pmax(fitted_var, 0)), # This guards against predicted variance being below 0, which can happen due to jack_var < 0
    lci = .fitted - qnorm(0.975) * fitted_se,
    uci = .fitted + qnorm(0.975) * fitted_se,
    extrapolate = ifelse(k_plus < 1, "Extrapolated", "Simulated") # Label, as before
  )

set.seed(1)
ggplot() +
  aes(x = k_plus) +
  geom_ribbon(data = mcsimex_curve,
              aes(ymin = lci, ymax = uci, fill = extrapolate), 
              alpha = 0.2) +
  geom_jitter(data = mcsimex_step1 %>% mutate(k_plus = k + 1) %>% filter(k > 0),
              aes(y = beta, group = k_plus),
              alpha = 0.05, color = "#0072B2",
              height = 0) +
  geom_hline(yintercept = mode_binary_model$beta,
             color = "red", linetype = "dashed") +
  annotate(geom = "text", label = "Regression Adjustment Estimate",
           x = Inf, y = mode_binary_model$beta,
           color = "red", hjust = 1, vjust = 1.5,
           size = 9, size.unit = "pt") +
  geom_line(data = mcsimex_curve,
            aes(y = .fitted, color = extrapolate)) +
  geom_point(data = mcsimex_step2_input_withvar, aes(y = beta)) +
  geom_point(data = mcsimex_curve %>% filter(k_plus == 0), 
             aes(y = .fitted), color = "red", size = 2) +
  scale_x_continuous(labels = \(x) as.numeric(x) - 1,
                     breaks = c(0:3, 3.5)) +
  scale_y_continuous(labels = \(x) round(100 * x)) +
  scale_color_manual(values = c("#CC79A7", "#0072B2")) +
  scale_fill_manual(values = c("#CC79A7", "#0072B2")) +
  theme_minimal() +
  theme(legend.position = "bottom",
        axis.text = element_text(size = 9),
        axis.title = element_text(size = 10),
        axis.title.y = element_text(angle = 0, vjust = 0.5)) +
  labs(x = "k",
       color = "Type",
       fill = "Type",
       y = "pp.\nDifference\nin Financial\nDifficulty\n(+ 95% CIs)")
ggsave("images/mcsimex_plot.png",
       width = 16, height = 9.9, 
       dpi = 300, units = "cm")


# 4. Simple Sensitivity Analysis ----
## a. Descriptives ----
rr_sex <- glm(mh_cond ~ female, 
              family = binomial(link = "log"), 
              data = next_steps) %>%
  tidy_model("female", exponentiate = TRUE)
format_estimate(rr_sex)

get_ns_sex_desc <- function(variable, dp){
  next_steps %>%
    rename(variable = {{ variable }}) %>%
    group_by(female) %>%
    summarise(prevalence = mean(variable)) %>%
    mutate(prevalence = format_value(prevalence * 100, !!dp) %>%
             paste0("%"))
}

get_ns_sex_desc(mh_cond, 2)
get_ns_sex_desc(web_mode, 1)

tabyl(next_steps, web_mode)

## b. Extreme Analysis ----
calculate_sensitivity_sex <- function(p_web, sens_telf2f){
  (1 * p_web) + (sens_telf2f * (1 - p_web))
}

calc_p_web_sex <- function(sex){
  next_steps %>%
    filter(female == !!sex) %>%
    summarise(p_web = mean(web_mode)) %>%
    pull(p_web)
}

p_web_female <- calc_p_web_sex(1)
p_web_male <- calc_p_web_sex(0)

calculate_sensitivity_sex(p_web_female, 0) / calculate_sensitivity_sex(p_web_male, 0)

calculate_sensitivity_sex(1, 1/1.23) / calculate_sensitivity_sex(0, 1/1.23)

calculate_sensitivity_sex(p_web_female, 1/1.23) / calculate_sensitivity_sex(p_web_male, 1/1.23) # Ratio of sensitivities with Goodman et al. mode effect (1.02)

rr_sex$beta / (p_web_female / p_web_male) # Worst-case lower bound on the true RR, VanderWeele & Li Theorem 1 (1.12)

## c. Determine Ratio ----
rr_to_sens_ratio <- function(rr){
  # rr = (p_web_female * 1 + (1-p_web_female) * sens_tel) / 
  #           (p_web_male * 1 + (1-p_web_male) * sens_tel)
  # This solves to:
  numerator <- p_web_female - p_web_male * rr
  denominator <- p_web_female - p_web_male * rr + rr - 1
  numerator / denominator
}
1/rr_to_sens_ratio(rr_sex$beta)
1/rr_to_sens_ratio(rr_sex$lci)
