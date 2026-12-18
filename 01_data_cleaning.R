library(tidyverse)
library(haven)
library(glue)
library(labelled)
library(janitor)
# library(synthpop)
library(broom)

rm(list = ls())

select <- dplyr::select

# 1. Create Functions and Helpers ----
flds <- Sys.getenv() %>%
  imap(~ ifelse(str_detect(.y, "_fld$"), .x, NA)) %>%
  discard(is.na) %>%
  set_names(., str_remove(names(.), "_fld$"))

negative_to_na <- function(x){
  na_range(x) <- c(-Inf, -1)
  user_na_to_na(x)
}

reverse_scale <- function(x){
  max_x <- max(x, na.rm = TRUE)
  min_x <- min(x, na.rm = TRUE)
  
  return((max_x + min_x) - x)
}

dict_to_fct <- function(x, dict){
  factor(dict[x], unique(dict))
}

tidy_mod <- function(mod, term, ...){
  tidy(mod, conf.int = TRUE, ...) %>%
    filter(term == !!term) %>%
    select(estimate, conf.low, conf.high)
}

prep_raw_df <- function(df){
  df %>%
    rename_with(str_to_lower) %>%
    mutate(across(where(is.labelled), negative_to_na))
}

zap_df <- function(df){
  df %>%
    drop_na() %>%
    zap_label() %>% 
    zap_labels() %>%
    zap_formats()
}


# 2. NCDS ----
ncds_50y <- glue("{flds$ncds}/50y/ncds_2008_followup.dta") %>%
  read_dta(col_select = c(NCDSID, N8PCHOME, N8HPCUSE))

ncds_55y <- glue("{flds$ncds}/55y/ncds_2013_flatfile.dta") %>%
  read_dta(col_select = c("NCDSID", "N9SURVER", "N9MODEXP", "N9CMSEX",
                          matches("N9CASP[1-6]"), "N9FINNOW", "N9RTWK65"))

ncds <- right_join(ncds_50y,
                   ncds_55y,
                   by = "NCDSID") %>%
  prep_raw_df() %>%
  mutate(
    female_55 = as.integer(n9cmsex) - 1,
    
    comp_use_50 = case_when(
      n8pchome == 2 ~ 0,
      n8hpcuse %in% 3:5 ~ 0,
      n8hpcuse %in% 1:2 ~ 1
    ),
    
    mode_tel_55 = 2 - n9surver, # Binary variable for participating via telephone
    arm_tel_55 = negative_to_na(n9modexp), # Binary variable for telephone-only experimental arm     # (NA for  participants who were ineligble for the experiment)
    
    finance_situation_55 = reverse_scale(n9finnow),
    finance_difficulty_55 =  case_when(n9finnow %in% 1:2 ~ 0,
                                       n9finnow %in% 3:5 ~ 1)
  ) %>%
  select(matches("_(50|55)$")) %>%
  zap_df()

glimpse(ncds)
lm(finance_situation_55 ~ comp_use_50, ncds) %>% 
  tidy_mod("comp_use_50")
lm(finance_difficulty_55 ~ comp_use_50, ncds) %>% 
  tidy_mod("comp_use_50")
saveRDS(ncds, "ncds.Rds")

# 3. Next Steps ----
next_steps <- glue("{flds$ns}/ns8_2015_main_interview.dta") %>%
  read_dta(col_select = c(NSID, W8MODE, W8CMSEX, W8LOIL, W8LOLR0G)) %>%
  prep_raw_df() %>%
  mutate(web_mode = case_when(w8mode %in% 2:3 ~ 0,
                              w8mode == 1 ~ 1),
         female = ifelse(w8cmsex %in% 1:2, w8cmsex - 1, NA),
         mh_cond = case_when(w8loil == 2 ~ 0,
                                     w8lolr0g == 2 ~ 0,
                                     w8lolr0g == 1 ~ 1)) %>%
  select(web_mode:last_col()) %>%
  zap_df()

glimpse(next_steps)
glm(mh_cond ~ female,
    family = binomial,
    data = next_steps) %>% 
  tidy_mod("female", exponentiate = TRUE)
saveRDS(next_steps, "next_steps.Rds")

