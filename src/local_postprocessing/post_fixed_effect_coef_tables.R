library(tidyverse)
library(MuMIn)
library(data.table)
library(fastDummies)
library(gratia)

source(here::here('src/local_postprocessing/make.model.avg.baseline.time0.pred.mat.R'))
source(here::here('src/local_postprocessing/make.model.avg.pred.mat.R'))

if (!dir.exists(here::here('local_postprocessing_output'))) dir.create(here::here('local_postprocessing_output'))

#############
# Calculations supporting narrative

# main effect coefficients
(summary(model.avg(model.sel(evaluated.time_bam_coord[1:19])))$coefmat.subset %>%
  as.data.frame() %>% rownames_to_column())[9:40,] %>% as_tibble() %>% arrange(-abs(`z value`))

# 2-way interaction coefficients: no |z| reaching 1.7
summary(model.avg(model.sel(evaluated.time_bam_coord[1:19])))$coefmat.subset %>%
  as.data.frame() %>% rownames_to_column() %>% filter(str_count(rowname, ':') == 2) %>% arrange(-abs(`z value`))

# 3-way interaction coefficients: two |z| reach 2 ...
# ... 8-month-old boys interacting with stranger: fromstate.ac_00.flip1.num (z=2.14)
# ... 8-month-old boys interacting with father: fromstate.ac_10.flip1.num (z=3.05)
summary(model.avg(model.sel(evaluated.time_bam_coord[1:19])))$coefmat.subset %>%
  as.data.frame() %>% rownames_to_column() %>% filter(str_count(rowname, ':') > 2) %>% arrange(-abs(`z value`)) %>%
  mutate( lo=Estimate-qnorm(.975)*`Adjusted SE`, hi=Estimate+qnorm(.975)*`Adjusted SE` ) %>%
  mutate( hr.lo=exp(lo), hr=exp(Estimate), hr.hi=exp(hi))


baseline.hazards_tib <- make.model.avg.baseline.time0.pred.mat(evaluated.time_bam_coord[1:19], 8, model_weights) %>%
  mutate( lo=Estimate-qnorm(.975)*`Adjusted SE`, hi=Estimate+qnorm(.975)*`Adjusted SE` ) %>%
  mutate( hr.lo=exp(lo), hr=exp(Estimate), hr.hi=exp(hi))
baseline.hazards_tib %>%
  filter(str_detect(rowname, 'ac_00')) %>%
  pull(Estimate) %>%
  diff() %>%
  exp() # 1st row of coef plot
baseline.hazards_tib %>%
  filter(str_detect(rowname, 'ac_10')) %>%
  pull(Estimate) %>%
  diff() %>%
  exp() # 3rd row of coef plot
baseline.hazards_tib %>%
  filter(str_detect(rowname, 'ac_11')) %>%
  pull(Estimate) %>%
  diff() %>%
  exp() # 4th row of coef plot
baseline.hazards_tib %>%
  filter(str_detect(rowname, 'ac_01')) %>%
  pull(Estimate) %>%
  diff() %>%
  exp() # 2nd row of coef plot

#############
# Calculations Supporting Fixed Effect Coefficient Table

fixed_effects_for_table_tib <- bind_rows(
  make.model.avg.baseline.time0.pred.mat(evaluated.time_bam_coord[1:19], 8, model_weights),
  (summary(model.avg(model.sel(evaluated.time_bam_coord[1:19])))$coefmat.subset %>%
     as.data.frame() %>% rownames_to_column())[-(1:8),] %>% as_tibble()
) %>%
  filter(!str_detect(rowname, 'cumdur') & !str_detect(rowname, 'IDf')) %>%
  mutate(states=gsub('^.*:', '', rowname)) %>%
  mutate(fromcode=str_extract(states, '[0-1][0-1]')) %>%
  mutate(
    fromcode.a=str_extract(fromcode, '^.'),
    fromcode.c=str_extract(fromcode, '.$')
  ) %>%
  mutate(flipcode=str_extract(states, 'p[0-1]') %>% str_extract('[0-1]')) %>%
  mutate(
    tocode.a=as.character(bitwXor(as.numeric(fromcode.a), 1-as.numeric(flipcode))),
    tocode.c=as.character(bitwXor(as.numeric(fromcode.c), as.numeric(flipcode)))
  ) %>%
  mutate(
    fromcode.ac.tocode.ac=paste0(fromcode.a, fromcode.c, '.', tocode.a, tocode.c)
  ) %>%
  mutate(
    bw_session_predictor=case_when(
      
      str_detect(rowname, 'Baseline') ~ 'Baseline: 4-month-old girl with mother at time 0',
      
      str_count(rowname, ':') == 1 & str_detect(rowname, '8-month-old') ~ 'Age Group',
      str_count(rowname, ':') == 1 & str_detect(rowname, 'father') ~ 'Interaction Partner',
      str_count(rowname, ':') == 1 & str_detect(rowname, 'stranger') ~ 'Interaction Partner',
      str_count(rowname, ':') == 1 & str_detect(rowname, 'boy') ~ 'Child Gender',
      
      str_count(rowname, ':') == 2 & str_detect(rowname, '8-month-old') & str_detect(rowname, 'father') ~ "Age Group : Interaction Partner",
      str_count(rowname, ':') == 2 & str_detect(rowname, '8-month-old') & str_detect(rowname, 'stranger') ~ "Age Group : Interaction Partner",
      
      str_count(rowname, ':') == 2 & str_detect(rowname, '8-month-old') & str_detect(rowname, 'boy') ~ "Age Group : Infant Gender",
      
      str_count(rowname, ':') == 2 & str_detect(rowname, 'father') & str_detect(rowname, 'boy') ~ "Interaction Partner : Infant Gender",
      str_count(rowname, ':') == 2 & str_detect(rowname, 'stranger') & str_detect(rowname, 'boy') ~ "Interaction Partner : Infant Gender",
      
      str_count(rowname, ':') == 3 & str_detect(rowname, 'father')  ~ 'Age Group : Interaction partner : Infant Gender',
      str_count(rowname, ':') == 3 & str_detect(rowname, 'stranger') ~ 'Age Group : Interaction partner : Infant Gender',
      
      .default=NA_character_
    ) %>%
      fct_relevel(
        'Baseline: 4-month-old girl with mother at time 0',
        'Age Group',
        'Interaction Partner',
        'Child Gender',
        'Age Group : Interaction Partner',
        'Age Group : Infant Gender',
        'Interaction Partner : Infant Gender',
        'Age Group : Interaction partner : Infant Gender'
      )
  ) %>%
  mutate(
    bw_session_level=case_when(
      
      str_detect(rowname, 'Baseline') ~ 'Baseline',
      
      str_count(rowname, ':') == 1 & str_detect(rowname, '8-month-old') ~ '8-month-old',
      str_count(rowname, ':') == 1 & str_detect(rowname, 'father') ~ 'father',
      str_count(rowname, ':') == 1 & str_detect(rowname, 'stranger') ~ 'stranger',
      str_count(rowname, ':') == 1 & str_detect(rowname, 'boy') ~ 'boy',
      
      str_count(rowname, ':') == 2 & str_detect(rowname, '8-month-old') & str_detect(rowname, 'father') ~ "8-month-old : father",
      str_count(rowname, ':') == 2 & str_detect(rowname, '8-month-old') & str_detect(rowname, 'stranger') ~ "8-month-old : stranger",
      
      str_count(rowname, ':') == 2 & str_detect(rowname, '8-month-old') & str_detect(rowname, 'boy') ~ "8-month-old : boy",
      
      str_count(rowname, ':') == 2 & str_detect(rowname, 'father') & str_detect(rowname, 'boy') ~ "father : boy",
      str_count(rowname, ':') == 2 & str_detect(rowname, 'stranger') & str_detect(rowname, 'boy') ~ "stranger : boy",
      
      str_count(rowname, ':') == 3 & str_detect(rowname, 'father')  ~ '8-month-old : father : boy',
      str_count(rowname, ':') == 3 & str_detect(rowname, 'stranger') ~ '8-month-old : stranger : boy',
      
      .default=NA_character_
    ) %>%
      fct_relevel(
        'Baseline',
        '8-month-old',
        'father',
        'stranger',
        'boy',
        '8-month-old : father',
        '8-month-old : stranger',
        '8-month-old : boy',
        'father : boy',
        'stranger : boy',
        '8-month-old : father : boy',
        '8-month-old : stranger : boy'
        
      )
  ) %>%
  mutate(
    row_number = row_number(),
    coef_ci_lo = Estimate - qnorm(.975)*`Std. Error`,
    coef_ci_hi = Estimate + qnorm(.975)*`Std. Error`,
    exp_coef = exp(Estimate),
    exp_ci_lo = exp(coef_ci_lo),
    exp_ci_hi = exp(coef_ci_hi)
  ) %>%
  arrange(bw_session_predictor, bw_session_level, fromcode.ac.tocode.ac) %>%
  mutate(row_number=row_number()) %>%
  select(row_number, bw_session_predictor, bw_session_level, fromcode.ac.tocode.ac, exp_coef, exp_ci_lo, exp_ci_hi, z=`z value`)

writexl::write_xlsx(fixed_effects_for_table_tib, here::here('local_postprocessing_output/table_of_fixed_coefficients.xlsx'))

