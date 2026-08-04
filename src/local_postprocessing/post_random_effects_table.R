library(tidyverse)
library(MuMIn)

source(here::here('src/local_postprocessing/make.model.avg.baseline.time0.pred.mat.R'))
source(here::here('src/local_postprocessing/make.model.avg.pred.mat.R'))

if (!dir.exists(here::here('local_postprocessing_output'))) dir.create(here::here('local_postprocessing_output'))

#############
# Calculations Supporting Residual and Random Effects (ICC) Table

random_and_resid_effects_for_table_tib <- bind_rows(
  make.model.avg.baseline.time0.pred.mat(evaluated.time_bam_coord[1:19], 8, model_weights),
  (summary(model.avg(model.sel(evaluated.time_bam_coord[1:19])))$coefmat.subset %>%
     as.data.frame() %>% rownames_to_column())[-(1:8),] %>% as_tibble()
) %>%
  filter(!str_detect(rowname, 'cumdur') & str_detect(rowname, 'IDf')) %>%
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
    bw_session_predictor = case_when(
      str_detect(rowname, 'Age.group') ~ 'Age.group',
      str_detect(rowname, 'Interaction.partner') ~ 'Interaction.partner',
      .default='Baseline'
    ) %>%
      factor(),
    coef_number = str_extract(rowname, '[0-9]+$') %>% as.numeric(),
    child_number_zerobased = (coef_number - 1) %% 58,
    child_number_zerobasedF = factor(child_number_zerobased),
    bw_session_level = case_when(
      bw_session_predictor == 'Age.group' ~
        if_else(coef_number <= 58, '4-month-old', '8-month-old'),
      bw_session_predictor == 'Interaction.partner' ~ case_when(
        coef_number <= 58 ~ 'mother',
        58 < coef_number & coef_number <= 58*2 ~ 'father',
        .default = 'stranger'
      ),
      .default = NA_character_
    )
  ) %>%
  arrange(bw_session_predictor, fromcode.ac.tocode.ac)

sigma_random_sigma_resid_and_icc_for_table_tib <- random_and_resid_effects_for_table_tib %>%
  group_by(bw_session_predictor, fromcode.ac.tocode.ac, child_number_zerobased) %>%
  summarize(
    mean_y=mean(Estimate),
    var_y=var(Estimate),
    n=n(),
    .groups='drop_last'
  ) %>%
  group_by(bw_session_predictor, fromcode.ac.tocode.ac) %>%
  summarize(
    sigma2_S = var(mean_y),
    sigma2_W = sum((n-1)*var_y) / sum(n-1),
    ICC = sigma2_S / (sigma2_S + sigma2_W),
    .groups='drop'
  ) %>%
  mutate(
    bw_session_predictor = bw_session_predictor %>%
      fct_relevel('Baseline', 'Age.group', 'Interaction.partner')
  ) %>%
  arrange(bw_session_predictor, fromcode.ac.tocode.ac)
sigma_random_sigma_resid_and_icc_for_table_tib

writexl::write_xlsx(sigma_random_sigma_resid_and_icc_for_table_tib, here::here('local_postprocessing_output/sigma_random_sigma_resid_and_icc_for_table_tib.xlsx'))

sigma_random_sigma_resid_and_icc_for_table_tib %>%
  group_by(bw_session_predictor) %>%
  summarize(median(ICC))

sigma_random_sigma_resid_and_icc_for_table_tib %>%
  group_by(fromcode.ac.tocode.ac ) %>%
  summarize(median(ICC, na.rm=TRUE))
