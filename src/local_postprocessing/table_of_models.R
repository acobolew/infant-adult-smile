library(tidyverse)
library(writexl)

if (!dir.exists(here::here('local_postprocessing_output'))) dir.create(here::here('local_postprocessing_output'))

# Table S3. Obtained AICc weighting and presence/absence of fixed effects for each of 19 fitted models.

# recode from the XYZ formulas (with Interaction.partner as X) that were ...
# ... part of the formulas used in mgcv to ABC formulas (with Infant.age as A) ...
# ... for use in manuscript

table_of_models_tib <- tibble(
  xyz_formula=c(
    "",
    "X",
    "Y",
    "X + Y",
    "Z",
    "X + Z",
    "Y + Z",
    "X + Y + Z",
    "X + Y + X:Y",
    "X + Y + Z + X:Y",
    "X + Z + X:Z",
    "X + Y + Z + X:Z",
    "X + Y + Z + X:Y + X:Z",
    "Y + Z + Y:Z",
    "X + Y + Z + Y:Z",
    "X + Y + Z + X:Y + Y:Z",
    "X + Y + Z + X:Z + Y:Z",
    "X + Y + Z + X:Y + X:Z + Y:Z",
    "X + Y + Z + X:Y + X:Z + Y:Z + X:Y:Z"
  ),
  aic_c = sapply(evaluated.time_bam_coord, AICc),
  delta_aic_c = aic_c - min(aic_c),
  akaike_weight = delta_aic_c %>%
    (\(.) exp(-0.5 * .)) %>%
    (\(.) ./sum(.)),
  model_weights=model_weights,
  mgcv_formula = xyz_formula %>%
    str_replace_all('X', 'Interaction.partner') %>%
    str_replace_all('Y', 'Age.group') %>%
    str_replace_all('Z', 'Child.gender'),
  abc_formula = mgcv_formula %>%
    str_replace_all('Age.group', 'A') %>%
    str_replace_all('Interaction.partner', 'B') %>%
    str_replace_all('Child.gender', 'C') %>%
    str_replace_all('B:A', 'A:B') %>%
    str_replace('B \\+ A', 'A + B') %>%
    str_replace('^$', 'null model (no such fixed effects)'),
  ms_formula = abc_formula %>%
    str_replace_all('A', 'Infant Age') %>%
    str_replace_all('B', 'Interaction Partner') %>%
    str_replace_all('C', 'Infant Gender'),
  A = if_else(str_detect(abc_formula, 'A'), '✓', ''),
  B = if_else(str_detect(abc_formula, 'B'), '✓', ''),
  C = if_else(str_detect(abc_formula, 'C'), '✓', ''),
  AB = if_else(str_detect(abc_formula, 'A:B'), '✓', ''),
  AC = if_else(str_detect(abc_formula, 'A:C'), '✓', ''),
  BC = if_else(str_detect(abc_formula, 'B:C'), '✓', ''),
  ABC = if_else(str_detect(abc_formula, 'A:B:C'), '✓', '')
) %>%
  arrange(desc(akaike_weight))

table_of_models_tib %>%
  select(abc_formula, A, B, C, AB, AC, BC, ABC, aic_c, delta_aic_c, akaike_weight) %>%
  writexl::write_xlsx(here::here('local_postprocessing_output/table_of_obtained_aicc_weights_for_all_19_models.xlsx'))

