library(survival)
library(tidyverse)
library(broom)
library(writexl)

if (!dir.exists(here::here('local_postprocessing_output'))) dir.create(here::here('local_postprocessing_output'))

smile.dimension_records_tib <- readRDS(here::here('smile.DT.rds')) %>%
  group_by(ID, Age, Interaction.partner) %>%
  mutate(
    Child.Smile.lead=shift(Child.Smile, -1),
    Child.Smile.dimension.time=case_when(
      Child.Smile != Child.Smile.lead ~ end.sec,
      Child.Smile.lead == Child.Smile ~ NA_real_,
      is.na(Child.Smile.lead) ~ end.sec
    ),
    Child.Smile.dimension.status=case_when(
      Child.Smile != Child.Smile.lead ~ 1,
      Child.Smile.lead == Child.Smile ~ NA_real_,
      is.na(Child.Smile.lead) ~ 0
    ),
    Adult.Smile.lead=shift(Adult.Smile, -1),
    Adult.Smile.dimension.time=case_when(
      Adult.Smile != Adult.Smile.lead ~ end.sec,
      Adult.Smile.lead == Adult.Smile ~ NA_real_,
      is.na(Adult.Smile.lead) ~ end.sec
    ),
    Adult.Smile.dimension.status=case_when(
      Adult.Smile != Adult.Smile.lead ~ 1,
      Adult.Smile.lead == Adult.Smile ~ NA_real_,
      is.na(Adult.Smile.lead) ~ 0
    )
  ) %>% ungroup()

#################
# descriptives of how much % of time person was smiling
# Table S4. Mean and Standard Deviation of Percentage of Times Spent Smiling, by Dyad Member, Infant Age, Adult Interaction Partner, and Infant Gender

smile_percent_times_tib <- readRDS(here::here('smile.DT.rds')) %>%
  mutate(
    child.smiling=if_else(Child.Smile==1, dur.sec/Duration.Observation, 0),
    adult.smiling=if_else(Adult.Smile==1, dur.sec/Duration.Observation, 0)
  ) %>%
  group_by(ID, Age, Interaction.partner, Child.gender) %>%
  summarize(
    child.smiling.proportion=sum(child.smiling),
    adult.smiling.proportion=sum(adult.smiling)
  ) %>%
  group_by(Age, Interaction.partner, Child.gender) %>%
  summarize(
    child_smiling_proportion.mean=mean(child.smiling.proportion),
    child_smiling_proportion.sd=sd(child.smiling.proportion),
    adult_smiling_proportion.mean=mean(adult.smiling.proportion),
    adult_smiling_proportion.sd=sd(adult.smiling.proportion)
  ) %>%
  pivot_longer(
    cols=ends_with('.mean') | ends_with('.sd'),
    names_to=c('dyad_member', '.value'),
    names_sep='\\.',
    values_to='proportion_value'
  ) %>%
  mutate(
    dyad_member = dyad_member %>% str_replace('_smiling_proportion', '') %>%
      factor(levels=c('child', 'adult'), labels=c('infant', 'adult')),
    mean=100*mean,
    sd=100*sd
  )
smile_percent_times_tib

write_xlsx(smile_percent_times_tib, here::here('local_postprocessing_output/descriptives_smile_percent_times.xlsx'))

#################
# descriptives of transitions
# Table S5. Median and Interquartile Range (IQR) of Smiling (and non Smiling) by Dyad Member (Person Who Begins or Ends Smile), Infant Age, Adult Interaction Partner, and Smile State

child_smile.dimension_end_times_tib <- smile.dimension_records_tib %>%
  filter(!is.na(Child.Smile.dimension.time)) %>%
  select(ID, Age, Interaction.partner, end.sec, Child.Smile, Child.Smile.dimension.time, Child.Smile.dimension.status) %>%
  group_by(ID, Age, Interaction.partner) %>%
  mutate(Child.Smile.dimension.dtime=Child.Smile.dimension.time-shift(Child.Smile.dimension.time, fill=0))
child_smile_end_times_tib <- child_smile.dimension_end_times_tib %>%
  filter(Child.Smile==1)
child_nosmile_end_times_tib <- child_smile.dimension_end_times_tib %>%
  filter(Child.Smile==0)

adult_smile.dimension_end_times_tib <- smile.dimension_records_tib %>%
  filter(!is.na(Adult.Smile.dimension.time)) %>%
  select(ID, Age, Interaction.partner, end.sec, Adult.Smile, Adult.Smile.dimension.time, Adult.Smile.dimension.status) %>%
  group_by(ID, Age, Interaction.partner) %>%
  mutate(Adult.Smile.dimension.dtime=Adult.Smile.dimension.time-shift(Adult.Smile.dimension.time, fill=0))
adult_smile_end_times_tib <- adult_smile.dimension_end_times_tib %>%
  filter(Adult.Smile==1)
adult_nosmile_end_times_tib <- adult_smile.dimension_end_times_tib %>%
  filter(Adult.Smile==0)

quantiles_by_face_age_adult.type_tib <- bind_rows(
  survfit(Surv(Child.Smile.dimension.dtime, Child.Smile.dimension.status) ~ paste(Age, Interaction.partner), data=child_smile_end_times_tib) %>%
    quantile() %>%
    `$`('quantile') %>%
    as.data.frame() %>%
    rownames_to_column() %>%
    as_tibble() %>%
    add_column(child_vs_adult='child', face='smile'),
  survfit(Surv(Child.Smile.dimension.dtime, Child.Smile.dimension.status) ~ paste(Age, Interaction.partner), data=child_nosmile_end_times_tib) %>%
    quantile() %>%
    `$`('quantile') %>%
    as.data.frame() %>%
    rownames_to_column() %>%
    as_tibble() %>%
    add_column(child_vs_adult='child', face='no smile'),
  survfit(Surv(Adult.Smile.dimension.dtime, Adult.Smile.dimension.status) ~ paste(Age, Interaction.partner), data=adult_smile_end_times_tib) %>%
    quantile() %>%
    `$`('quantile') %>%
    as.data.frame() %>%
    rownames_to_column() %>%
    as_tibble() %>%
    add_column(child_vs_adult='adult', face='smile'),
  survfit(Surv(Adult.Smile.dimension.dtime, Adult.Smile.dimension.status) ~ paste(Age, Interaction.partner), data=adult_nosmile_end_times_tib) %>%
    quantile() %>%
    `$`('quantile') %>%
    as.data.frame() %>%
    rownames_to_column() %>%
    as_tibble() %>%
    add_column(child_vs_adult='adult', face='no smile')
) %>%
  mutate(
    Age=rowname %>% str_extract('4|8'),
    Interaction.partner = rowname %>% str_extract('father|mother|stranger') %>% factor(levels=c('mother', 'father', 'stranger')),
    child_vs_adult = factor(child_vs_adult, levels=c('child', 'adult')),
    face = factor(face, levels=c('smile', 'no smile'))
  ) %>%
  select(Age, Interaction.partner, child_vs_adult, face, `25th`=`25`, `50th`=`50`, `75th`=`75`) %>%
  arrange(Age, Interaction.partner, child_vs_adult, face) %>%
  mutate(
    duration.median=`50th`,
    duration.IQR=`75th`-`25th`,
    rate.of.transition.out.median=1/`50th`,
    rate.of.transition.out.IQR = 1/`25th` - 1/`75th`
  ) %>%
  select(-c(`25th`, `50th`, `75th`))

write_xlsx(quantiles_by_face_age_adult.type_tib, here::here('local_postprocessing_output/descriptives_transitions.xlsx'))

