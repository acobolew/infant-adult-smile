library(tidyverse)
library(readxl)
library(data.table)
library(ggforce)
library(pROC)
library(partR2)

source(here::here('src/local_reliability_check/auc_f1.R'))

manual_tib <- readRDS(here::here('smile.DT.rds')) %>%
  mutate(
    start.sec = case_when(
      ID==60 & Interaction.partner=='mother' & Age==4 ~ 3.07+start.sec,
      ID==51 & Interaction.partner=='stranger' & Age==8 ~ 20.02+start.sec,
      TRUE ~ start.sec
    ),
    end.sec = case_when(
      ID==60 & Interaction.partner=='mother' & Age==4 ~ 3.07+end.sec,
      ID==51 & Interaction.partner=='stranger' & Age==8 ~ 20.02+end.sec,
      TRUE ~ end.sec
    )
    
  ) %>%
  filter(!(ID==38 & Interaction.partner=='mother' & Age==8)) %>%
  select(ID, Age, Interaction.partner, start.sec, end.sec, Child.Smile, Adult.Smile)

auto_adult_filenames <- list.files(path=here::here('data/local_data/PyAFAR/PyAFAR_outputs_emotion_adult'), pattern=".*adult.*[.]csv", full.names=TRUE)
auto_child_filenames <- list.files(path=here::here('data/local_data/PyAFAR/PyAFAR_outputs_emotion_child'), pattern=".*child.*[.]csv", full.names=TRUE)
names(auto_adult_filenames) <- auto_adult_filenames
names(auto_child_filenames) <- auto_child_filenames

auto_adult_tib <-
  map_dfr(auto_adult_filenames, read_csv, .id='source_file') %>%
  filter(Occ_au_12 >= 0) %>%
  mutate(
    ID = source_file %>%
      str_extract('/[0-9][0-9][0-9]-') %>%
      str_replace('/', '') %>%
      str_replace('-', '') %>%
      as.numeric(),
    Age = source_file %>%
      str_extract('-[4|8]') %>%
      str_replace('-', '') %>%
      as.numeric(),
    Interaction.partner = source_file %>%
      str_extract('-[4|8][M|F|E]') %>%
      str_replace('-[4|8]', '') %>%
      case_match(
        'M' ~ 'mother',
        'F' ~ 'father',
        'E' ~ 'stranger'
      ),
    sec=Frame/29.97,
    sec_int=floor(sec),
    au12_binary=if_else(Occ_au_12>0.5000,1,0)
  ) %>%
  select(ID, Age, Interaction.partner, Frame, sec, sec_int, Occ_au_12, au12_binary, Int_au_12, Occ_au_6, Int_au_6)
auto_child_tib <-
  map_dfr(auto_child_filenames, read_csv, .id='source_file') %>%
  filter(Occ_au_12 >= 0) %>%
  mutate(
    ID = source_file %>%
      str_extract('/[0-9][0-9][0-9]-') %>%
      str_replace('/', '') %>%
      str_replace('-', '') %>%
      as.numeric(),
    Age = source_file %>%
      str_extract('-[4|8]') %>%
      str_replace('-', '') %>%
      as.numeric(),
    Interaction.partner = source_file %>%
      str_extract('-[4|8][M|F|E]') %>%
      str_replace('-[4|8]', '') %>%
      case_match(
        'M' ~ 'mother',
        'F' ~ 'father',
        'E' ~ 'stranger'
      ),
    sec=Frame/29.97,
    sec_int=floor(sec),
    au12_binary=if_else(Occ_au_12>0.5000,1,0)
  ) %>%
  select(ID, Age, Interaction.partner, Frame, sec, sec_int, Occ_au_12, au12_binary, Occ_au_6)

auto_adult_by_sec_tib <- auto_adult_tib %>%
  group_by(ID, Age, Interaction.partner, sec_int) %>%
  summarize(
    ac12_mean_prob_by_sec = mean(Occ_au_12),
    ac6_mean_prob_by_sec = mean(Occ_au_6),
    ac12_mean_intens_by_sec = mean(Int_au_12),
    ac6_mean_intens_by_sec = mean(Int_au_6),
    ac12_binary_once_by_sec = if_else(mean(Occ_au_12) < 0.5000, 1, 0),
    ac12_binary_twice_by_sec = if_else(mean(au12_binary) > 0.5000, 1, 0),
    ac12_max_prob_by_sec = max(Occ_au_12)
  ) %>%
  ungroup()
auto_child_by_sec_tib <- auto_child_tib %>%
  group_by(ID, Age, Interaction.partner, sec_int) %>%
  summarize(
    ac12_mean_prob_by_sec = mean(Occ_au_12),
    ac12_binary_once_by_sec = if_else(mean(Occ_au_12) < 0.5000, 1, 0),
    ac12_binary_twice_by_sec = if_else(mean(au12_binary) > 0.5000, 1, 0),
    ac12_max_prob_by_sec = max(Occ_au_12),
    ac6_mean_prob_by_sec = mean(Occ_au_6)
  ) %>%
  ungroup()

merged_adult_tib <- auto_adult_by_sec_tib %>%
  inner_join(
    manual_tib,
    by=join_by(
      ID==ID, Age==Age, Interaction.partner==Interaction.partner, sec_int==start.sec
    )
  ) %>%
  mutate(adult_smile_factor=factor(Adult.Smile), ac12_binary_once_by_sec_factor=factor(ac12_binary_once_by_sec), ac12_binary_twice_by_sec_factor=factor(ac12_binary_twice_by_sec))
merged_child_tib <- auto_child_by_sec_tib %>%
  inner_join(
    manual_tib,
    by=join_by(
      ID==ID, Age==Age, Interaction.partner==Interaction.partner, sec_int==start.sec
    )
  ) %>%
  mutate(child_smile_factor=factor(Child.Smile), ac12_binary_once_by_sec_factor=factor(ac12_binary_once_by_sec), ac12_binary_twice_by_sec_factor=factor(ac12_binary_twice_by_sec))

merged_adult_tib <- merged_adult_tib %>%
  mutate(
    IDf = factor(ID),
    ac12_bounded = (ac12_mean_prob_by_sec - 0.5)*(1-2e-6) + 0.5,
    ac12_bounded_logit = log(ac12_bounded/(1-ac12_bounded))
  )
merged_child_tib <- merged_child_tib %>%
  mutate(
    IDf = factor(ID),
    ac12_bounded = (ac12_mean_prob_by_sec - 0.5)*(1-2e-6) + 0.5,
    ac12_bounded_logit = log(ac12_bounded/(1-ac12_bounded))
  )

auc_f1(
  Adult.Smile ~ ac12_mean_prob_by_sec + ac6_mean_prob_by_sec + ac12_mean_intens_by_sec + ac6_mean_intens_by_sec,
  data=merged_adult_tib
)

auc_f1(
  Child.Smile ~ ac12_mean_prob_by_sec + ac6_mean_prob_by_sec,
  data=merged_child_tib
)


