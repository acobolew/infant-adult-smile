library(tidyverse)
library(mgcv)
library(MuMIn)
library(gratia)

model_weights <- (\(x) {x-min(x)}) ( sapply(evaluated.time_bam_coord, AICc) ) %>%
  (\(.) exp(-0.5 * .)) %>%
  (\(.) ./sum(.))

(\(x) {x-min(x)}) ( sapply(evaluated.time_bam_coord, AICc) ) # 8, 9 (deltaAICc=2.94), 15 (deltaAICc=7.03), 10 (deltaAICc=8.91)
# model 4: Interaction.partner + Age.group
# model 8: Interaction.partner + Age.group + Child.gender
# model 9: Interaction.partner*Age.group
# model 15: Interaction.partner + Age.group*Child.gender
# model 10: Interaction.partner*Age.group + Child.gender

sw(model.sel(evaluated.time_bam_coord)) %>% View
# Interaction.partner 0.9999951
# Age.group 0.9998514
# Child.gender 0.06122415
# Age.group:Interaction.partner 0.0108552
# Age.group:Child.gender 0.002159645
# Child.gender:Interaction.partner 7.049772e-06

col.names <- model.sel(evaluated.time_bam_coord) %>% names()
col.names.interactions <- grep(":as.numeric", col.names, value=TRUE)

# method #1 for calculating weight of any interaction vs no interaction
weight.of.any.interaction <- as_tibble(model.sel(evaluated.time_bam_coord)) %>%
  filter(if_any(all_of(col.names.interactions), ~!is.na(.))) %>%
  summarize(sum_of_weights=sum(weight)) %>%
  pull(sum_of_weights)
weight.of.any.interaction
weight.of.no.interaction <- 1 - weight.of.any.interaction

# method #2 for calculating weight of any interaction vs no interaction
weight.of.no.interaction.method2 <- (\(x) {x-min(x)}) ( sapply(evaluated.time_bam_coord, AICc) ) %>%
  (\(.) exp(-0.5 * .)) %>%
  (\(.) ./sum(.)) %>%
  `[`(1:8) %>%
  sum()
weight.of.any.interaction.method2 <- 1 - weight.of.no.interaction.method2

(\(x) {x-min(x)}) ( sapply(evaluated.time_bam_coord, AICc) ) %>%
  (\(.) exp(-0.5 * .)) %>%
  (\(.) ./sum(.)) %>%
  `[`(1:8) %>%
  sum() # weight of no-interactions = 0.9870046
(\(x) {x-min(x)}) ( sapply(evaluated.time_bam_coord, AICc) ) %>%
  (\(.) exp(-0.5 * .)) %>%
  (\(.) ./sum(.)) %>%
  `[`(c(2,4,6,8,9:13,15:19)) %>%
  sum() # weight of Interaction.partner =  0.9999951
(\(x) {x-min(x)}) ( sapply(evaluated.time_bam_coord, AICc) ) %>%
  (\(.) exp(-0.5 * .)) %>%
  (\(.) ./sum(.)) %>%
  `[`(c(3,4,7,8, 9,10,12:19)) %>%
  sum() # weight of Age.group = 0.9998514
(\(x) {x-min(x)}) ( sapply(evaluated.time_bam_coord, AICc) ) %>%
  (\(.) exp(-0.5 * .)) %>%
  (\(.) ./sum(.)) %>%
  `[`(c(5,6,7,8,10,11, 12:19)) %>%
  sum() # weight of Child.gender = 0.06122416

