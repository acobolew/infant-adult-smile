library(tidyverse)
library(data.table)
library(openxlsx)
library(fastDummies)

source(here::here('src/local_prep/create.Surv2.R'))
source(here::here('src/local_prep/prepare.DT.for.poisson.smile.analyses.R'))

smile.DT <- data.table(read.xlsx(here::here('data/local_data/smile_4_8_M.F.E_A&I_24.7.25.xlsx'), startRow=2, colNames=TRUE))

# between-child variables
smile.DT[ , Child.gender := factor(`gender.(0=girl)`, levels=0:1, labels=c('girl', 'boy'))]

# within-child variables
smile.DT[ , Interaction.partner := factor(`Adult.type.(0=M;1=F;2=E)`, levels=0:2, labels=c('mother', 'father', 'stranger'))]
smile.DT[ , Age.group := factor(Age, levels=c(4,8), labels=c('4-month-old','8-month-old'))]

smile.DT[ , c('start.sec', 'end.sec') := transpose(strsplit(Intervals, '-')) ]
smile.DT[ , c('start.sec', 'end.sec') := lapply(.SD, \(x) gsub(',', '.', x) %>% as.numeric), .SDcols=c('start.sec', 'end.sec')]
smile.DT[ Duration.Observation < end.sec , end.sec := Duration.Observation ] # truncation of last time sample
smile.DT[ , dur.sec := end.sec - start.sec ]

setorder(smile.DT, Child.gender, Age.group, Interaction.partner, ID)

saveRDS(smile.DT[order(Child.gender, Age.group, Interaction.partner, ID)], 'smile.DT.rds')
smiles.stacked.DT <- prepare.DT.for.poisson.smile.analyses(smile.DT)
saveRDS(smiles.stacked.DT, 'smiles.stacked.DT.rds')

