library(rslurm)
library(tidyverse)
library(mgcv)
library(MuMIn)
library(ggplot2)
library(data.table)
library(fastDummies)
library(gratia)

load(here::here('data/cluster_output/submitted.smiles_bam.RData'))
owd <- getwd()
setwd(paste0(owd, '/data/cluster_output'))
evaluated.time_bam_coord <- get_slurm_out( sjob.time_bam_coord, 'raw')
setwd(owd)



