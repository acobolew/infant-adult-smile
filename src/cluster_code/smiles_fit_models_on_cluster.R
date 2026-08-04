library(data.table)
library(rslurm)
library(MuMIn)
library(mgcv)
library(purrr)
library(magrittr)
library(fastDummies)

print(paste('done loading libraries', Sys.time()))

smiles.stacked.noNA.DT <- readRDS('smiles.stacked.DT.rds')[!is.na(status.ac)]
smiles.stacked.noNA.DT <- dummy_cols(smiles.stacked.noNA.DT, select_columns=c('fromstate.ac'))
smiles.stacked.noNA.DT[ ,`:=`(

  fromstate.ac_00.flip0.num = fromstate.ac_00 * flip0.num,
  fromstate.ac_01.flip0.num = fromstate.ac_01 * flip0.num,
  fromstate.ac_10.flip0.num = fromstate.ac_10 * flip0.num,
  fromstate.ac_11.flip0.num = fromstate.ac_11 * flip0.num,
  fromstate.ac_00.flip1.num = fromstate.ac_00 * flip1.num,
  fromstate.ac_01.flip1.num = fromstate.ac_01 * flip1.num,
  fromstate.ac_10.flip1.num = fromstate.ac_10 * flip1.num,
  fromstate.ac_11.flip1.num = fromstate.ac_11 * flip1.num,

  fromstate.ac.tostate.ac.dropped = factor(fromstate.ac.tostate.ac)

)]

bw.session.tail <- c(
  "",
  lapply(
    paste0(
      ":(",
      c(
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
      ")"
    ),
    \(.) gsub("X", "(as.numeric(Interaction.partner=='father') + as.numeric(Interaction.partner=='stranger'))", .) %>% gsub("Y", "as.numeric(Age.group=='8-month-old')", .) %>% gsub("Z", "as.numeric(Child.gender=='boy')", .)
  )
)

unevaluated.time_bam_coord <-
  lapply(
    paste0(
      "bam(
      status.ac ~ -1 + offset(log(dur.sec)) +

        s(cumdur.by.enum.ac, bs='cr', by=fromstate.ac_00.flip0.num) +
        s(cumdur.by.enum.ac, bs='cr', by=fromstate.ac_01.flip0.num) +
        s(cumdur.by.enum.ac, bs='cr', by=fromstate.ac_10.flip0.num) +
        s(cumdur.by.enum.ac, bs='cr', by=fromstate.ac_11.flip0.num) +
        s(cumdur.by.enum.ac, bs='cr', by=fromstate.ac_00.flip1.num) +
        s(cumdur.by.enum.ac, bs='cr', by=fromstate.ac_01.flip1.num) +
        s(cumdur.by.enum.ac, bs='cr', by=fromstate.ac_10.flip1.num) +
        s(cumdur.by.enum.ac, bs='cr', by=fromstate.ac_11.flip1.num) +
        
        s(fromstate.ac_00.flip0.num, IDf, bs='re') +
        s(fromstate.ac_01.flip0.num, IDf, bs='re') +
        s(fromstate.ac_10.flip0.num, IDf, bs='re') +
        s(fromstate.ac_11.flip0.num, IDf, bs='re') +
        s(fromstate.ac_00.flip1.num, IDf, bs='re') +
        s(fromstate.ac_01.flip1.num, IDf, bs='re') +
        s(fromstate.ac_10.flip1.num, IDf, bs='re') +
        s(fromstate.ac_11.flip1.num, IDf, bs='re') +
        
        s(fromstate.ac_00.flip0.num, IDf, Age.group, bs='re') +
        s(fromstate.ac_01.flip0.num, IDf, Age.group, bs='re') +
        s(fromstate.ac_10.flip0.num, IDf, Age.group, bs='re') +
        s(fromstate.ac_11.flip0.num, IDf, Age.group, bs='re') +
        s(fromstate.ac_00.flip1.num, IDf, Age.group, bs='re') +
        s(fromstate.ac_01.flip1.num, IDf, Age.group, bs='re') +
        s(fromstate.ac_10.flip1.num, IDf, Age.group, bs='re') +
        s(fromstate.ac_11.flip1.num, IDf, Age.group, bs='re') +

        s(fromstate.ac_00.flip0.num, IDf, Interaction.partner, bs='re') +
        s(fromstate.ac_01.flip0.num, IDf, Interaction.partner,  bs='re') +
        s(fromstate.ac_10.flip0.num, IDf, Interaction.partner,  bs='re') +
        s(fromstate.ac_11.flip0.num, IDf, Interaction.partner,  bs='re') +
        s(fromstate.ac_00.flip1.num, IDf, Interaction.partner,  bs='re') +
        s(fromstate.ac_01.flip1.num, IDf, Interaction.partner,  bs='re') +
        s(fromstate.ac_10.flip1.num, IDf, Interaction.partner,  bs='re') +
        s(fromstate.ac_11.flip1.num, IDf, Interaction.partner,  bs='re') +

        (fromstate.ac_00.flip0.num + fromstate.ac_01.flip0.num + fromstate.ac_10.flip0.num + fromstate.ac_11.flip0.num + fromstate.ac_00.flip1.num + fromstate.ac_01.flip1.num + fromstate.ac_10.flip1.num + fromstate.ac_11.flip1.num) +
        (fromstate.ac_00.flip0.num + fromstate.ac_01.flip0.num + fromstate.ac_10.flip0.num + fromstate.ac_11.flip0.num + fromstate.ac_00.flip1.num + fromstate.ac_01.flip1.num + fromstate.ac_10.flip1.num + fromstate.ac_11.flip1.num)",
      bw.session.tail,
      ",
      nthreads=4, control=mgcv::gam.control(epsilon=1e-4, maxit=100, trace=TRUE), family='poisson', scale=1, method='ML', na.action=na.fail, data=smiles.stacked.noNA.DT
  )"
    ),
    str2lang
  )

sjob.time_bam_coord <- 
  slurm_map(
    unevaluated.time_bam_coord,
    eval,
    jobname='time_bam_coord',
    nodes=19,
    cpus_per_node=1,
    global_objects='smiles.stacked.noNA.DT',
    slurm_options=list('time'='500:00:00', 'partition'='epyc', 'mail-type'='ALL', 'mail-user'='alanc@maine.edu', 'mem-per-cpu'='8G', 'cpus-per-task'=4),
    submit=TRUE
  )

print(paste('submitted slurm jobs', Sys.time()))
cluster.sessionInfo <- sessionInfo()
save.image('submitted.smiles_bam.RData')

