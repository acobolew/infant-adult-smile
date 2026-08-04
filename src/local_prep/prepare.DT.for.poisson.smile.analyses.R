prepare.DT.for.poisson.smile.analyses <- function(DTarg) {
  DT <- copy(DTarg) # no side effects!

  DT[Adult.Smile==0, fromstate.a := '0' ]
  DT[Adult.Smile==1, fromstate.a := '1' ]
  DT[Child.Smile==0, fromstate.c := '0' ]
  DT[Child.Smile==1, fromstate.c := '1' ]

  DT[ , fromstate.ac := paste0(fromstate.a, fromstate.c)]

  DT[ , tostate.ac_00 := '00']
  DT[ , tostate.ac_01 := '01']
  DT[ , tostate.ac_10 := '10']
  DT[ , tostate.ac_11 := '11']

  DT[ , tostate.a_00 := '0']
  DT[ , tostate.a_01 := '0']
  DT[ , tostate.a_10 := '1']
  DT[ , tostate.a_11 := '1']

  DT[ , tostate.c_00 := '0']
  DT[ , tostate.c_01 := '1']
  DT[ , tostate.c_10 := '0']
  DT[ , tostate.c_11 := '1']

  DT[ , c('status.ac_00', 'enum.ac_00', 'cumdur.by.enum.ac_00') := create.Surv2(fromstate.ac, tostate.ac_00, dur.sec), by=.(ID, Age.group, Interaction.partner)]
  DT[ , c('status.ac_01', 'enum.ac_01', 'cumdur.by.enum.ac_01') := create.Surv2(fromstate.ac, tostate.ac_01, dur.sec), by=.(ID, Age.group, Interaction.partner)]
  DT[ , c('status.ac_10', 'enum.ac_10', 'cumdur.by.enum.ac_10') := create.Surv2(fromstate.ac, tostate.ac_10, dur.sec), by=.(ID, Age.group, Interaction.partner)]
  DT[ , c('status.ac_11', 'enum.ac_11', 'cumdur.by.enum.ac_11') := create.Surv2(fromstate.ac, tostate.ac_11, dur.sec), by=.(ID, Age.group, Interaction.partner)]

  DT[ , c('status.a_00', 'enum.a_00', 'cumdur.by.enum.a_00') := create.Surv2(fromstate.a, tostate.a_00, dur.sec), by=.(ID, Age.group, Interaction.partner)]
  DT[ , c('status.a_01', 'enum.a_01', 'cumdur.by.enum.a_01') := create.Surv2(fromstate.a, tostate.a_01, dur.sec), by=.(ID, Age.group, Interaction.partner)]
  DT[ , c('status.a_10', 'enum.a_10', 'cumdur.by.enum.a_10') := create.Surv2(fromstate.a, tostate.a_10, dur.sec), by=.(ID, Age.group, Interaction.partner)]
  DT[ , c('status.a_11', 'enum.a_11', 'cumdur.by.enum.a_11') := create.Surv2(fromstate.a, tostate.a_11, dur.sec), by=.(ID, Age.group, Interaction.partner)]

  DT[ , c('status.c_00', 'enum.c_00', 'cumdur.by.enum.c_00') := create.Surv2(fromstate.c, tostate.c_00, dur.sec), by=.(ID, Age.group, Interaction.partner)]
  DT[ , c('status.c_01', 'enum.c_01', 'cumdur.by.enum.c_01') := create.Surv2(fromstate.c, tostate.c_01, dur.sec), by=.(ID, Age.group, Interaction.partner)]
  DT[ , c('status.c_10', 'enum.c_10', 'cumdur.by.enum.c_10') := create.Surv2(fromstate.c, tostate.c_10, dur.sec), by=.(ID, Age.group, Interaction.partner)]
  DT[ , c('status.c_11', 'enum.c_11', 'cumdur.by.enum.c_11') := create.Surv2(fromstate.c, tostate.c_11, dur.sec), by=.(ID, Age.group, Interaction.partner)]

  stacked.DT <- melt(
    DT,
    measure=patterns(
      tostate.ac='^tostate.ac_', status.ac='^status.ac_', enum.ac='^enum.ac_', cumdur.by.enum.ac='^cumdur.by.enum.ac_',
      tostate.a='^tostate.a_',
      status.a='^status.a_', enum.a='^enum.a_', cumdur.by.enum.a='^cumdur.by.enum.a_',
      tostate.c='^tostate.c_', status.c='^status.c_', enum.c='^enum.c_', cumdur.by.enum.c='^cumdur.by.enum.c_'
    )
  )
  stacked.DT <- stacked.DT[fromstate.ac!=tostate.ac]
  stacked.DT[ , fromstate.a.tostate.a := paste(fromstate.a, tostate.a, sep='.')]
  stacked.DT[ , fromstate.c.tostate.c := paste(fromstate.c, tostate.c, sep='.')]
  stacked.DT[ , fromstate.ac.tostate.ac := interaction(fromstate.ac, tostate.ac, sep='.')]
  stacked.DT <- dummy_cols(stacked.DT, select_columns = c('fromstate.a.tostate.a', 'fromstate.c.tostate.c')) # [,-c('fromstate.a.tostate.a_0.0', 'fromstate.a.tostate.a_1.1', 'fromstate.c.tostate.c_0.0', 'fromstate.c.tostate.c_1.1')] # could clean this line up into something more general

  stacked.DT[ ,`:=`(
    fromstate.ac.num=strtoi(fromstate.ac, base=2),
    tostate.ac.num=strtoi(tostate.ac, base=2)
  )]
  stacked.DT[ , which.flip.num := bitops::bitXor(fromstate.ac.num, tostate.ac.num)]
  stacked.DT[ , which.flip.bin := stringr::str_pad(R.utils::intToBin(which.flip.num), 2, pad='0')]
  stacked.DT[ , c('flip0', 'flip1') := tstrsplit(which.flip.bin, '', fixed=TRUE)]
  stacked.DT[ , c('flip0.num', 'flip1.num') := lapply(.SD, as.numeric), .SDcols=c('flip0', 'flip1')]
  stacked.DT[ , fromstate.ac.flip0.num := interaction(fromstate.ac, flip0.num, sep='.')]
  stacked.DT[ , fromstate.ac.flip1.num := interaction(fromstate.ac, flip1.num, sep='.')]  

  stacked.DT[ , IDf := factor(ID)]
  stacked.DT[]
  
}