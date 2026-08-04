make.model.avg.pred.mat <- function(modellist, ref_model_num=8, weights, bw.session.predictors.include=list(), bw.session.predictors.exclude=list()) {
  
  t <- do.call(seq, as.list(c(setNames(range(modellist[[ref_model_num]]$smooth[[1]]$xp), c('from', 'to')))))

  mat.dt <- data.table(expand.grid(c(
    list(fromstate.a=0:1, tostate.a=0:1, fromstate.c=0:1, tostate.c=0:1),
    bw.session.predictors.include,
    bw.session.predictors.exclude,
    list(model_num=1:length(modellist))
  )))[
    , lapply(.SD, as.character)
  ][
    , lapply(.SD, as.character)
  ][
    , model_num := as.numeric(model_num)
  ]
  mat.dt[ , fromstate.ac := paste0(fromstate.a, fromstate.c)]
  mat.dt[ , tostate.ac := paste0(tostate.a, tostate.c)]
  mat.dt[ , fromstate.a.tostate.a := paste(fromstate.a, tostate.a, sep='.')]
  mat.dt[ , fromstate.c.tostate.c := paste(fromstate.c, tostate.c, sep='.')]
  mat.dt <- dummy_cols(mat.dt, select_columns = c('fromstate.a.tostate.a', 'fromstate.c.tostate.c'))[,-c('fromstate.a.tostate.a_0.0', 'fromstate.a.tostate.a_1.1', 'fromstate.c.tostate.c_0.0', 'fromstate.c.tostate.c_1.1')]
  mat.dt[, `:=`(dur.sec=1, cumdur.by.enum.ac=0, IDf='11')] # mat.dt[, `:=`(dur.sec=1, IDf='11')]
  mat.dt <- intervalaverage::CJ.dt(mat.dt[ , !'cumdur.by.enum.ac', with=FALSE], data.table(cumdur.by.enum.ac=t))
  mat.dt[, `:=`(cumdur.by.enum.a=0, cumdur.by.enum.c=0)]
  mat.dt[ , `:=`(fromstate.aF=factor(fromstate.a), fromstate.cF=factor(fromstate.c))]
  #
  mat.dt[ ,`:=`(
    fromstate.ac.num=strtoi(fromstate.ac, base=2),
    tostate.ac.num=strtoi(tostate.ac, base=2)
  )]
  mat.dt[ , which.flip.num := bitops::bitXor(fromstate.ac.num, tostate.ac.num)]
  mat.dt[ , which.flip.bin := stringr::str_pad(R.utils::intToBin(which.flip.num), 2, pad='0')]
  mat.dt[ , c('flip0', 'flip1') := tstrsplit(which.flip.bin, '', fixed=TRUE)]
  #
  
  mat.dt[ , flip0.num := as.numeric(flip0)]
  mat.dt[ , flip1.num := as.numeric(flip1)]
  mat.dt <- dummy_cols(mat.dt, select_columns='fromstate.ac')
  mat.dt [ , `:=`(
    fromstate.ac_00.flip0.num = fromstate.ac_00 * flip0.num,
    fromstate.ac_01.flip0.num = fromstate.ac_01 * flip0.num,
    fromstate.ac_10.flip0.num = fromstate.ac_10 * flip0.num,
    fromstate.ac_11.flip0.num = fromstate.ac_11 * flip0.num,
    fromstate.ac_00.flip1.num = fromstate.ac_00 * flip1.num,
    fromstate.ac_01.flip1.num = fromstate.ac_01 * flip1.num,
    fromstate.ac_10.flip1.num = fromstate.ac_10 * flip1.num,
    fromstate.ac_11.flip1.num = fromstate.ac_11 * flip1.num
  )]
  
  # should the order of these next 2 lines be flipped?
  mat.dt[ , fromstate.ac.tostate.ac := interaction(fromstate.ac, tostate.ac)]
  mat.dt <- mat.dt[fromstate.ac != tostate.ac]
  mat.dt[ , fromstate.ac.tostate.ac.dropped := factor(fromstate.ac.tostate.ac)]

  mat.dt[
    , c('link', 'se.fit' ) :=
      predict(modellist[[model_num]], type='link', exclude=c(grep('IDf', smooths(modellist[[model_num]]), value=TRUE), names(bw.session.predictors.exclude)), newdata=.SD, se.fit=TRUE),
      by=model_num
  ]
  
  group_cols <- c('cumdur.by.enum.ac', 'fromstate.a', 'tostate.a', 'fromstate.c', 'tostate.c', names(bw.session.predictors.include), names(bw.session.predictors.exclude))
  mat.dt <- data.table(model_num=1:length(modellist), weights)[mat.dt, on='model_num']
  mat.dt[ , wavg_link := sum(weights*link), by=group_cols ]
  mat.dt[ , wavg_vwithin := sum(weights*se.fit^2), by=group_cols ]
  mat.dt[ , wavg_vbetween := sum( weights * (link-wavg_link)^2 ), by=group_cols ]
  mat.dt[ , total_var := wavg_vwithin + wavg_vbetween ]
  mat.dt[ , pooled.se.fit := sqrt(total_var)]
  
  mat.dt <- unique(mat.dt, by=group_cols)
  
  mat.dt[ , `:=`(
    link = wavg_link,
    se.fit = pooled.se.fit,
    link.lo = wavg_link - pooled.se.fit*qnorm(.975),
    link.hi = wavg_link + pooled.se.fit*qnorm(.975)
  )]
  
  sdcols.suffix <- c('', '.lo', '.hi')

  mat.dt[ , paste0('pred', sdcols.suffix) := lapply(.SD, exp), .SDcols=paste0('link', sdcols.suffix)]
  mat.dt[ , dt := diff(c(0,cumdur.by.enum.ac)), by=c('fromstate.ac', 'tostate.ac', names(bw.session.predictors.include), names(bw.session.predictors.exclude))]
  mat.dt[ , hij.dt := pred*dt, by=c('fromstate.ac', 'tostate.ac', names(bw.session.predictors.include), names(bw.session.predictors.exclude))]
  mat.dt[ , Hij := cumsum(hij.dt), by=c('fromstate.ac', 'tostate.ac', names(bw.session.predictors.include), names(bw.session.predictors.exclude))]
  mat.dt[ , Hi := sum(Hij), by=c('cumdur.by.enum.ac', 'fromstate.ac', names(bw.session.predictors.include), names(bw.session.predictors.exclude))]
  mat.dt[ , Si := exp(-Hi)]
  mat.dt[ , CIFij := cumsum(hij.dt * sqrt(shift(Si, fill=1)*Si)), by=c('fromstate.ac', 'tostate.ac', names(bw.session.predictors.include), names(bw.session.predictors.exclude))]
  mat.dt[]
}