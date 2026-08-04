make.model.avg.baseline.time0.with_vcov <- function(modellist, ref_model_num=8, weights) {
  
  t <- 0
  
  mat.dt <- data.table(
    expand.grid(
      fromstate.a=0:1, tostate.a=0:1, fromstate.c=0:1, tostate.c=0:1, model_num=1:length(modellist)
    ),
    Age.group='4-month-old',
    Interaction.partner='mother',
    Child.gender='girl'
  )[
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
  
  mat.dt <- mat.dt[ which.flip.bin %in% c('10', '01')]
  
  mat.dt[ , rowname := paste0(
    'fromstate.ac_', fromstate.a, fromstate.c,
    '.flip', flip1, '.num'
  )]
  
  # 1. Get predictions (links) for all models
  mat.dt[
    , c("link", "se.fit") := 
      predict(modellist[[model_num]], type='link', 
              exclude=c(grep('IDf', smooths(modellist[[model_num]]), value=TRUE)), 
              newdata=.SD, se.fit=TRUE),
    by=model_num
  ]
  
  mat.dt <- data.table(model_num=1:length(modellist), weights)[mat.dt, on='model_num']
  
  # 2. Calculate Weighted Average Estimates (The Beta-bar vector)
  # We identify our 8 target parameters by rowname
  mat.dt[ , wavg_link := sum(weights * link), by=rowname ]
  
  # Create the Beta-bar vector (length 8)
  unique_rows <- mat.dt[!duplicated(rowname)]
  target_names <- unique_rows$rowname
  beta_bar <- setNames(unique_rows$wavg_link, target_names)
  
  # 3. Calculate the Unconditional Covariance Matrix
  # Initialize an 8x8 matrix
  K <- length(target_names)
  total_vcov <- matrix(0, K, K, dimnames = list(target_names, target_names))
  
  for (i in seq_along(modellist)) {
    w_i <- weights[i]
    mod <- modellist[[i]]
    
    # A. Get the predictions for THIS model as a vector
    # Ensure they are in the same order as our target_names
    beta_i <- mat.dt[model_num == i][match(target_names, rowname), link]
    
    # B. Get the within-model vcov for these 8 parametric terms
    # Note: We must extract the vcov of the PREDICTIONS. 
    # Since these are linear combinations of coefficients, we use the model's vcov.
    # For BAM/GAM, predict(se.fit=T) uses Xp %*% V %*% t(Xp).
    # To get the covariance between predictions, we need the lp matrix (linear predictor matrix)
    Xp <- predict(mod, type='lpmatrix', 
                  exclude=c(grep('IDf', smooths(mod), value=TRUE)), 
                  newdata=unique_rows)
    
    # Filter Xp to only include the columns for the parametric terms if necessary, 
    # but since we are excluding smooths, Xp should be clean.
    V_within_i <- Xp %*% vcov(mod) %*% t(Xp)
    
    # C. Apply the Unconditional Covariance Formula
    # Var_total = sum(wi * Vi) + sum(wi * (beta_i - beta_bar)(beta_i - beta_bar)')
    diff <- beta_i - beta_bar
    total_vcov <- total_vcov + w_i * (V_within_i + (diff %*% t(diff)))
  }
  
  # 4. Final Output: Return the Table and the Matrix as a list
  res_table <- unique_rows[
    , .(
      rowname = paste0('Time 0 Baseline:', rowname),
      Estimate = wavg_link,
      `Std. Error` = sqrt(diag(total_vcov)), # Diagonals are the pooled SEs
      `Adjusted SE` = sqrt(diag(total_vcov))
    )]
  
  return(list(
    summary = as_tibble(res_table),
    vcov = total_vcov
  ))
}
