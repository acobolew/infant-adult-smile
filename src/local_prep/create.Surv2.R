create.Surv2 <- function(fromstate, tostate, dur) { # for recurrent competing states
  x.DT <- data.table(
    dur,
    state.change=as.numeric(fromstate!=shift(fromstate, type='lead')),
    fromstate.tostate.concordance.change=as.numeric((fromstate==tostate)!=shift((fromstate==tostate), type='lead'))
  )
  x.DT[ , enum := cumsum(ifelse(is.na(shift(state.change, type='lag')), 0, shift(state.change, type='lag')))] 
  x.DT[ , cumdur.by.enum := cumsum(dur), by=enum ]
  x.DT[ , .(fromstate.tostate.concordance.change, enum, cumdur.by.enum)]
}
