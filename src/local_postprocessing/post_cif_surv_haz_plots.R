library(tidyverse)
library(data.table)
library(fastDummies)
library(gratia)
library(ggtext)

source(here::here('src/local_postprocessing/make.model.avg.pred.mat.R'))

if (!dir.exists(here::here('local_postprocessing_output'))) dir.create(here::here('local_postprocessing_output'))

adult_smile_off_path <- here::here('img/adult_smile_off.png')
adult_smile_on_path <- here::here('img/adult_smile_on.png')
child_smile_off_path <- here::here('img/child_smile_off.png')
child_smile_on_path <- here::here('img/child_smile_on.png')

zzzpreds.dt <- make.model.avg.pred.mat(
  model=evaluated.time_bam_coord[1:19],
  ref_model_num=8,
  weights=model_weights,
  bw.session.predictors.include=list(
    Age.group=c('4-month-old', '8-month-old'),
    Interaction.partner=c('mother', 'father', 'stranger'),
    Child.gender='girl'
  )
)
zzz_Child.gender_preds.dt <- make.model.avg.pred.mat(
  model=evaluated.time_bam_coord[1:19],
  ref_model_num=8,
  weights=model_weights,
  bw.session.predictors.include=list(
    Age.group=c('4-month-old'),
    Interaction.partner=c('mother'),
    Child.gender=c('girl', 'boy')
  )
)

toplot.dt <- rbindlist(list(
  zzzpreds.dt[ , .(pred, CDF.or.CIF = CIFij, surv.or.CIF = CIFij), by=.(cumdur.by.enum.ac, Age.group, Interaction.partner, fromstate.ac, tostate.ac)],
  zzzpreds.dt[ , .(pred=sum(pred), CDF.or.CIF = 1-Si, surv.or.CIF = Si), by=.(cumdur.by.enum.ac, Age.group, Interaction.partner, fromstate.ac)][ , .(pred, CDF.or.CIF, surv.or.CIF), by=.(cumdur.by.enum.ac, Age.group, Interaction.partner, fromstate.ac, tostate.ac=fromstate.ac)]  
))[ 
  , Interaction.partner := fct_relevel(Interaction.partner, 'mother', 'father', 'stranger')
][
  , from := factor(fromstate.ac, levels=c('00', '01', '10', '11'))
][
  , from := fct_relabel(from, ~gsub('^0', "<br><img src='{adult_smile_off_path}' alt='adult smile off' width='36' />", .x))
][
  , from := fct_relabel(from, ~gsub('^1', "<br><img src='{adult_smile_on_path}' alt='adult smile on' width='36' />", .x))
][
  , from := fct_relabel(from, ~gsub('0$', "<img src='{child_smile_off_path}' alt='child smile off' width='36' />", .x))
][
  , from := fct_relabel(from, ~gsub('1$', "<img src='{child_smile_on_path}' alt='child smile on' width='36' />", .x))
][
  , from := fct_relabel(from, ~sapply(., glue::glue))
][
  , to := factor(tostate.ac, levels=c('00', '01', '10', '11'))
][
  , to := fct_relabel(to, ~gsub('^0', "<br><img src='{adult_smile_off_path}' alt='adult smile off' width='36' />", .x))
][
  , to := fct_relabel(to, ~gsub('^1', "<br><img src='{adult_smile_on_path}' alt='adult smile on' width='36' />", .x))
][
  , to := fct_relabel(to, ~gsub('0$', "<img src='{child_smile_off_path}' alt='child smile off' width='36' />", .x))
][
  , to := fct_relabel(to, ~gsub('1$', "<img src='{child_smile_on_path}' alt='child smile on' width='36' />", .x))
][
  , to := fct_relabel(to, ~sapply(., glue::glue))
][]
toplot_Child.gender.dt <- rbindlist(list(
  zzz_Child.gender_preds.dt[ , .(pred, CDF.or.CIF = CIFij, surv.or.CIF = CIFij), by=.(cumdur.by.enum.ac, Child.gender, fromstate.ac, tostate.ac)],
  zzz_Child.gender_preds.dt[ , .(pred=sum(pred), CDF.or.CIF = 1-Si, surv.or.CIF = Si), by=.(cumdur.by.enum.ac, Child.gender, fromstate.ac)][ , .(pred, CDF.or.CIF, surv.or.CIF), by=.(cumdur.by.enum.ac, Child.gender, fromstate.ac, tostate.ac=fromstate.ac)]  
))[ 
  , Child.gender := fct_relevel(Child.gender, 'girl', 'boy')
][
  , from := factor(fromstate.ac, levels=c('00', '01', '10', '11'))
][
  , from := fct_relabel(from, ~gsub('^0', "<br><img src='{adult_smile_off_path}' alt='adult smile off' width='36' />", .x))
][
  , from := fct_relabel(from, ~gsub('^1', "<br><img src='{adult_smile_on_path}' alt='adult smile on' width='36' />", .x))
][
  , from := fct_relabel(from, ~gsub('0$', "<img src='{child_smile_off_path}' alt='child smile off' width='36' />", .x))
][
  , from := fct_relabel(from, ~gsub('1$', "<img src='{child_smile_on_path}' alt='child smile on' width='36' />", .x))
][
  , from := fct_relabel(from, ~sapply(., glue::glue))
][
  , to := factor(tostate.ac, levels=c('00', '01', '10', '11'))
][
  , to := fct_relabel(to, ~gsub('^0', "<br><img src='{adult_smile_off_path}' alt='adult smile off' width='36' />", .x))
][
  , to := fct_relabel(to, ~gsub('^1', "<br><img src='{adult_smile_on_path}' alt='adult smile on' width='36' />", .x))
][
  , to := fct_relabel(to, ~gsub('0$', "<img src='{child_smile_off_path}' alt='child smile off' width='36' />", .x))
][
  , to := fct_relabel(to, ~gsub('1$', "<img src='{child_smile_on_path}' alt='child smile on' width='36' />", .x))
][
  , to := fct_relabel(to, ~sapply(., glue::glue))
][]

dyad_state_illustrator <- function(variable, value) {
  text_desc <- value %>%
    recode_values(
      '00' ~ 'neither<br>smiling',
      '01' ~ 'just infant<br>smiling',
      '10' ~ 'just adult<br>smiling',
      '11' ~ 'both<br>smiling'
    )
  faces <- value %>%
    str_replace('^0', "<img src='{adult_smile_off_path}' alt='adult smile off' width='36' />") %>%
    str_replace('^1', "<img src='{adult_smile_on_path}' alt='adult smile on' width='36' />") %>%
    str_replace('0$', "<img src='{child_smile_off_path}' alt='child smile off' width='36' />") %>%
    str_replace('1$', "<img src='{child_smile_on_path}' alt='child smile on' width='36' />")
  purrr::map_chr(
    paste0(
      "<span style='font-size: 12pt;'>",
        "{variable}:",
      "</span>",
      "<br><br>",
      "<span style='font-size: 12pt;'>",
        text_desc,
      "</span>",
      "<br><br>",
      faces
    ),
    ~glue::glue(.x)
  )
}

# Figure S1. Absolute hazard durves showing smiling patterns over time by infant age and interaction partner
ggplot(
  toplot.dt,
  aes(cumdur.by.enum.ac, pred, color=Age.group, linetype=Interaction.partner)
) +
  facet_grid(
    fromstate.ac~tostate.ac,
    labeller=labeller(
      fromstate.ac=as_labeller(function(v) dyad_state_illustrator('from', v)),
      tostate.ac=as_labeller(function(v) dyad_state_illustrator('to', v))
    ),
    switch='y'
  ) +
  geom_rect( # outline single-transition facets
    data = toplot.dt[from != to & as.numeric(from)-2.5 != 2.5-as.numeric(to)][!duplicated(paste0(from,to))],
    xmin=-Inf, xmax=Inf, ymin=-Inf, ymax=Inf,
    fill=NA,
    color='black',
    linewidth=2,
    show.legend=FALSE
  ) +
  geom_richtext(
    data = toplot.dt[from != to & as.numeric(from)-2.5 != 2.5-as.numeric(to)][!duplicated(paste0(from,to))][
      , pred := if_else(fromstate.ac=='01' & tostate.ac=='00', .001, 1)
    ][],
    aes(label=ifelse(
      substr(fromstate.ac, 1, 1) != substr(tostate.ac, 1, 1),
      gsub('<br>(.*)/><.*$', '\\1/>', as.character(to)),
      gsub('^.*/><', '<', as.character(to))
    )
    ),
    x=62.5,
    color='black',
    hjust=0.5,
    vjust=.5,
    fill=NA,
    label.color=NA,
    show.legend=FALSE
  ) +
  geom_label(
    data = toplot.dt[from==to & cumdur.by.enum.ac==max(cumdur.by.enum.ac)][!duplicated(paste0(from,to))][],
    x=62.5,
    y=0.001,
    color='black',
    hjust=.5,
    vjust=.5,
    # fontface='italic',
    fill=theme_gray()$panel.background$fill,
    label='no transition yet',
    show.legend=FALSE
  ) +
  geom_label(
    data = toplot.dt[as.numeric(from)-2.5 == 2.5-as.numeric(to) & cumdur.by.enum.ac==min(cumdur.by.enum.ac)][!duplicated(paste0(from,to))],
    x=62.5,
    y=2,
    color='black',
    hjust=0.5,
    vjust=.5,
    fill=theme_gray()$panel.background$fill,
    label='double transition',
    show.legend=FALSE
  ) +
  geom_line(alpha=.6, linewidth=1) +
  coord_transform(
    y=scales::transform_pseudo_log(sigma=.0001)
  ) +
  scale_y_continuous(
    breaks=sort(as.numeric(outer(c(1,3), c(-10,-1,-.1,-.01,-.001,0,.001,.01,.1,1,10)))),
    minor_breaks=as.numeric(outer(c(.1,.2,.3,.4,.5,.6,.7,.8,.9), c(-10,-1,-.1,-.01,-.001,.001,.01,.1,1,10))),
    labels=(\(x)(scales::label_number(accuracy=1e-3)(x) %>% gsub('10$', '1', .) %>% gsub('30$', '3', .) %>% gsub('0*$', '', .) %>% gsub('^0*[.]*0*$', '0', .) %>% gsub('[.]$', '', .))),
    position='right'
  ) +
  ylab('|Hazard Rate| (per sec)') + xlab('Time in State (sec)') +
  scale_linetype_manual(values=c(mother='solid', father='41', stranger='11'), name='Interaction Partner') +
  scale_color_viridis_d(begin=0, end=.8, name="Infant's Age", labels=\(x) gsub('-month-old', ' months', x)) +
  theme(
    strip.text.y.left=element_markdown(angle=0),
    strip.text=element_markdown(),
    legend.key.width=unit(2, 'char'),
    panel.spacing=unit(.5, 'lines'),
    legend.position='bottom',
    legend.direction='vertical'
  )
ggsave(here::here('local_postprocessing_output/model-averaged hazard curves on pseudolog axes.png'), width=9, height=9, create.dir=TRUE)
ggsave(here::here('local_postprocessing_output/fig-s1-model-averaged hazard curves on pseudolog axes.png'), dpi=1200, width=9, height=9, create.dir=TRUE)


# Figure 3. Cumulative incidence curves showing smiling patterns over time by infant age and interaction partgner, for the 8 single-transition cells
ggplot(
  toplot.dt[
    fromstate.ac!=tostate.ac &
      tostate.ac != fromstate.ac %>%
        gsub('0', 'a', .) %>%
        gsub('1', '0', .) %>%
        gsub('a', '1', .)
  ],
  aes(cumdur.by.enum.ac, surv.or.CIF, color=Age.group, linetype=Interaction.partner)
) +
  expand_limits(y=1) +
  ggh4x::facet_grid2(
    fromstate.ac~tostate.ac,
    labeller=labeller(
      fromstate.ac=as_labeller(function(v) dyad_state_illustrator('from', v)),
      tostate.ac=as_labeller(function(v) dyad_state_illustrator('to', v)),
      render_empty=FALSE
    ),
    switch='y'
  ) +
  geom_richtext(
    data = toplot.dt[from != to & as.numeric(from)-2.5 != 2.5-as.numeric(to)][!duplicated(paste0(from,to))],
    aes(label=ifelse(
      substr(fromstate.ac, 1, 1) != substr(tostate.ac, 1, 1),
      gsub('<br>(.*)/><.*$', '\\1/>', as.character(to)),
      gsub('^.*/><', '<', as.character(to))
    ) %>% gsub('20', '30', .)
    ),
    x=(2*2*2*3)^(1/4),
    y=.825,
    color='black',
    hjust=.5,
    vjust=.5,
    fill=NA,
    label.color=NA,
    show.legend=FALSE
  ) +
  coord_transform(x=scales::transform_log10()) +
  scale_x_continuous(
    breaks=c(1,3, 10,30, 100),
    minor_breaks=c(1:9, seq(10, 90, by=10), 100)
  ) +
  geom_line(alpha=.6, linewidth=1) +
  scale_y_continuous(position='right', breaks=seq(0,1,by=.5), minor_breaks=seq(0,1,by=.1)) +
  ylab('Transition Probability') + xlab('Time in State (sec)') +
  scale_linetype_manual(values=c(mother='solid', father='41', stranger='11'), name="Interaction Partner") +
  scale_color_viridis_d(begin=0, end=.8, name="Infant's Age", labels=\(x) gsub('-month-old', ' months', x)) +
  theme(
    strip.text.y.left=element_markdown(angle=0),
    strip.text=element_markdown(),
    legend.key.width=unit(2, 'char'),
    panel.spacing=unit(.5, 'lines'),
    legend.position='bottom',
    legend.direction='vertical'
  )
ggsave(here::here('local_postprocessing_output/cif and surv curves single-transition-panels.png'), width=9, height=9, create.dir=TRUE)
ggsave(here::here('local_postprocessing_output/fig-3-cif and surv curves single-transition-panels.png'), dpi=1200, width=9, height=9, create.dir=TRUE)

# Figure S2. Survival and cumulative incidence curves showing smiling patterns over time by infant age and interaction partner
ggplot(
  toplot.dt,
  aes(cumdur.by.enum.ac, surv.or.CIF, color=Age.group, linetype=Interaction.partner)
) +
  expand_limits(y=1) +
  facet_grid(
    fromstate.ac~tostate.ac,
    labeller=labeller(
      fromstate.ac=as_labeller(function(v) dyad_state_illustrator('from', v)),
      tostate.ac=as_labeller(function(v) dyad_state_illustrator('to', v))
    ),
    switch='y'
  ) +
  geom_rect( # outline single-transition facets
    data = toplot.dt[from != to & as.numeric(from)-2.5 != 2.5-as.numeric(to)][!duplicated(paste0(from,to))],
    xmin=-Inf, xmax=Inf, ymin=-Inf, ymax=Inf,
    fill=NA,
    color='black',
    linewidth=2,
    show.legend=FALSE
  ) +
  geom_richtext(
    data = toplot.dt[from != to & as.numeric(from)-2.5 != 2.5-as.numeric(to)][!duplicated(paste0(from,to))],
    aes(label=ifelse(
      substr(fromstate.ac, 1, 1) != substr(tostate.ac, 1, 1),
      gsub('<br>(.*)/><.*$', '\\1/>', as.character(to)),
      gsub('^.*/><', '<', as.character(to))
    ) %>% gsub('20', '30', .)
    ),
    x=(2*2*2*3)^(1/4),
    y=.825,
    color='black',
    hjust=.5,
    vjust=.5,
    fill=NA,
    label.color=NA,
    show.legend=FALSE
  ) +
  geom_richtext(
    data = toplot.dt[from==to & cumdur.by.enum.ac==max(cumdur.by.enum.ac)][!duplicated(paste0(from,to))],
    y=.825,
    color='black',
    hjust=1,
    vjust=.5,
    fill=theme_gray()$panel.background$fill,
    label='no transition yet',
    show.legend=FALSE
  ) +
  geom_label(
    data = toplot.dt[as.numeric(from)-2.5 == 2.5-as.numeric(to) & cumdur.by.enum.ac==max(cumdur.by.enum.ac)][!duplicated(paste0(from,to))],
    y=.35,
    # x=10,
    # y=.3,
    color='black',
    hjust=1,
    vjust=.5,
    fill=theme_gray()$panel.background$fill,
    label='double transition',
    show.legend=FALSE
  ) +
  coord_transform(x=scales::transform_log10()) +
  scale_x_continuous(
    breaks=c(1,3, 10,30, 100),
    minor_breaks=c(1:9, seq(10, 90, by=10), 100)
  ) +
  geom_line(alpha=.6, linewidth=1) +
  scale_y_continuous(position='right', breaks=seq(0,1,by=.5), minor_breaks=seq(0,1,by=.1)) +
  ylab('Transition Probability') + xlab('Time in State (sec)') +
  scale_linetype_manual(values=c(mother='solid', father='41', stranger='11'), name="Interaction Partner") +
  scale_color_viridis_d(begin=0, end=.8, name="Infant's Age", labels=\(x) gsub('-month-old', ' months', x)) +
  theme(
    strip.text.y.left=element_markdown(angle=0),
    strip.text=element_markdown(),
    legend.key.width=unit(2, 'char'),
    panel.spacing=unit(.5, 'lines'),
    legend.position='bottom',
    legend.direction='vertical'
  )
ggsave(here::here('local_postprocessing_output/model-averaged cif and surv curves all-16-panels.png'), width=9, height=9, create.dir=TRUE)
ggsave(here::here('local_postprocessing_output/fig-s2-model-averaged cif and surv curves all-16-panels.png'), dpi=1200, width=9, height=9, create.dir=TRUE)

# Figure S3. Model-averaged survival and cumulative incidence curves for the main effect of Infant gender.
ggplot(
  toplot_Child.gender.dt,
  aes(cumdur.by.enum.ac, surv.or.CIF, linetype=Child.gender)
) +
  expand_limits(y=1) +
  facet_grid(
    fromstate.ac~tostate.ac,
    labeller=labeller(
      fromstate.ac=as_labeller(function(v) dyad_state_illustrator('from', v)),
      tostate.ac=as_labeller(function(v) dyad_state_illustrator('to', v))
    ),
    switch='y'
  ) +
  geom_rect( # outline single-transition facets
    data = toplot_Child.gender.dt[from != to & as.numeric(from)-2.5 != 2.5-as.numeric(to)][!duplicated(paste0(from,to))],
    xmin=-Inf, xmax=Inf, ymin=-Inf, ymax=Inf,
    fill=NA,
    color='black',
    linewidth=2,
    show.legend=FALSE
  ) +
  geom_richtext(
    data = toplot_Child.gender.dt[from != to & as.numeric(from)-2.5 != 2.5-as.numeric(to)][!duplicated(paste0(from,to))],
    aes(label=ifelse(
      substr(fromstate.ac, 1, 1) != substr(tostate.ac, 1, 1),
      gsub('<br>(.*)/><.*$', '\\1/>', as.character(to)),
      gsub('^.*/><', '<', as.character(to))
    ) %>% gsub('20', '30', .)
    ),
    x=2,
    y=.8,
    color='black',
    hjust=.5,
    vjust=.5,
    fill=NA,
    label.color=NA,
    show.legend=FALSE
  ) +
  geom_richtext(
    data = toplot_Child.gender.dt[from==to & cumdur.by.enum.ac==max(cumdur.by.enum.ac)][!duplicated(paste0(from,to))],
    y=.85,
    color='black',
    hjust=1,
    vjust=.5,
    fill=theme_gray()$panel.background$fill,
    label='no transition yet',
    show.legend=FALSE
  ) +
  geom_label(
    data = toplot_Child.gender.dt[as.numeric(from)-2.5 == 2.5-as.numeric(to) & cumdur.by.enum.ac==max(cumdur.by.enum.ac)][!duplicated(paste0(from,to))],
    y=.35,
    color='black',
    hjust=1,
    vjust=.5,
    fill=theme_gray()$panel.background$fill,
    label='double transition',
    show.legend=FALSE
  ) +
  coord_transform(x=scales::transform_log10()) +
  scale_x_continuous(
    breaks=c(1,3, 10,30, 100),
    minor_breaks=c(1:9, seq(10, 90, by=10), 100)
  ) +
  geom_line(alpha=.6, linewidth=1) +
  scale_y_continuous(position='right', breaks=seq(0,1,by=.5), minor_breaks=seq(0,1,by=.1)) +
  ylab('Transition Probability') + xlab('Time in State (sec)') +
  scale_linetype_discrete(name="Infant's Gender") +
  scale_color_viridis_d(begin=0, end=.8) +
  theme(
    strip.text.y.left=element_markdown(angle=0),
    strip.text=element_markdown(),
    legend.key.width=unit(2, 'char'),
    panel.spacing=unit(.5, 'lines'),
    legend.position='bottom', 
    legend.direction='vertical'
  )
ggsave(here::here('local_postprocessing_output/model-averaged cif and surv curves by Infant gender.png'), width=9, height=9, create.dir=TRUE)
ggsave(here::here('local_postprocessing_output/fig-s3-model-averaged cif and surv curves by Infant gender.png'), dpi=1200, width=9, height=9, create.dir=TRUE)

