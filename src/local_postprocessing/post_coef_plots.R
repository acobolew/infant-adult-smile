library(tidyverse)
library(data.table)
library(ggstats)
library(broom)
library(ggh4x)
library(fastDummies)
library(gratia)

source(here::here('src/local_postprocessing/make.model.avg.baseline.time0.pred.mat.R'))
source(here::here('src/local_postprocessing/make.model.avg.pred.mat.R'))

if (!dir.exists(here::here('local_postprocessing_output'))) dir.create(here::here('local_postprocessing_output'))

# Figure 2. Model-averaged values of exp(coefficient) for baseline hazard rates and main effect hazard ratios, for each of the 8 single transitions
fixed_coefs.tib <-
  bind_rows(
    make.model.avg.baseline.time0.pred.mat(evaluated.time_bam_coord[1:19], 8, model_weights),
    (summary(model.avg(model.sel(evaluated.time_bam_coord[1:19])))$coefmat.subset %>%
       as.data.frame() %>% rownames_to_column()) %>% as_tibble() %>%
    filter(
      str_detect(rowname, '^as.numeric\\(.*\\):fromstate.ac_[0-1][0-1]\\.flip[0-1]\\.num$'),
      str_count(rowname, ':') <= 1
    )
  ) %>%
  mutate(states=gsub('^.*:', '', rowname)) %>%
  mutate(fromcode=str_extract(states, '[0-1][0-1]')) %>%
  mutate(
    fromcode.a=str_extract(fromcode, '^.'),
    fromcode.c=str_extract(fromcode, '.$')
  ) %>%
  mutate(flipcode=str_extract(states, 'p[0-1]') %>% str_extract('[0-1]')) %>%
  mutate(
    tocode.a=as.character(bitwXor(as.numeric(fromcode.a), 1-as.numeric(flipcode))),
    tocode.c=as.character(bitwXor(as.numeric(fromcode.c), as.numeric(flipcode)))
  ) %>%
  mutate(
    fromcode.ac.tocode.ac=paste0(fromcode.a, fromcode.c, '.', tocode.a, tocode.c)
  ) %>%
  mutate(
    fromimg.a=glue::glue("<img src='{if_else(fromcode.a=='0', adult_smile_off_path, adult_smile_on_path)}' alt='adult smile off' width='20' />"),
    toimg.a=glue::glue("<img src='{if_else(tocode.a=='0', adult_smile_off_path, adult_smile_on_path)}' alt='adult smile off' width='20' />"),
    fromimg.c=glue::glue("<img src='{if_else(fromcode.c=='0', child_smile_off_path, child_smile_on_path)}' alt='child smile off' width='20' />"),
    toimg.c=glue::glue("<img src='{if_else(tocode.c=='0', child_smile_off_path, child_smile_on_path)}' alt='child smile off' width='20' />")
  ) %>%
  mutate(
    fromimg.ac=paste0('from:<br>', fromimg.a, fromimg.c),
    toimg.ac=paste0(toimg.a, toimg.c),
    fromimg.ac.toimg.ac=paste0(fromimg.ac, '→', toimg.ac)
  ) %>%
  mutate(
    newfaceimg=if_else(flipcode=='0', toimg.a, toimg.c)
  ) %>%
  mutate(
    bw_session_predictor=case_when(
      str_detect(rowname, 'father') ~ 'Interaction partner',
      str_detect(rowname, 'stranger') ~ 'Interaction partner',
      str_detect(rowname, '8-month-old') ~ 'Age group',
      str_detect(rowname, 'boy') ~ 'Child gender',
      .default='Baseline'
    ) %>%
      fct_relevel('Baseline', 'Age group', 'Interaction partner', 'Child gender')
  ) %>%
  mutate(
    bw_session_level=case_when(
      str_detect(rowname, 'father') ~ 'Interaction Partner:\nfather vs mother',
      str_detect(rowname, 'stranger') ~ 'Interaction Partner:\nstranger vs mother',
      str_detect(rowname, '8-month-old') ~ "Infant's Age:\n8 vs 4 months",
      str_detect(rowname, 'boy') ~ "Infant's Gender:\nboy vs girl",
      .default='Baseline: 4-month-old girl\ninteracting with mother at time 0'
    ) %>%
     fct_relevel(
       'Baseline: 4-month-old girl\ninteracting with mother at time 0', "Infant's Age:\n8 vs 4 months", 'Interaction Partner:\nfather vs mother', 'Interaction Partner:\nstranger vs mother', "Infant's Gender:\nboy vs girl"
      )
  )


label_newface <- function(...) {
  function(codeac.codeac) {
    if_else(
      substring(codeac.codeac, 1, 1) != substring(codeac.codeac, 4, 4),
      if_else(
        substring(codeac.codeac, 4, 4)=='1',
        paste0("<img src='", adult_smile_on_path, "' alt='adult smile on' width='30'/>"),
        paste0("<img src='", adult_smile_off_path, "' alt='adult smile off' width='30'/>")
      ),
      if_else(
        substring(codeac.codeac, 5, 5)=='1',
        paste0("<img src='", child_smile_on_path, "' alt='child smile on' width='30'/>"),
        paste0("<img src='", child_smile_off_path, "' alt='child smile off' width='30'/>")
      )
    )
  }
}


coefs_toplot_tib <- fixed_coefs.tib %>%
  select(rowname:`Pr(>|z|)`, fromcode, tocode.a, tocode.c, bw_session_predictor, bw_session_level) %>%
  mutate(fromstate.ac=fromcode, tostate.ac=paste0(tocode.a, tocode.c)) %>%
  left_join(
    toplot.dt[cumdur.by.enum.ac==min(cumdur.by.enum.ac) & Age.group=='4-month-old' & Interaction.partner=='mother'][
      !duplicated(paste(fromstate.ac, tostate.ac))][
        , .(fromstate.ac, tostate.ac, from, to)
      ],
    by=c('fromstate.ac', 'tostate.ac')
  )

ggplot(
  coefs_toplot_tib,
  aes(y=exp(Estimate), ymin=exp(Estimate-qnorm(.975)*`Std. Error`), ymax=exp(Estimate+qnorm(.975)*`Std. Error`), x=bw_session_level, color=bw_session_level, shape=bw_session_level)
) +
  geom_segment(y=1, yend=1, x=1.5, xend=Inf, color='black', show.legend=FALSE, linetype='dashed') +
  geom_linerange(position=position_dodge(width=.5), linewidth=1, show.legend=FALSE) +
  geom_point(position=position_dodge(width=.5), size=3) +
  facet_grid2(
    fromstate.ac~tostate.ac,
    labeller=labeller(
      fromstate.ac=as_labeller(function(v) dyad_state_illustrator('from', v)),
      tostate.ac=as_labeller(function(v) dyad_state_illustrator('to', v)),
      render_empty=FALSE
    ),
    switch='y'
  ) +
  coord_transform(y=scales::transform_log10()) +
  scale_y_continuous(
    position='right',
    breaks=c(4, 2, 1, 1/2, 1/4, 1/8, 1/16, 1/32, 1/64, 1/128),
    labels=scales::label_number(drop0trailing=TRUE, accuracy=1e-10),
    minor_breaks=NULL
  ) +
  ylab('exp(Coefficient)') +
  ggtext::geom_richtext(
    data = as.data.table(coefs_toplot_tib)[from != to & as.numeric(from)-2.5 != 2.5-as.numeric(to)][!duplicated(paste0(from,to))],
    aes(label=ifelse(
      substr(fromstate.ac, 1, 1) != substr(tostate.ac, 1, 1),
      gsub('<br>(.*)/><.*$', '\\1/>', as.character(to)),
      gsub('^.*/><', '<', as.character(to))
    ) %>% gsub('20', '30', .)
    ),
    x=3,
    y=sqrt(.0625*.03125),
    color='black',
    hjust=0.5,
    vjust=.5,
    fill=NA,
    label.color=NA,
    show.legend=FALSE
  ) +
  theme(
    strip.text.y.left=element_markdown(angle=0),
    strip.text=ggtext::element_markdown(),
    legend.key.width=unit(2, 'char'),
    panel.spacing=unit(.5, 'lines'),
    legend.position='bottom',
    legend.direction='horizontal',
    legend.title=element_blank(),
    axis.title.x=element_blank(),
    axis.text.x=element_blank(),
    axis.ticks.x=element_blank()
  ) 
ggsave(here::here('local_postprocessing_output/model-averaged coef matrix plot vert.png'), width=9, height=9, create.dir=TRUE)
ggsave(here::here('local_postprocessing_output/fig-2-model-averaged coef matrix plot vert.png'), dpi=1200, width=9, height=9, create.dir=TRUE)

