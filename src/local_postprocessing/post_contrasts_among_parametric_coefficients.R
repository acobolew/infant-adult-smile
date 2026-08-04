
# make table of pairwise comparisons among the 8 model-averaged time0 ...
# ... baselines and among the 8 parametric coefficients for each of the ...
# ... 4 predictor contrasts

library(gt)

source(here::here('src/local_postprocessing/make.model.avg.baseline.time0.with_vcov.R'))

# helper function
rowname2fromto <- \(rowname) {
  tibble(rowname) %>%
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
    pull(fromcode.ac.tocode.ac)
}

# construct model-averaged mean vector and vcv matrix for time-0 baseline hazards
b_and_vcov_baseline <- make.model.avg.baseline.time0.with_vcov(
  evaluated.time_bam_coord,
  weights=model_weights
)
b_baseline <- b_and_vcov_baseline$summary %>%
  mutate(
    bw_session_predictor_level = rowname %>% str_replace(':.*$', ''),
    .before=1
  ) %>%
  mutate(
    fromto=rowname2fromto(rowname),
    .before=2
  ) %>%
  arrange(fromto)
vcov_baseline <- b_and_vcov_baseline$vcov
rownames(vcov_baseline) <- rownames(vcov_baseline) %>% rowname2fromto()
colnames(vcov_baseline) <- colnames(vcov_baseline) %>% rowname2fromto()
vcov_baseline <- vcov_baseline[ order(rownames(vcov_baseline)), order(colnames(vcov_baseline))]

# for each between-session predictor level, use function to construct ...
# ... model-averaged mean vector and vcv matrix
# Start by just making mean vector and vcv for all the parametric coefs
# (first 40 terms of biggest of the 19 models are all the paramettric terms)
target_terms <- row.names(vcov(evaluated.time_bam_coord[[19]])) %>%
  enframe(name=NULL, value='rowname') %>%
  filter(
    str_detect(rowname, '^fromstate.ac_[0-1][0-1]\\.flip[0-1]\\.num$|^fromstate.ac_[0-1][0-1]\\.flip[0-1]\\.num:as.numeric\\(.*\\)$'),
    str_count(rowname, ':') <= 1
  ) %>%
  pull(rowname)
K <- length(target_terms)
beta_bar <- coef(
  model.avg(model.sel(evaluated.time_bam_coord)),
  full = TRUE
) %>%
  enframe(name='rowname', value='beta_bar') %>%
  filter(
    str_detect(rowname, '^fromstate.ac_[0-1][0-1]\\.flip[0-1]\\.num$|^as.numeric\\(.*\\):fromstate.ac_[0-1][0-1]\\.flip[0-1]\\.num$'),
    str_count(rowname, ':') <= 1
  ) %>%
  deframe() # but move fromstate... from end to beginning of each non-baseline name
names(beta_bar) <- names(beta_bar) %>%
  str_replace(
    '(.*):(fromstate\\.ac_[0-1][0-1]\\.flip[0-1]\\.num)$',
    '\\2:\\1'
  )
uncond_vcov <- matrix(0, K, K, dimnames = list(target_terms, target_terms))
for (i in seq_along(evaluated.time_bam_coord)) {
  mod <- evaluated.time_bam_coord[[i]]
  
  # get coefs for this model, padding missing target terms with 0
  beta_i_full <- setNames(numeric(K), target_terms)
  mod_coefs <- coef(mod)
  present <- intersect(target_terms, names(mod_coefs))
  beta_i_full[present] <- mod_coefs[present]
  
  # get sampling vcov for this model, padding missing cells with 0
  v_i_full <- matrix(0, K, K, dimnames=list(target_terms, target_terms))
  if (length(present) > 0)
    v_i_full[present, present] <- as.matrix(vcov(mod))[present, present]
  
  # The term inside the sum: Cov_i + (beta_ji - beta_bar_j)(beta_ki - beta_bar_k)'
  delta_b <- beta_i_full - beta_bar
  uncond_vcov <- uncond_vcov + model_weights[i] * (v_i_full + (delta_b %*% t(delta_b)))
}

extract_b <- \(level, b) {
  b[names(b) %>% str_detect(level)] %>%
    tibble(rowname=names(.), b=.) %>%
    mutate(
      rowname = rowname %>% str_replace(':as.numeric(.*)', ''),
    ) %>%
    mutate(
      fromto = rowname2fromto(rowname),
      .before=1
    ) %>%
    arrange(fromto)
}
extract_vcov <- \(level, vcov) {
  vcov <- vcov[
    rownames(vcov) %>% str_detect(level),
    colnames(vcov) %>% str_detect(level)
  ]
  rownames(vcov) <- rownames(vcov) %>% str_replace(':as.numeric(.*)', '')
  colnames(vcov) <- colnames(vcov) %>% str_replace(':as.numeric(.*)', '')
  rownames(vcov) <- rownames(vcov) %>% rowname2fromto()
  colnames(vcov) <- colnames(vcov) %>% rowname2fromto()
  vcov[ order(rownames(vcov)), order(colnames(vcov))] 
}

# contrast:
L <- DescTools::Contrasts(b_baseline$fromto) %>% as.matrix

contrasts_among_parametric_coefs_tib <- 
local({
  contrast_est <- b_baseline$Estimate %*% L
  contrast_se <- sqrt(diag(t(L) %*% vcov_baseline %*% L))
  tibble(
    group=paste0('Baseline (4-month-old girl interacting w mother)'),
    contrast_label=colnames(L),
    contrast_est = as.numeric(contrast_est),
    contrast_se = as.numeric(contrast_se),
    z = contrast_est / contrast_se,
    p = 2 * (1-pnorm(abs(z))),
    HR_or_RHR = exp(contrast_est),
    HR_or_RHR_lo = exp(contrast_est - qnorm(.975)*contrast_se),
    HR_or_RHR_hi = exp(contrast_est + qnorm(.975)*contrast_se),
    one_over_HR_or_RHR = exp(-contrast_est),
    one_over_HR_or_RHR_lo = exp(-contrast_est - qnorm(.975)*contrast_se),
    one_over_HR_or_RHR_hi = exp(-contrast_est + qnorm(.975)*contrast_se)
  )
}) %>%
  bind_rows(
    tibble(
      level = c('8-month-old', 'father', 'stranger', 'boy'),
      ref_level = c('4-month-old', 'mother', 'mother', 'girl')
    ) %>%
      pmap(\(level, ref_level) {
        b <- extract_b(level, beta_bar)$b
        vcov <- extract_vcov(level, uncond_vcov)
        contrast_est <- b %*% L
        contrast_se <-sqrt(diag(t(L) %*% vcov %*% L))
        tibble(
          group=paste0(level, ' vs ', ref_level),
          contrast_label=colnames(L),
          contrast_est = as.numeric(contrast_est),
          contrast_se = as.numeric(contrast_se),
          z = contrast_est / contrast_se,
          p = 2 * (1-pnorm(abs(z))),
          HR_or_RHR = exp(contrast_est),
          HR_or_RHR_lo = exp(contrast_est - qnorm(.975)*contrast_se),
          HR_or_RHR_hi = exp(contrast_est + qnorm(.975)*contrast_se),
          one_over_HR_or_RHR = exp(-contrast_est),
          one_over_HR_or_RHR_lo = exp(-contrast_est - qnorm(.975)*contrast_se),
          one_over_HR_or_RHR_hi = exp(-contrast_est + qnorm(.975)*contrast_se)
        )
      }) %>%
      list_rbind()
  )

contrasts_among_parametric_coefs_tib %>%
  gt(groupname_col='group') %>%
  fmt_number(
    columns = where(is.numeric),
    decimals = 2
  ) %>%
  cols_label(
    contrast_label = md('Contrast<br>Label'),
    contrast_est = md('Contrast<br>Estimate'),
    contrast_se = md('Contrast<br>SE'),
    HR_or_RHR = md('exp of<br>Contrast Est<br>(HR or RHR)'),
    # FIX 1: Use true Unicode subscript characters (ₗₒ and ₕᵢ) instead of HTML tags
    HR_or_RHR_lo = md('CIₗₒ<br>of<br>HR or RHR'),
    HR_or_RHR_hi = md('CIₕᵢ<br>of<br>HR or RHR'),
    one_over_HR_or_RHR = md('reciprocal<br>exp of<br>Contrast Est<br>(HR or RHR)'),
    one_over_HR_or_RHR_lo = md('CIₗₒ<br>of<br>reciprocal<br>HR or RHR'),
    one_over_HR_or_RHR_hi = md('CIₕᵢ<br>of<br>reciprocal<br>HR or RHR'),
  ) %>%
  tab_style(
    style = cell_text(v_align = "bottom"),
    locations = cells_column_labels()
  ) %>%
  gtsave(filename=here::here('local_postprocessing_output/contrasts_among_parametric_coefs.docx'))

write_xlsx(
  contrasts_among_parametric_coefs_tib,
  here::here('local_postprocessing_output/contrasts_among_parametric_coefs_tib.xlsx')
)







