auc_f1 <- function(formula, data, nAGQ=5) {
  if (is.null(lme4::findbars(formula))) {
    fit <- glm(formula, family='binomial', data=data)
  } else {
    fit <- glmer(formula, family='binomial', data=data, nAGQ=nAGQ)
  }
  preds <- predict(fit, type='response')
  roc_obj <- pROC::roc(
    response = data[[as.character(terms(formula)[[2]])]],
    predictor = preds,
    levels=c('0', '1')
  )
  auc_value <- pROC::auc(roc_obj)
  f1 <- tibble(
    sens=roc_obj$sensitivities,
    spec=roc_obj$specificities,
    tp=sens,
    fp=1-spec,
    fn=1-sens,
    precision = tp/(tp+fp),
    recall = tp/(tp+fn),
    f1 = 2 * (precision*recall) / (precision + recall)
  ) %>%
    summarize(f1=max(f1, na.rm=TRUE)) %>%
    pull(f1)
  tibble(
    auc=as.numeric(auc_value),
    f1=f1,
    formula=deparse1(formula),
  )
}