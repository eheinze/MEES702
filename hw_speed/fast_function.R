function(object, pred.var,
         Q = c(0.05, 0.5, 0.95), ...) {
  Q <- sort(unique(as.numeric(Q)))
  qq_names <- paste0("q", gsub("\\.", "_", format(Q, trim = TRUE,
                                                  scientific = FALSE)))
  
  predfun <- function(object, newdata) {
    qpred <- predict(object, newdata, type = "quantiles",
                     quantiles = Q)$predictions
    stats::setNames(drop(colMeans(qpred, na.rm = TRUE)), qq_names)
  }
  
  pdpout <- pdp::partial(object, pred.var = pred.var,
                         pred.fun = predfun, ...)
  
  if (!is.null(object$call)) {
    response <- tryCatch(
      all.vars(object$call[[2]])[1L],
      error = function(e) NULL
    )
    if (!is.null(response)) {
      colnames(pdpout)[length(pred.var) + 1L] <- response
    }
  }
  if (length(Q) > 1L) {
    colnames(pdpout)[ncol(pdpout)] <- "Quantile"
  }
  
  pdpout
}