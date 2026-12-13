library(profvis)
library(ranger)
library(rarefun)

# Obtain source code for partial_qrf
partial_qrf <- rarefun::partial_qrf

# Create test heavy dataset for use with partial_qrf
set.seed(123)
qrf_test_data <- within(data.frame(x = runif(1000, -3, 3), z = rnorm(1000)),
                        y <- sin(x) + 0.5 * z + rnorm(1000, sd = 0.5))

# Initial profiling and flame graph
profvis({ partial_qrf(ranger::ranger(y ~ ., data = qrf_test_data, quantreg = TRUE), pred.var = "x") })


partial_qrf_v2 <- function(object, pred.var, Q = c(0.05, 0.5, 0.95), ...) {
  Q <- sort(unique(as.numeric(Q)))
  qq <- paste0("q", gsub("\\.", "_", as.character(Q)))
  
  predfun <- function(object, newdata) {
    qpred <- predict(object, newdata, type = "quantiles",
                     quantiles = Q)$predictions
    setNames(colMeans(qpred, na.rm = FALSE), qq)
  }
  
  pdpout <- pdp::partial(object, pred.var = pred.var,
                         pred.fun = predfun, ...)
  
  if ("call" %in% names(object)) {
    response <- as.character(object$call)
    if (length(response) >= 2L) {
      colnames(pdpout)[length(pred.var) + 1L] <-
        strsplit(response[[2L]], "\\s+")[[1L]][[1L]]
    }
  }
  if (length(Q) > 1L) {
    colnames(pdpout)[ncol(pdpout)] <- "Quantile"
  }
  
  pdpout
}

partial_qrf_final <- function(object, pred.var,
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