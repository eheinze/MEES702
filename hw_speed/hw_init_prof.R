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
