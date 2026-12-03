# This is a sample dataset
set.seed(100)
oysters <- rnorm(100, mean = 78, sd = 14)

# Detect logical CPU cores on the machine
parallel::detectCores()
parallelly::availableCores()

# Set the number of workers
workers <- 2L

boot_mean_psock <- function(x, n_boot = 1000, workers = 2L, seed = 702) {
  cl <- parallel::makeCluster(workers, type = "PSOCK")
  on.exit(parallel::stopCluster(cl), add = TRUE)
  parallel::clusterExport(cl, "x", envir = environment())
  parallel::clusterSetRNGStream(cl, iseed = seed)
  
  results <- parallel::parLapply(cl, seq_len(n_boot), function(i) {
    n <- length(x)
    # Draw indices and calculate one bootstrap mean, as in Exercise 2.
    indices <- sample.int(n, size = n, replace = TRUE)
    mean(x[indices])
  })
  
  # parLapply() returns a list; turn it into a numeric vector
  unlist(results, use.names = FALSE)
}

# 2
boot_mean1 = boot_mean_psock(oysters, workers = workers)
boot_mean2 = boot_mean_psock(oysters, workers = workers)

alpha = 0.05
quantile(boot_mean1, probs = c(alpha / 2, 1 - alpha / 2))

quantile(bootmeans, probs = c(alpha/ 2, 1 - alpha / 2))

# 3
system.time({
  bootmeans = boot_mean_loop(oysters, n_boot = 10000)
})

system.time({
  boot_mean1 = boot_mean_psock(oysters, workers = workers, n_boot = 10000)
})
# 4
boot_means_3 <- boot_mean_psock(oysters, workers = 4)
identical(boot_means_3, boot_mean2)
