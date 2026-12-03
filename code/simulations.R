# MC means ----
# One simulated sample, using known population parameters
one_mean <- function(n = 30) {
  mean(rnorm(n, mean = 78, sd = 14))
}

# Each run of one_mean produces a slightly different result
one_mean()
one_mean()
one_mean()

# Set a seed once and use replicate() to generate 1,000 sample means
# MC = 1000
set.seed(702)
means <- replicate(1000, one_mean())
head(means)
length(means)

mean(means)
sd(means) # = se

# se = sd(x) / sqrt(n)
14 / sqrt(30)

bad_means <- replicate(10, {
  set.seed(702)
  one_mean()
})

mean(bad_means)
sd(bad_means)

# MC t-test ----
one_ttest <- function(x) {
  x = rt(n = 15, df = 5)
  t.test(x)$p.value
}

set.seed(702)
t_res <- replicate(1000, {
  one_ttest()
})

mean(t_res < 0.05)

one_ttest <- function(x) {
  x = rt(n = 15, df = 5) + 1 # mean = 1
  t.test(x)$p.value
}

set.seed(702)
t_res <- replicate(1000, {
  one_ttest()
})

mean(t_res < 0.05)