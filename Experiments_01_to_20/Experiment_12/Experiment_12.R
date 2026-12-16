suppressPackageStartupMessages({
  library(MASS)
  library(fitdistrplus)
  library(boot)
})

cat("EXPERIMENT 12 - Maximum Likelihood and Statistical Tests\n")

# Step 1: Poisson distribution

x <- as.vector(discoveries)

lambda <- mean(x)

print(length(x))
print(lambda)
print(var(x))

k <- 0:max(x)

obs <- table(factor(x, levels = k))

expd <- length(x) * dpois(k, lambda)

oe <- round(
  rbind(
    observed = as.vector(obs),
    expected = expd
  ),
  1
)

print(oe)

cat(
  "P(more than 6 discoveries):",
  ppois(6, lambda, lower.tail = FALSE),
  "\n"
)

cat(
  "P(no discovery):",
  dpois(0, lambda),
  "\n"
)

cat(
  "90% years have at most:",
  qpois(0.9, lambda),
  "discoveries\n"
)

set.seed(12)

sim <- rpois(1000, lambda)

print(mean(sim))
print(var(sim))

bins <- c(0, 1, 2, 3, 4, 5, Inf)

obs_b <- table(
  cut(x, bins - 0.5, right = FALSE)
)

p_b <- diff(
  ppois(c(-1, 0, 1, 2, 3, 4), lambda)
)

p_b <- c(p_b, 1 - sum(p_b))

chi <- sum(
  (as.vector(obs_b) - length(x) * p_b)^2 /
    (length(x) * p_b)
)

dfree <- length(p_b) - 1 - 1

print(
  pchisq(
    chi,
    dfree,
    lower.tail = FALSE
  )
)

barplot(
  rbind(as.vector(obs), expd),
  beside = TRUE,
  names.arg = k,
  col = c("steelblue", "grey80"),
  legend.text = c("observed", "Poisson expected"),
  args.legend = list(bty = "n"),
  xlab = "Discoveries in a year",
  ylab = "Years",
  main = "Discoveries vs Poisson Model"
)

# Step 2: Gamma distribution using optim()

data(groundbeef, package = "fitdistrplus")

s <- groundbeef$serving

print(summary(s))

negll <- function(par) {
  -sum(
    dgamma(
      s,
      shape = par[1],
      rate = par[2],
      log = TRUE
    )
  )
}

start <- c(
  shape = mean(s)^2 / var(s),
  rate = mean(s) / var(s)
)

opt <- optim(
  start,
  negll,
  method = "L-BFGS-B",
  lower = c(1e-6, 1e-6),
  hessian = TRUE
)

se <- sqrt(diag(solve(opt$hessian)))

print(
  cbind(
    estimate = opt$par,
    std_error = se
  )
)

print(-opt$value)

print(opt$convergence == 0)

fd <- fitdistr(
  s,
  "gamma",
  start = as.list(start),
  lower = c(1e-6, 1e-6)
)

print(fd)

# Step 3: Compare distributions

f_gamma <- fitdist(s, "gamma")

f_weib <- fitdist(s, "weibull")

f_lnorm <- fitdist(s, "lnorm")

fits <- list(
  f_gamma,
  f_weib,
  f_lnorm
)

nm <- c(
  "gamma",
  "Weibull",
  "log-normal"
)

gof <- gofstat(
  fits,
  fitnames = nm
)

print(
  rbind(
    AIC = gof$aic,
    BIC = gof$bic,
    KS_statistic = gof$ks
  )
)

print(gof$kstest)

print(names(which.min(gof$aic)))

par(mfrow = c(1, 2))

denscomp(
  fits,
  legendtext = nm,
  main = "Histogram and Fitted Densities",
  xlab = "Serving (g)"
)

qqcomp(
  fits,
  legendtext = nm,
  main = "Q-Q Plot"
)

par(mfrow = c(1, 1))

# Step 4: Bootstrap confidence interval

set.seed(12)

b <- boot(
  s,
  statistic = function(d, i) {
    median(d[i])
  },
  R = 2000
)

print(median(s))

print(sd(b$t))

print(
  boot.ci(
    b,
    type = c("perc", "bca")
  )
)

hist(
  b$t,
  breaks = 30,
  col = "lightblue",
  main = "Bootstrap Distribution of Median",
  xlab = "Median Serving Size (g)"
)

abline(
  v = median(s),
  lwd = 2,
  col = "red"
)

# Step 5: ANOVA and statistical tests

print(
  aggregate(
    weight ~ feed,
    data = chickwts,
    FUN = function(w) {
      c(
        n = length(w),
        mean = round(mean(w), 1),
        sd = round(sd(w), 1)
      )
    }
  )
)

fit <- aov(
  weight ~ feed,
  data = chickwts
)

print(summary(fit))

# Shapiro-Wilk test
print(
  shapiro.test(
    residuals(fit)
  )
)

# Bartlett test
print(
  bartlett.test(
    weight ~ feed,
    data = chickwts
  )
)

# Tukey HSD test
tk <- TukeyHSD(fit)$feed

print(
  round(
    tk[tk[, "p adj"] < 0.05, ],
    4
  )
)

# Kruskal-Wallis test
print(
  kruskal.test(
    weight ~ feed,
    data = chickwts
  )
)

boxplot(
  weight ~ feed,
  data = chickwts,
  col = "wheat",
  ylab = "Weight after 6 weeks (g)",
  main = "Chick Weight by Feed Supplement"
)