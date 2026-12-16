# libraries --------------------------------------------------------------------
library(cmdstanr)
library(ggplot2)
library(bayesplot)
library(posterior)
library(tidyverse)
library(HDInterval)

# data prep and exploratory analysis -------------------------------------------
df <- read.csv("./session_10_time_series/data/restaurants.csv")

# only last 10 years
df <- df |> filter(month > (nrow(df) - 120))

# reindex months
df$month <- seq_len(nrow(df))

# step 1: detrend --------------------------------------------------------------
model_harmonic <- cmdstan_model("./session_10_time_series/models/harmonic.stan")

# prep data for stan
# without seasonality (k = 0) the model is just a linear regression over time
stan_data <- list(
  y = df$spending,
  t = df$month,
  n = nrow(df),
  k = 0,
  omega = numeric(0)
)

# fit
fit_trend <- model_harmonic$sample(
  data = stan_data,
  parallel_chains = 4,
  seed = 1
)

# diagnostics
mcmc_trace(fit_trend$draws())
fit_trend$summary()

# samples
df_trend <- as_draws_df(fit_trend$draws())
df_trend <- df_trend |> select(-lp__, -.draw, -.chain, -.iteration)

# helper function for calculating the trend
get_trend <- function(alpha, beta, t) {
  alpha + beta * t
}

# remove the trend at the posterior means
df$detrended <- df$spending -
  get_trend(mean(df_trend$alpha), mean(df_trend$beta), df$month)

# plot
ggplot(df, aes(x = month, y = detrended)) +
  geom_line() +
  theme_minimal()

# step 2: deseasonalise --------------------------------------------------------
# use fft to find the seasonality frequencies
n <- nrow(df)
spectral_intensity <- abs(fft(df$detrended))^2 / n
power <- (4 / n) * spectral_intensity[1:(n / 2 + 1)]
f <- 0:(n / 2) / (n)

# merge
df_fft <- data.frame(power = power[-1], f = f[-1])

# power spectrum
ggplot(df_fft, aes(x = f, y = power)) +
  geom_bar(stat = "identity")

# from frequencies to periods
# f is the number of repeats per month, so one repeat takes 1 / f months
# and there are 12 * f repeats per year
df_fft <- df_fft |>
  mutate(period = 1 / f, repeats_per_year = 12 * f) |>
  arrange(desc(power))
head(df_fft, 10)

# the strongest 5 have periods of 12, 4, 2.4, 6 and 3 months, they repeat
# exactly 1, 3, 5, 2 and 4 times per year, so they are a part of the yearly
# seasonality: 12 months is the main wave, the faster ones shape the sharp spike
# number 6 has a period of 60 months, it does not repeat every year, so this is
# not yearly seasonality and we stop at 5
df_seasonality <- head(df_fft, 5)

# from periods to omegas, the same formula as always: 2 * pi / period
omega <- (2 * pi) / df_seasonality$period
k <- length(omega)

# prep data for stan
stan_data <- list(
  y = df$detrended,
  t = df$month,
  n = nrow(df),
  k = k,
  omega = omega
)

# fit
fit_seasonality <- model_harmonic$sample(
  data = stan_data,
  parallel_chains = 4,
  seed = 1
)

# diagnostics
# the trend is already gone, so alpha and beta are practically 0
mcmc_trace(fit_seasonality$draws())
fit_seasonality$summary()

# samples
df_ssn <- as_draws_df(fit_seasonality$draws())
df_ssn <- df_ssn |> select(-lp__, -.draw, -.chain, -.iteration)

# helper function for calculating the seasonality
get_seasonality <- function(beta_cos, beta_sin, t) {
  ssn <- 0
  for (j in 1:k) {
    ssn <- ssn + beta_cos[j] * cos(omega[j] * t) + beta_sin[j] * sin(omega[j] * t)
  }
  ssn
}

# columns with seasonality parameters
ix_cos <- 1:k
ix_sin <- (k + 1):(2 * k)

# remove the seasonality at the posterior means
df$remainder <- df$detrended -
  get_seasonality(colMeans(df_ssn[, ix_cos]), colMeans(df_ssn[, ix_sin]), df$month)

# decomposition results --------------------------------------------------------
# plot 5 random samples
idx <- sample(seq_len(nrow(df_ssn)), 5, rep = FALSE)

# our time stamps
t <- df$month

# storage data frame
df_decomposed <- data.frame(
  idx = character(),
  Type = character(),
  Month = integer(),
  Spending = numeric()
)

for (i in idx) {
  trend <- get_trend(df_trend$alpha[i], df_trend$beta[i], t)
  ssn <- get_seasonality(
    as.numeric(df_ssn[i, ix_cos]),
    as.numeric(df_ssn[i, ix_sin]),
    t
  )
  remainder <- df$spending - trend - ssn

  df_decomposed <- df_decomposed |>
    add_row(data.frame(
      idx = as.character(i),
      Type = rep(
        c("Original", "Trend", "Seasonality", "Remainder"),
        each = length(t)
      ),
      Month = rep(t, 4),
      Spending = c(df$spending, trend, ssn, remainder)
    ))
}

# plot
ggplot(df_decomposed, aes(
  x = Month,
  y = Spending,
  group = idx,
  colour = idx
)) +
  geom_path() +
  facet_wrap(. ~ Type, ncol = 1, scales = "free_y")

# step 3: ar on the remainder --------------------------------------------------
model_ar <- cmdstan_model("./session_10_time_series/models/ar.stan")

# acf decays and has no yearly spike, so there is no seasonality left
acf(df$remainder, lag.max = 50)

# use pacf to get the p parameter
pacf(df$remainder)

# set p, much lower than the 13 we need for ar on raw data
p <- 3

# prep data for stan
stan_data <- list(
  y = df$remainder,
  n = nrow(df),
  p = p
)

# fit
fit_ar <- model_ar$sample(
  data = stan_data,
  parallel_chains = 4,
  seed = 1
)

# diagnostics
mcmc_trace(fit_ar$draws())
fit_ar$summary()

# samples
df_ar <- as_draws_df(fit_ar$draws())
df_ar <- df_ar |> select(-lp__, -.draw, -.chain, -.iteration)

# plot fit ---------------------------------------------------------------------
# get a subsample of 20 random samples from each step
idx_trend <- sample(seq_len(nrow(df_trend)), 20, rep = FALSE)
idx_ssn <- sample(seq_len(nrow(df_ssn)), 20, rep = FALSE)
idx_ar <- sample(seq_len(nrow(df_ar)), 20, rep = FALSE)

df_plot <- data.frame(
  idx = character(),
  Month = integer(),
  S = numeric()
)

# forecast n_f months
n_f <- 12
n_t <- nrow(df)
t <- 1:(n_t + n_f)

for (i in seq_along(idx_ar)) {
  # trend
  trend <- get_trend(
    df_trend$alpha[idx_trend[i]],
    df_trend$beta[idx_trend[i]],
    t
  )

  # seasonality
  ssn <- get_seasonality(
    as.numeric(df_ssn[idx_ssn[i], ix_cos]),
    as.numeric(df_ssn[idx_ssn[i], ix_sin]),
    t
  )

  # what is left for ar
  r <- df$spending - (trend + ssn)[1:n_t]

  # alpha and betas
  alpha <- df_ar$alpha[idx_ar[i]]
  betas <- as.numeric(df_ar[idx_ar[i], 2:(2 + p - 1)])

  # init ar, betas start at lag 1 so we have to reverse the past values
  # there is no history for the first p months, so we use the remainder there
  s <- r

  # model
  for (j in (p + 1):n_t) {
    s[j] <- alpha + sum(betas * r[(j - 1):(j - p)])
  }

  # forecast
  for (j in (n_t + 1):(n_t + n_f)) {
    r[j] <- alpha + sum(betas * r[(j - 1):(j - p)])
    s[j] <- r[j]
  }

  # add everything together
  df_plot <- df_plot |>
    add_row(data.frame(
      idx = as.character(i),
      Month = t,
      S = trend + ssn + s
    ))
}

# get mean and HDI
df_plot <- df_plot |>
  group_by(Month) |>
  summarize(
    Spending = mean(S),
    hdi5 = hdi(S, credMass = 0.90)[1],
    hdi95 = hdi(S, credMass = 0.90)[2]
  )

# plot
ggplot(data = df_plot, aes(x = Month, y = Spending)) +
  geom_line(data = df, aes(x = month, y = spending), color = "skyblue") +
  geom_line() +
  geom_ribbon(aes(ymin = hdi5, ymax = hdi95), alpha = 0.25) +
  geom_vline(
    xintercept = max(df$month),
    linetype = "dashed",
    linewidth = 1,
    color = "grey75"
  ) +
  labs(x = "Month", y = "Spending") +
  theme_minimal()

ggsave(
  "./session_10_time_series/figs/restaurants_harmonic_ar.png",
  width = 1920,
  height = 1080,
  units = "px",
  dpi = 300
)

# is there anything left -------------------------------------------------------
# what the combined model did not explain should look like white noise
error <- df$spending - df_plot$Spending[1:n_t]
acf(error[(p + 1):n_t], lag.max = 50)
