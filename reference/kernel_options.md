# Create Distance Decay Kernel Options

Configures the mathematical decay function applied to spatial distances
during allocation weight calculations.

## Usage

``` r
kernel_options(
  kernel = c("gravity", "exponential", "power", "uniform", "gaussian", "cauchy"),
  params = list()
)
```

## Arguments

- kernel:

  Character or function which converts distance into weights. \#'
  Supported kernels, with parameters (defaults in parentheses):

  - `"gravity"`: `beta` (2), `min_dist` (1). Weight
    `1 / max(d, min_dist)^beta`.

  - `"power"`: `power` (1), `min_dist` (1). Weight
    `max(d, min_dist)^(-power)`.

  - `"exponential"`: `decay_rate` (0.05). Weight
    `stats::dexp(d, rate = decay_rate)`.

  - `"gaussian"`: `sigma` (1000). Weight `stats::dnorm(d, 0, sigma)`.

  - `"cauchy"`: `scale` (1000). Weight `stats::dcauchy(d, 0, scale)`.

  - `"uniform"`: no parameters. Weight `1` for every eligible pair.

  Alternatively, accepts any distribution density or decay function
  `f(d, ...)` (e.g.
  [`stats::dnorm`](https://rdrr.io/r/stats/Normal.html),
  [`stats::dexp`](https://rdrr.io/r/stats/Exponential.html), or function
  factories from packages such as `accessibility`).

- params:

  Named list of parameters for the decay kernel.

## Value

An S3 object of class `imumap_kernel_options`, a list with the kernel
and its complete parameter list (defaults used when parameter values are
not specified).

## Examples

``` r
# Gravity decay with power beta = 2
opt <- kernel_options("gravity", list(beta = 2, min_dist = 10))

# Exponential decay using stats::dexp rate
exp_opt <- kernel_options("exponential", list(decay_rate = 0.05))

# Gaussian decay using stats::dnorm
gaus_opt <- kernel_options("gaussian", list(sigma = 500))
```
