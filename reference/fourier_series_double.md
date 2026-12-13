# Fourier Series Model with Two Harmonics (Sine-Cosine Form)

This function implements a generalized Fourier series model with two
harmonics in the sine-cosine form. The model is often used to capture
seasonal or periodic dynamics in time series data, such as temperature,
precipitation, or disease cases.

## Usage

``` r
fourier_series_double(t, beta0, a_1, b_1, a_2, b_2, p)
```

## Arguments

- t:

  A numeric vector representing time points (e.g., day of the year or
  week of the year).

- beta0:

  A numeric value representing the intercept term (fixed at 0 by
  default).

- a_1:

  A numeric value representing the amplitude of the first cosine term
  (first harmonic).

- b_1:

  A numeric value representing the amplitude of the first sine term
  (first harmonic).

- a_2:

  A numeric value representing the amplitude of the second cosine term
  (second harmonic).

- b_2:

  A numeric value representing the amplitude of the second sine term
  (second harmonic).

- p:

  A numeric value representing the period of the seasonal cycle (e.g.,
  52 for weekly data over a year).

## Value

A numeric vector of predicted values based on the Fourier series model.

## Details

The model is defined as follows: \$\$\beta_t = \beta_0 + a_1
\cos\left(\frac{2 \pi t}{p}\right) + b_1 \sin\left(\frac{2 \pi
t}{p}\right) + a_2 \cos\left(\frac{4 \pi t}{p}\right) + b_2
\sin\left(\frac{4 \pi t}{p}\right)\$\$ The model includes an intercept
term `beta0` (set to 0 by default) and two harmonics with coefficients
`a_1`, `b_1`, `a_2`, and `b_2`. The period `p` controls the periodicity
of the series.

This function is based on the sine-cosine form of the Fourier series.
For more details, see the Wikipedia page on [Fourier
series](https://en.wikipedia.org/wiki/Fourier_series).

This function is commonly used for modeling seasonal dynamics in
environmental or epidemiological data, where periodic patterns are
observed.

## Examples

``` r
# Example usage with weekly data (p = 52 weeks in a year)
time_points <- 1:52
beta0 <- 0
a_1 <- 1.5
b_1 <- -0.5
a_2 <- 0.8
b_2 <- 0.3
p <- 52

predictions <- fourier_series_double(time_points, beta0, a_1, b_1, a_2, b_2, p)
print(predictions)
#>  [1]  2.277343124  2.184536666  2.022967317  1.797169410  1.514632208
#>  [6]  1.185446800  0.821811931  0.437426150  0.046800108 -0.335472592
#> [11] -0.695445281 -1.020508171 -1.300000000 -1.525707611 -1.692226177
#> [16] -1.797160848 -1.841159728 -1.827777835 -1.763181368 -1.655710769
#> [21] -1.515329135 -1.352988987 -1.179955006 -1.007122689 -0.844372897
#> [26] -0.700000000 -0.580246818 -0.488973122 -0.427476524 -0.394475495
#> [31] -0.386254643 -0.396962787 -0.419045295 -0.443784224 -0.461913383
#> [36] -0.464271010 -0.442450457 -0.389409338 -0.300000000 -0.171388696
#> [41] -0.003337367  0.201670056  0.438465814  0.699400271  0.974697355
#> [46]  1.252944133  1.521687209  1.768102262  1.979698609  2.145018427
#> [51]  2.254290406  2.300000000
```
