# Create Train/Validation Splits for LSTM Sequences

This function creates train/validation splits from LSTM sequences using
either random sampling or location-month blocking. The location-month
blocking approach groups sequences by country-month combinations and
randomly assigns entire blocks to train/test, which better preserves
spatial-temporal structure and tests generalization capability.

## Usage

``` r
get_lstm_sequence_splits(
  train_sequences,
  split_method = "random",
  train_prop = 0.6,
  seed = 99,
  verbose = TRUE
)
```

## Arguments

- train_sequences:

  List containing LSTM sequences with components `X`, `y`, `countries`,
  and `dates` (the sequence structure built internally by the legacy
  [`est_suitability()`](https://institutefordiseasemodeling.github.io/MOSAIC-pkg/reference/est_suitability.md)
  path).

- split_method:

  Character. Either "random" (default) or "location_month_block"

- train_prop:

  Numeric. Proportion of data for training (default 0.6)

- seed:

  Integer. Random seed for reproducibility

- verbose:

  Logical. Whether to print detailed information about splits (default
  TRUE)

## Value

List containing train/validation indices and metadata:

- train_indices: Indices for training sequences

- val_indices: Indices for validation sequences

- split_info: List with split statistics and metadata

## Details

**Random Method (existing approach)**:

- Randomly samples individual sequences for train/test split

- Good for general model development and comparison

- May allow data leakage for sequences from same location-month

**Location-Month Block Method (new approach)**:

- Groups sequences by iso_code + year-month combinations

- Randomly assigns entire location-month blocks to train or validation

- Reduces, but does NOT eliminate, train/validation leakage: each
  sequence carries a multi-week input window, so sequences in adjacent
  location-month blocks share overlapping inputs and autocorrelated
  targets across the split. Validation scores are therefore optimistic
  relative to a strictly forward-in-time (rolling-origin) evaluation.

- Better tests spatial-temporal generalization than a per-sequence
  random split

The location-month blocking approach is particularly valuable for:

- Testing model generalization to unseen location-time combinations

- Preventing overfitting to specific location-month patterns

- Evaluating suitability for early warning systems

- Assessing transferability across different epidemiological contexts

## Examples

``` r
# train_sequences is a list with X, y, countries, and dates components
# (built internally by the legacy est_suitability() path). A small
# synthetic one: 3 countries x 16 weekly sequences, 4 time steps, 2 features.
set.seed(1)
n <- 48
train_sequences <- list(
  X = array(rnorm(n * 4 * 2), dim = c(n, 4, 2)),
  y = rbinom(n, 1, 0.3),
  countries = rep(c("ETH", "KEN", "MOZ"), each = 16),
  dates = rep(seq(as.Date("2020-01-06"), by = "week", length.out = 16), 3)
)

# Random splitting (existing method)
splits_random <- get_lstm_sequence_splits(
  train_sequences,
  split_method = "random",
  train_prop = 0.6,
  seed = 99
)
#> Creating random split with 60.0% training data from 48 sequences
#>   Sequence date range: 2020-01-06 to 2020-04-20
#>   Countries: ETH, KEN, MOZ
#>   Random split created:
#>     Training: 28 sequences (58.3%) from 3 countries
#>     Validation: 20 sequences (41.7%) from 3 countries
#>   Transmission intensity distribution:
#>     Training: mean = 0.393, n = 28
#>     Validation: mean = 0.300, n = 20

# Location-month blocking (new method)
splits_blocked <- get_lstm_sequence_splits(
  train_sequences,
  split_method = "location_month_block",
  train_prop = 0.6,
  seed = 99
)
#> Creating location_month_block split with 60.0% training data from 48 sequences
#>   Sequence date range: 2020-01-06 to 2020-04-20
#>   Countries: ETH, KEN, MOZ
#>   Found 12 unique location-month blocks
#>     Sequences per block - min: 3, max: 5, mean: 4.0
#>   Location-month block split created:
#>     Training: 7 blocks → 30 sequences (62.5%) from 3 countries
#>     Validation: 5 blocks → 18 sequences (37.5%) from 3 countries
#>     Actual train proportion: 0.625 (target: 0.600)
#>     Countries in both splits: ETH, KEN, MOZ
#>     (This is expected - different months for same country)
#>   Transmission intensity distribution:
#>     Training: mean = 0.300, n = 30
#>     Validation: mean = 0.444, n = 18

# Use the splits in LSTM training
X_train <- train_sequences$X[splits_blocked$train_indices, , ]
y_train <- train_sequences$y[splits_blocked$train_indices]
X_val <- train_sequences$X[splits_blocked$val_indices, , ]
y_val <- train_sequences$y[splits_blocked$val_indices]

# Check split information
print(splits_blocked$split_info)
#> $method
#> [1] "location_month_block"
#> 
#> $seed
#> [1] 99
#> 
#> $n_train
#> [1] 30
#> 
#> $n_val
#> [1] 18
#> 
#> $train_prop_actual
#> [1] 0.625
#> 
#> $n_train_blocks
#> [1] 7
#> 
#> $n_val_blocks
#> [1] 5
#> 
#> $n_countries_train
#> [1] 3
#> 
#> $n_countries_val
#> [1] 3
#> 
#> $train_pos_rate
#> [1] 0.3
#> 
#> $val_pos_rate
#> [1] 0.4444444
#> 
#> $train_blocks
#> [1] "ETH_2020-01" "ETH_2020-02" "ETH_2020-03" "KEN_2020-01" "KEN_2020-02"
#> [6] "MOZ_2020-02" "MOZ_2020-03"
#> 
#> $val_blocks
#> [1] "ETH_2020-04" "KEN_2020-03" "KEN_2020-04" "MOZ_2020-01" "MOZ_2020-04"
#> 
#> $avg_sequences_per_train_block
#> [1] 4.285714
#> 
#> $avg_sequences_per_val_block
#> [1] 3.6
#> 
#> $min_sequences_per_block
#> [1] 3
#> 
#> $max_sequences_per_block
#> [1] 5
#> 
#> $block_size_distribution
#> 
#> 3 4 5 
#> 3 6 3 
#> 
```
