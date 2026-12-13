# Read priors or posteriors from JSON with consistent parsing

This function provides standardized reading of JSON files, with options
for simplification.

## Usage

``` r
read_model_json(path, simplify = FALSE, validate = TRUE)
```

## Arguments

- path:

  Input file path

- simplify:

  Whether to simplify to vectors (default FALSE for consistency)

- validate:

  Logical; whether to validate structure after reading (default TRUE)

## Value

List object containing the parsed JSON

## Examples

``` r
priors_file <- file.path(tempdir(), "priors.json")
write_model_json(priors_default, priors_file, type = "priors")

# Read priors
priors <- read_model_json(priors_file)

# Read with simplification (not recommended for priors/posteriors)
data <- read_model_json(priors_file, simplify = TRUE)
unlink(priors_file)
```
