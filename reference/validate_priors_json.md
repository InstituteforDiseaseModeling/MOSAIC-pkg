# Validate priors JSON structure

Checks that a priors object or file has the correct structure and warns
about potential issues like array wrapping.

## Usage

``` r
validate_priors_json(priors_object, verbose = TRUE)
```

## Arguments

- priors_object:

  Priors object (list) or file path (character)

- verbose:

  Logical; whether to print validation messages (default TRUE)

## Value

TRUE if valid (invisibly), otherwise stops with error

## Examples

``` r
# Validate a priors file
priors_file <- file.path(tempdir(), "priors.json")
write_model_json(priors_default, priors_file, type = "priors")
validate_priors_json(priors_file)
#> Reading priors from: /tmp/RtmpF1ccIh/priors.json
#> ✓ Priors JSON structure is valid and well-formatted
unlink(priors_file)

# Validate a priors object
validate_priors_json(priors_default)
#> ✓ Priors JSON structure is valid and well-formatted
```
