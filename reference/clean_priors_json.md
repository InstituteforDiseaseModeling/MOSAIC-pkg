# Convert array-wrapped JSON to clean format

Reads a JSON file that may have array-wrapped scalar values and rewrites
it with proper formatting (auto_unbox = TRUE). This is useful for
cleaning up JSON files created without auto_unbox.

## Usage

``` r
clean_priors_json(input_path, output_path = input_path, backup = TRUE)
```

## Arguments

- input_path:

  Path to JSON file with potential array wrapping

- output_path:

  Path for cleaned JSON (defaults to overwrite input)

- backup:

  Logical; whether to create backup of original (default TRUE)

## Value

Invisibly returns the output path

## Examples

``` r
priors_file <- file.path(tempdir(), "priors.json")
write_model_json(priors_default, priors_file, type = "priors")

# Clean a priors file in place (creates .bak backup)
clean_priors_json(priors_file)
#> Created backup: /tmp/RtmpF1ccIh/priors.json.bak
#> ✓ Cleaned JSON written to: /tmp/RtmpF1ccIh/priors.json

# Clean to a new file without backup
clean_file <- file.path(tempdir(), "clean_priors.json")
clean_priors_json(priors_file, clean_file, backup = FALSE)
#> ✓ Cleaned JSON written to: /tmp/RtmpF1ccIh/clean_priors.json
unlink(c(priors_file, paste0(priors_file, ".bak"), clean_file))
```
