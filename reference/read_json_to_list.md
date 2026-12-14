# Read a JSON File into an R List

Reads a JSON file (optionally compressed with gzip) and converts it into
a named R list.

## Usage

``` r
read_json_to_list(file_path)
```

## Arguments

- file_path:

  A character string specifying the full file path to the input JSON
  file.

## Value

A named R list containing the data from the JSON file.

## Details

The function first verifies that the specified file exists. If the file
name ends with ".gz" (ignoring case), it is assumed to be gzipped and is
read using a gzfile connection. Otherwise, the file is read directly.
The JSON text is then parsed with
[`jsonlite::fromJSON()`](https://rdrr.io/pkg/jsonlite/man/fromJSON.html)
into an R list.

## Examples

``` r
# Write a list as plain and gzipped JSON (see write_list_to_json()).
output_file <- file.path(tempdir(), "output.json")
sample_data <- list(group1 = list(value1 = rnorm(5)),
                    group2 = list(message = "Hello, MOSAIC!"))
write_list_to_json(sample_data, output_file, compress = FALSE)
#> JSON file successfully written to: /tmp/RtmpF1ccIh/output.json
write_list_to_json(sample_data, output_file, compress = TRUE)
#> JSON file successfully written to: /tmp/RtmpF1ccIh/output.json.gz

# Read from a plain JSON file.
data_list <- read_json_to_list(output_file)
print(data_list)
#> $group1
#> $group1$value1
#> [1] -0.93336896  0.01366582  0.35019577  0.35896875 -1.26695888
#> 
#> 
#> $group2
#> $group2$message
#> [1] "Hello, MOSAIC!"
#> 
#> 

# Read from a gzipped JSON file.
data_list_gz <- read_json_to_list(paste0(output_file, ".gz"))
print(data_list_gz)
#> $group1
#> $group1$value1
#> [1] -0.93336896  0.01366582  0.35019577  0.35896875 -1.26695888
#> 
#> 
#> $group2
#> $group2$message
#> [1] "Hello, MOSAIC!"
#> 
#> 
unlink(c(output_file, paste0(output_file, ".gz")))
```
