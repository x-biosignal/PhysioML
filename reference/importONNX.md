# Import a governed PhysioML ONNX graph

Validates a graph against its canonical, hash-bound PhysioML model card
and returns raw persistent bytes rather than a live Python runtime
session.

## Usage

``` r
importONNX(
  path,
  metadata_path = paste0(path, ".json"),
  providers = "CPUExecutionProvider",
  verify = TRUE
)
```

## Arguments

- path:

  Path to an ONNX graph.

- metadata_path:

  Path to its canonical JSON model card.

- providers:

  Execution provider; currently CPU only.

- verify:

  Whether to run the ONNX checker and graph/card introspection.

## Value

A persistent `physio_onnx_model`.

## Examples

``` r
# Check the bundled graph's size and hash against its model card offline.
path <- system.file("extdata", "onnx_reference.onnx", package = "PhysioML")
card <- system.file("extdata", "onnx_reference.json", package = "PhysioML")
model <- importONNX(path, card, verify = FALSE)
model$metadata$input_contract
#> $channel_ids
#> [1] "C3" "C4"
#> 
#> $dtype
#> [1] "float32"
#> 
#> $n_channels
#> [1] 2
#> 
#> $n_time
#> [1] 32
#> 
#> $stride_samples
#> [1] 32
#> 
#> $window_samples
#> [1] 32
#> 
if (FALSE) { # \dontrun{
# Full graph verification also requires Python onnx and onnxruntime.
model <- importONNX(path, card)
} # }
```
