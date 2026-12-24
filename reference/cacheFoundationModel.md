# Cache an immutable physiological foundation model

A first network download requires explicit consent, a fixed 40-character
revision, a predeclared canonical manifest hash, and license acceptance.
Cache hits revalidate the complete inventory and perform no download.

## Usage

``` r
cacheFoundationModel(
  model = c("moment", "chronos2", "labram", "bendr"),
  model_id = NULL,
  revision,
  manifest_sha256,
  cache_dir = tools::R_user_dir("PhysioML", "cache"),
  allow_download = FALSE,
  offline = FALSE,
  license_accepted = FALSE,
  overwrite = FALSE
)
```

## Arguments

- model:

  Exact adapter name.

- model_id:

  Optional exact upstream model identifier.

- revision:

  Immutable 40-character commit hash.

- manifest_sha256:

  Expected canonical manifest SHA-256.

- cache_dir:

  Caller-owned cache root.

- allow_download:

  Explicit first-download consent.

- offline:

  Whether all network access is forbidden.

- license_accepted:

  Whether the upstream license was accepted.

- overwrite:

  Whether an existing valid entry may be replaced.

## Value

Invisibly, path-free cache provenance.

## Examples

``` r
# Verify the bundled test model without contacting a remote service.
cache <- tempfile("physioml-cache")
dir.create(cache)
local_model <- cacheFoundationModel(
  "moment", model_id = "physioml/foundation-tiny",
  revision = "eba1a9334849d25ba420c25c4157d0743409726b",
  manifest_sha256 =
    "702d25944e23a5cf609ba83e2872ed377161949f94f02ec8321f987f9f57f10e",
  cache_dir = cache, offline = TRUE
)
stopifnot(local_model$asset_count == 5L)
if (FALSE) { # \dontrun{
# First review the license, configure Python and supply the real manifest hash.
# Run this step only if you consent to the upstream download.
cacheFoundationModel(
  model = "moment",
  revision = "411e288267f82cce86296dbe4d6c8bc533cc162f",
  manifest_sha256 = strrep("0", 64), # replace with the real manifest hash
  cache_dir = tempfile("physioml-cache"),
  allow_download = TRUE,
  license_accepted = TRUE
)
} # }
```
