# Changelog

## PhysioML 0.4.5

### Compatibility

- Ship the tiny reference checkpoint in gzip format to prevent macOS
  from identifying its tensor header as a DOS executable. Offline cache
  entries retain the original weights, revision and SHA-256 checksums.

## PhysioML 0.4.4

### Compatibility

- Verify the 22 feature definitions and their order against both
  Rcatch22 0.2.5 and 1.0.0. Check the recorded backend version before
  combining features. The two optional raw statistics retain their
  existing names.

## PhysioML 0.4.3

- [`fineTune()`](https://x-biosignal.github.io/PhysioML/reference/fineTune.md)
  checks validation cases and subjects against the source fit and all
  earlier tuning stages. Older fine-tuned models without this history
  need to be refitted before use with `valid`.

- [`validateSubjectSplit()`](https://x-biosignal.github.io/PhysioML/reference/validateSubjectSplit.md)
  and
  [`withCaseData()`](https://x-biosignal.github.io/PhysioML/reference/withCaseData.md)
  reject padded case, subject and participant IDs so a stray space
  cannot hide a shared identifier. Already aligned identity tables no
  longer require a second match and copy.

## PhysioML 0.4.2

### Documentation

- A vignette carries one task end to end on synthetic or bundled data,
  offline, and is built and run by `R CMD check`.
- Runnable `@examples` added or corrected across 20 help pages. Each
  runs offline in seconds, writes nothing outside
  [`tempdir()`](https://rdrr.io/r/base/tempfile.html), and is executed
  by `R CMD check`; anything needing a device, a download or an optional
  backend is fenced with the reason stated.
- The README’s quick start runs as written: it attaches the package,
  builds its own inputs, and uses only hard dependencies.

### Earlier changes

- [`withCaseData()`](https://x-biosignal.github.io/PhysioML/reference/withCaseData.md)
  attaches exact case-to-subject/session/cycle identity to experiments
  or feature rows. Feature transforms, torch windows and serializable
  input contracts retain these identifiers.
- [`validateSubjectSplit()`](https://x-biosignal.github.io/PhysioML/reference/validateSubjectSplit.md)
  provides a backend-free check for shared cases/subjects. Training and
  fine-tuning contract checks reject shared subjects or one-sided
  identity metadata when subject mappings are supplied; legacy
  unannotated inputs retain case-only checking.

## PhysioML 0.4.1

- Made the foundation-cache symlink-rejection test portable: the test
  now skips when the build filesystem cannot create a symlink (e.g. the
  Windows r-universe binary builder), where
  [`file.symlink()`](https://rdrr.io/r/base/files.html) fails silently
  so no unsafe condition exists to assert on. The security assertion
  itself is unchanged and still runs wherever symlinks work.

## PhysioML 0.3.0

- Adds governed R torch to TorchScript to Python PyTorch ONNX export
  with canonical hash-bound model cards and pre-landing checker/logit
  parity gates.
- Adds persistent raw-payload ONNX import and CPU-only ONNX Runtime
  prediction with provider fallback disabled and exact Dataset contract
  validation.

## PhysioML 0.2.0

- Adds
  [`peDataset()`](https://x-biosignal.github.io/PhysioML/reference/peDataset.md)
  for exact case-aware windowing, zero-based class targets, and
  train-only z-score or robust normalization.
- Adds compact EEGNet, CNN1D, causal TCN, and LSTM modules through the
  optional R torch backend.
- Adds CPU
  [`trainModel()`](https://x-biosignal.github.io/PhysioML/reference/trainModel.md)
  workflows through luz with case-disjoint validation, caller RNG
  restoration, and mandatory canonical EEGNet max-norm projection.
- Adds contract-checked
  [`predictModel()`](https://x-biosignal.github.io/PhysioML/reference/predictModel.md)
  logits, probabilities, classes, and regression responses without
  changing batch-normalization buffers.

## PhysioML 0.1.0

- Adds exact PhysioExperiment input-axis and identity contracts.
- Adds canonical catch22 features through the optional Rcatch22 backend.
- Adds fitted, reusable ROCKET and MiniRocket transforms through the
  optional aeon backend.
- Adds
  [`peReducedFeatures()`](https://x-biosignal.github.io/PhysioML/reference/peReducedFeatures.md)
  for case-by-feature design matrices with transform provenance.
