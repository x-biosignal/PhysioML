# Construct the input contracts directly, independently of the torch backend.
split_dataset <- function(id, subject = NULL) {
  identities <- data.frame(case_id = id, input_case_index = seq_along(id))
  if (!is.null(subject)) identities$subject_id <- subject
  contract <- list(
    task = "regression", dtype = "float32", window_samples = 8L,
    case_ids = id, case_data = identities, channel_ids = "Cz",
    normalization_method = "none"
  )
  structure(
    list(contract = contract, data = array(0, c(length(id), 1L, 8L)),
         targets = seq_along(id)),
    class = "physio_torch_dataset"
  )
}

split_model <- function(dataset) {
  list(input_contract = dataset$contract, task = "regression",
       model_spec = list(n_time = 8L, n_outputs = 1L))
}

test_that("fine tuning rejects validation overlap with the original training set", {
  pre <- split_dataset(c("A1", "B1"), c("A", "B"))
  model <- split_model(pre)
  train <- split_dataset("C1", "C")
  valid <- split_dataset("D1", "D")
  check <- .ml_validate_fine_tune_contract
  expect_error(check(model, train, split_dataset("A1", "A")),
               "Prior training.*case IDs.*A1")
  expect_error(check(model, train, split_dataset("B2", "B")),
               "Prior training.*subject IDs.*B")
  expect_error(check(model, train, split_dataset("C2", "C")), "subject IDs.*C")
  expect_no_error(check(model, train, valid))
  expect_no_error(check(model, pre, valid))
  expect_no_error(check(model, train, NULL))
  expect_error(check(split_model(split_dataset("A1")), train, valid),
               "Prior training.*Both train and valid")
  expect_error(check(model, split_dataset("C1"), split_dataset("D1")),
               "Prior training.*Both train and valid")
})

test_that("case-only transfer preserves the same split guarantee when unannotated", {
  model <- split_model(split_dataset("original"))
  train <- split_dataset("train")
  expect_error(.ml_validate_fine_tune_contract(model, train, split_dataset("original")),
               "Prior training.*case IDs.*original")
  expect_no_error(.ml_validate_fine_tune_contract(model, train, split_dataset("other")))
})

test_that("earlier stages remain protected after repeated tuning and serialization", {
  check <- .ml_validate_fine_tune_contract
  first <- split_model(split_dataset("A1", "A"))
  second <- split_dataset("B1", "B")
  third <- split_dataset("C1", "C")
  fourth <- split_dataset("D1", "D")
  previous <- check(first, second, NULL)
  expect_named(previous[[1L]], c("case_ids", "case_data"))
  expect_named(previous[[1L]]$case_data, c("case_id", "subject_id"))
  tuned <- split_model(second)
  tuned$transfer <- list(prior_training = previous)
  tuned <- unserialize(serialize(tuned, NULL))
  expect_error(check(tuned, third, split_dataset("A2", "A")), "Prior training.*subject IDs.*A")
  expect_error(check(tuned, third, split_dataset("B2", "B")), "Prior training.*subject IDs.*B")
  expect_length(check(tuned, third, fourth), 2L)
  tuned$input_contract <- first$input_contract
  expect_length(check(tuned, third, fourth), 1L)

  # Do not allow a further fit without validation to erase missing history.
  tuned$transfer <- list(strategy = "linear_probe")
  expect_error(check(tuned, third, fourth), "prior training IDs are unavailable")
  next_fit <- split_model(third)
  next_fit$transfer <- list(prior_training = check(tuned, third, NULL))
  expect_error(check(next_fit, second, fourth), "prior training IDs are unavailable")
})

test_that("fineTune carries the first fit's subjects through a frozen model", {
  ml_skip_torch(require_luz = TRUE)
  ids <- paste0("case", 1:8)
  x <- ml_fixture(array(seq_len(32 * 2 * 8) / 500, c(32, 2, 8)), case_ids = ids)
  x <- withCaseData(x, data.frame(case_id = ids, subject_id = c(letters[1:6], "a", "g")))
  ds <- function(i) peDataset(x, targets = c("a", "b"), cases = i)
  fitted <- trainModel(ds(1:2), model = "cnn1d", epochs = 1L, batch_size = 2L)
  tuned <- fineTune(fitted, ds(3:4), epochs = 1L, batch_size = 2L)
  expect_identical(tuned$transfer$prior_training[[1L]]$case_ids, ids[1:2])
  expect_error(fineTune(freezeLayers(tuned), ds(5:6), ds(7:8), epochs = 1L),
               "Prior training.*subject IDs.*a")
})
