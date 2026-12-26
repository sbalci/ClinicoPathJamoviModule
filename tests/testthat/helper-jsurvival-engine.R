# A jamovi engine populates these three aliases. Use the real serializer for
# save/load tests and limit the alias bindings to the calling test.
jsurv_local_engine <- function(env = parent.frame()) {
  testthat::skip_if_not_installed("RProtoBuf")
  if (is.null(getFromNamespace("RProtoBuf_new", "jmvcore"))) {
    testthat::local_mocked_bindings(
      RProtoBuf_new = getExportedValue("RProtoBuf", "new"),
      RProtoBuf_serialize = getExportedValue("RProtoBuf", "serialize"),
      RProtoBuf_read = getExportedValue("RProtoBuf", "read"),
      .package = "jmvcore", .env = env
    )
  }
  getFromNamespace("initProtoBuf", "jmvcore")()
}

# Desktop requests supply encoded options. Without them .load() treats every
# option as changed, even when the user only changed one level selector.
jsurv_engine_options <- function(options) {
  proto <- getExportedValue("RProtoBuf", "P")
  encode <- function(value) {
    item <- proto("jamovi.coms.AnalysisOption")$new()
    if (is.null(value)) {
      item$o <- 2L
    } else if (is.list(value) || length(value) != 1L) {
      nested <- proto("jamovi.coms.AnalysisOptions")$new()
      nested$hasNames <- !is.null(names(value))
      if (!is.null(names(value))) nested$names <- names(value)
      nested$options <- lapply(value, encode)
      item$c <- nested
    } else if (is.logical(value)) item$o <- as.integer(value)
    else if (is.integer(value)) item$i <- value
    else if (is.numeric(value)) item$d <- value
    else item$s <- value
    item
  }
  pb <- proto("jamovi.coms.AnalysisOptions")$new()
  pb$hasNames <- TRUE
  pb$names <- names(options$.__enclos_env__$private$.options)
  pb$options <- lapply(pb$names, function(name) {
    opt <- options$option(name)
    encode(if (inherits(opt, "OptionOutput")) list(value = FALSE) else opt$value)
  })
  options$fromProtoBuf(pb)
  stopifnot(length(options$compProtoBuf(pb)) == 0L)
  invisible(pb)
}

jsurv_engine_results <- function(model) {
  proto <- getExportedValue("RProtoBuf", "P")
  encode <- getExportedValue("RProtoBuf", "serialize")
  result <- model$asProtoBuf(final = TRUE, includeState = TRUE)
  response <- proto("jamovi.coms.AnalysisResponse")$read(encode(result, NULL))
  items <- response$results$group$elements
  names(items) <- vapply(items, function(x) x$name, character(1))
  items
}
