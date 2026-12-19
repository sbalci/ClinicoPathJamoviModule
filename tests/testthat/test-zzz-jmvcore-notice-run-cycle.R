# A jmvcore::Notice inserted in .run() does NOT pile up across run cycles: every cycle builds a
# fresh results tree, and Group$fromProtoBuf() restores only items that tree already has. What
# DOES pile up is appending to a declared Html item's content, which is restored each cycle.
# Our 2026-09-22 OncoPath response claimed the opposite without measuring it; the reviewer
# disputed it on 2026-10-23. Engine approximation: new analysis object per cycle + fromProtoBuf
# of the previous cycle's protobuf. Guide section 13.

test_that("run-time Notice does not accumulate across cycles; appended Html content does", {
  local_jamovi_protobuf()

  Res <- R6::R6Class("Res", inherit = jmvcore::Group, public = list(
    initialize = function(options) {
      super$initialize(options = options, name = "", title = "T")
      self$add(jmvcore::Html$new(options, name = "html"))
    }))
  A <- R6::R6Class("A", inherit = jmvcore::Analysis,
    public = list(mode = "notice", initialize = function(options) {
      super$initialize(package = "x", name = "x", version = c(1, 0, 0), options = options,
                       results = Res$new(options = options), data = NULL)
    }),
    private = list(.run = function() {
      if (self$mode == "notice") {
        n <- jmvcore::Notice$new(self$options, name = "n1", type = jmvcore::NoticeType$WARNING)
        n$setContent("hello")
        self$results$insert(1, n)
      } else {
        h <- self$results$get("html")
        h$setContent(paste0(h$content, "<p>hello</p>"))
      }
    }))

  cycles <- function(mode) {
    pb <- NULL
    for (i in 1:3) {
      a <- A$new(jmvcore::Options$new())
      a$mode <- mode
      a$.setReadDatasetHeaderSource(function(...) data.frame())
      a$.setReadDatasetSource(function(...) data.frame())
      a$init()
      if (!is.null(pb)) a$results$fromProtoBuf(pb, list(), list())
      a$.__enclos_env__$private$.run()
      pb <- a$results$asProtoBuf()
    }
    a$results
  }

  r <- cycles("notice")
  expect_identical(names(r$items), c("n1", "html"))
  r <- cycles("html")
  expect_identical(lengths(regmatches(r$get("html")$content, gregexpr("hello", r$get("html")$content))), 3L)
})

# The shared renderer behind every native-notice analysis (19 in jjstatsplot, 13 in ClinicoPathDescriptives)
# over the cycle a user produces: an input that warns, one that does not, then the first again. Restored
# results must show exactly what a fresh run shows, and the saved document must hold no NULL item.
test_that(".renderNativeNotices() shows the same notices on a restored run as on a fresh one", {
  local_jamovi_protobuf()
  complete <- RProtoBuf::P("jamovi.coms.AnalysisStatus")$ANALYSIS_COMPLETE

  run <- function(..., restored = NULL) {
    options <- jmvcore::Options$new()
    results <- jmvcore::Group$new(options = options, name = "", title = "T")
    results$add(jmvcore::Html$new(options, name = "html"))
    self <- list(options = options, results = results)
    if (!is.null(restored)) results$fromProtoBuf(restored, list(), list())
    for (notices in list(...)) .renderNativeNotices(self, notices)
    shown <- Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), results$items)
    list(text = unname(vapply(shown, function(n) n$content, "")),
         nulls = sum(vapply(results$items, is.null, TRUE)),
         pb = results$asProtoBuf(incAsText = FALSE, status = complete, includeState = TRUE))
  }

  warns <- list(list(type = "WARNING", title = "Few rows {detail}", content = "n <b>is</b> 7, Ki<67 {title}"),
                list(type = "ERROR", content = "stopped"), list(type = "ERROR", content = "stopped"))
  a <- run(warns)
  expect_identical(a$text, c("stopped", "Few rows {detail}: n is 7, Ki<67 {title}"))
  b <- run(list(), restored = a$pb)
  expect_identical(b$text, character(0))
  expect_identical(run(warns, restored = b$pb)$text, a$text)
  # within one run an analysis may render more than once, and a later, shorter list must win
  expect_identical(run(warns, warns)$text, a$text)
  expect_identical(run(warns, list())$text, character(0))
  expect_identical(a$nulls + b$nulls, 0L)
})
