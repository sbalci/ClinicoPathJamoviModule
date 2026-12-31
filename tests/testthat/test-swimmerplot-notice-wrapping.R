test_that("long swimmer notices keep user text and drop markup", {
  analysis <- ClinicoPath:::swimmerplotClass$new(
    options = ClinicoPath:::swimmerplotOptions$new(), data = data.frame()
  )
  private <- analysis$.__enclos_env__$private
  user_text <- paste0('<img src=x onerror=alert(1)>', strrep("longname", 100))
  private$.addNotice("WARNING", "Unreadable status", user_text)

  text <- .native_notice_text(analysis)
  expect_match(text, "Unreadable status: ", fixed = TRUE)
  expect_false(grepl("<img", text, fixed = TRUE))
  expect_match(text, strrep("longname", 100), fixed = TRUE)

  private$.noticeList <- list()
  private$.renderNotices()
  expect_length(.native_notices(analysis), 0)
})
