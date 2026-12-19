# Release fixes 2026-10-21 (module audit M1): a run with nothing to report must not leave the
# previous run's notices (e.g. the worked-example disclosure after switching back to Custom) on
# screen. Notices are native jmvcore::Notice banners since 2026-12-19; the shared renderer hides
# a banner left from an earlier run on the same results tree.

test_that("a run with nothing to report leaves no notice on screen", {
    opts <- ClinicoPath:::cotestOptions$new()
    a <- ClinicoPath:::cotestClass$new(options = opts, data = data.frame(x = 1))
    a$init()
    stale <- jmvcore::Notice$new(options = opts, name = ".notice1", type = jmvcore::NoticeType$INFO)
    stale$setContent("Worked example in use")
    a$results$insert(1, stale)
    expect_match(.native_notice_text(a$results), "Worked example in use")
    a$run()
    expect_identical(.native_notice_text(a$results), "")
})

test_that("a worked example is disclosed in an INFO or WARNING banner, not in an Html panel", {
    a <- ClinicoPath:::cotestClass$new(options = ClinicoPath:::cotestOptions$new(preset = "hpv_pap"),
                                       data = data.frame(x = 1))
    a$init()
    a$run()
    expect_true(.native_notice_has(a$results, pattern = "Worked example in use"))
    expect_null(a$results$items[["notices"]])
})
