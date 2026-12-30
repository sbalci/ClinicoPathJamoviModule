# Restored options must not introduce expressions into regenerated syntax.
# Parse syntax only: none of the malformed canaries below is ever evaluated.

test_that('KFN29-01 malformed nonscalar restored options are omitted from syntax', {
    package <- if (file.exists(testthat::test_path('..', '..', 'DESCRIPTION')))
        read.dcf(testthat::test_path('..', '..', 'DESCRIPTION'))[1, 'Package']
    else testthat::testing_package()
    ns <- asNamespace(package)
    wrapper <- get('kappaSizeFixedN', ns, inherits = FALSE)
    cls <- get('kappaSizeFixedNClass', ns, inherits = FALSE)
    opts <- get('kappaSizeFixedNOptions', ns, inherits = FALSE)
    payload <- 'safe", inserted = {stop("CANARY_NEVER_EVALUATE"); 0.1}, tail = "x'
    malformed <- list(c(payload, 'safe'), c('back\\slash', 'quote"'),
                      c('0.2', '0.8'), c(.2, .8), c(TRUE, FALSE),
                      character(), numeric(), logical(), list(payload),
                      structure(c('0.2', '0.8'), names = c('first', 'second')))
    for (name in names(formals(wrapper))) {
        for (value in malformed) {
            a <- cls$new(options = opts$new(), data = data.frame())
            opt <- a$options$option(name)
            opt$value <- value
            call <- tryCatch(parse(text = a$asSource())[[1]], error = function(e) e)
            expect_false(inherits(call, 'error'), info = paste(name, 'syntax must parse'))
            if (inherits(call, 'error')) next
            args <- as.list(call)[-1L]
            expect_false(name %in% names(args), info = paste(name, typeof(value), length(value)))
            expect_length(args, 0L)
        }
    }
})

test_that('KFN29-01 scalar strings stay literal and valid exports preserve results', {
    package <- if (file.exists(testthat::test_path('..', '..', 'DESCRIPTION')))
        read.dcf(testthat::test_path('..', '..', 'DESCRIPTION'))[1, 'Package']
    else testthat::testing_package()
    ns <- asNamespace(package)
    wrapper <- get('kappaSizeFixedN', ns, inherits = FALSE)
    cls <- get('kappaSizeFixedNClass', ns, inherits = FALSE)
    opts <- get('kappaSizeFixedNOptions', ns, inherits = FALSE)
    for (name in names(formals(wrapper))) {
        for (value in c('quote"back\\slash', 'line\nbreak',
                        'safe", inserted = {stop("CANARY_NEVER_EVALUATE"); .1}, tail = "x')) {
            a <- cls$new(options = opts$new(), data = data.frame())
            opt <- a$options$option(name)
            opt$value <- value
            call <- parse(text = a$asSource())[[1]]
            args <- as.list(call)[-1L]
            expect_identical(names(args), name)
            expect_identical(args[[name]], value)
        }
    }
    # A valid generated call is safe to execute; malformed canaries above are parse-only.
    a <- cls$new(options = opts$new(kappa0 = .7, props = '0.5', n = 120L,
                                    showExplanations = TRUE), data = data.frame())
    a$init(); a$run()
    replay <- eval(parse(text = a$asSource()), envir = new.env(parent = baseenv()))
    expect_identical(replay$text1$content, a$results$text1$content)
    expect_identical(replay$text2$content, a$results$text2$content)
    a$options$.addOption(jmvcore:::Option$new('alpha = {stop("CANARY"); .05}, props', .2))
    call <- parse(text = a$asSource())[[1]]
    expect_true(all(names(as.list(call)[-1L]) %in% names(formals(wrapper))))
})
