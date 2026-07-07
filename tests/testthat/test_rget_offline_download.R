context("bb_rget offline: downloads, clobber, retries, redirects, auth")

web <- if (requireNamespace("webfakes", quietly = TRUE)) {
    webfakes::local_app_process(bb_test_app())
} else {
    NULL
}

test_that("downloads write expected bytes into the URL-derived tree", {
    skip_if_not_installed("webfakes")
    bb_with_tempdir({
        res <- bb_rget(web$url("/data/"), level = 1)
        expect_true(isTRUE(res$ok))
        ff <- res$files[[1]]
        expect_equal(nrow(ff), 1L)
        expect_true(all(ff$was_downloaded))
        expect_true(all(file.exists(ff$file)))
        expect_equal(readLines(ff$file[1]),
                     sub("\n$", "", bb_test_payload("/data/README.txt")))
    })
})

test_that("clobber semantics: 0 never asks, 1 honours 304, 2 always fetches", {
    skip_if_not_installed("webfakes")
    bb_with_tempdir({
        url <- web$url("/store/data.nc")
        httr::GET(web$url("/ctl/reset"))
        ## first pass downloads
        r1 <- bb_rget(url, level = 0)
        expect_true(r1$files[[1]]$was_downloaded)
        p <- r1$files[[1]]$file
        expect_equal(readLines(p), "store-content-v1")
        ## remote_time: local mtime should reflect the server Last-Modified
        stamp0 <- as.POSIXct("2020-01-01 00:00:00", tz = "GMT")
        expect_true(abs(as.numeric(difftime(file.info(p)$mtime, stamp0,
                                            units = "secs"))) < 5)
        ## unchanged on server: clobber = 1 re-checks, gets 304, no download
        r2 <- bb_rget(url, level = 0, clobber = 1)
        expect_false(r2$files[[1]]$was_downloaded)
        expect_equal(readLines(p), "store-content-v1")
        ## clobber = 0 does not ask the server at all
        r0 <- bb_rget(url, level = 0, clobber = 0)
        expect_false(r0$files[[1]]$was_downloaded)
        ## server content updated: clobber = 1 picks up the new version
        httr::GET(web$url("/ctl/bump"))
        r3 <- bb_rget(url, level = 0, clobber = 1)
        expect_true(r3$files[[1]]$was_downloaded)
        expect_equal(readLines(p), "store-content-v2")
        ## clobber = 2 re-downloads even though nothing changed
        r4 <- bb_rget(url, level = 0, clobber = 2)
        expect_true(r4$files[[1]]$was_downloaded)
        httr::GET(web$url("/ctl/reset"))
    })
})

test_that("transient 5xx errors are retried with retries > 0", {
    skip_if_not_installed("webfakes")
    bb_with_tempdir({
        url <- web$url("/flaky/unstable.nc")
        ## no retries: a 500 is a failed download (warning, not error)
        httr::GET(web$url("/ctl/flaky?fails=2"))
        expect_warning(r <- bb_rget(url, level = 0, retries = 0),
                       "Error downloading")
        expect_false(r$files[[1]]$was_downloaded)
        ## with retries the transient failures are ridden out
        httr::GET(web$url("/ctl/flaky?fails=2"))
        r <- bb_rget(url, level = 0, retries = 3)
        expect_true(r$files[[1]]$was_downloaded)
        expect_true(file.exists(r$files[[1]]$file))
    })
})

test_that("redirected start URLs rebase relative links correctly", {
    skip_if_not_installed("webfakes")
    bb_with_tempdir({
        res <- bb_rget(web$url("/redirect/"), level = 1, no_host = TRUE)
        expect_true(isTRUE(res$ok))
        ff <- res$files[[1]]
        ## links on the redirected-to page must resolve against /data/,
        ## not against /redirect/
        expect_equal(ff$url, web$url("/data/README.txt"))
        expect_true(file.exists("data/README.txt"))
    })
})

test_that("relative Location headers rebase correctly", {
    skip_if_not_installed("webfakes")
    bb_with_tempdir({
        ## a relative Location (legal per RFC 7231) must still yield an
        ## absolute base for links on the redirected-to page
        res <- bb_rget(web$url("/redirect-rel/"), level = 1, no_host = TRUE)
        expect_true(isTRUE(res$ok))
        ff <- res$files[[1]]
        expect_equal(ff$url, web$url("/data/README.txt"))
        expect_true(all(ff$was_downloaded))
        expect_true(file.exists("data/README.txt"))
    })
})

test_that("multi-hop redirect chains rebase against the final hop", {
    skip_if_not_installed("webfakes")
    bb_with_tempdir({
        res <- bb_rget(web$url("/redirect-chain/"), level = 1, no_host = TRUE)
        expect_true(isTRUE(res$ok))
        ff <- res$files[[1]]
        expect_equal(ff$url, web$url("/data/README.txt"))
        expect_true(file.exists("data/README.txt"))
    })
})

test_that("basic auth: 401 without credentials, success with them", {
    skip_if_not_installed("webfakes")
    bb_with_tempdir({
        ## without credentials the protected index yields no downloads
        r <- bb_rget(web$url("/auth/"), level = 1)
        expect_equal(nrow(r$files[[1]]), 0L)
        ## with credentials the challenge is answered
        r <- bb_rget(web$url("/auth/"), level = 1,
                     user = bb_test_user, password = bb_test_password)
        ff <- r$files[[1]]
        expect_equal(nrow(ff), 1L)
        expect_true(all(ff$was_downloaded))
        expect_true(all(file.exists(ff$file)))
        expect_equal(readLines(ff$file[1]),
                     sub("\n$", "", bb_test_payload("/auth/secret.nc")))
    })
})

context("bb_sync offline: end-to-end against the local server")

make_test_source <- function() {
    bb_source(id = "bbtest-mini-sst",
              name = "Test mini SST collection",
              description = "Hermetic test data source",
              doc_url = web$url("/data/"),
              citation = "test fixture, not for citation",
              license = "MIT",
              source_url = web$url("/data/"),
              method = list("bb_handler_rget", level = 2,
                            accept_download = "\\.nc$",
                            reject_download = "prelim"))
}

test_that("bb_sync dry_run enumerates but writes nothing", {
    skip_if_not_installed("webfakes")
    root <- tempfile("bbsyncdry")
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    cf <- bb_add(bb_config(local_file_root = root), make_test_source())
    st <- bb_sync(cf, create_root = TRUE, dry_run = TRUE,
                  confirm_downloads_larger_than = NULL)
    expect_true(all(st$status))
    expect_equal(nrow(st$files[[1]]), 3L)
    ## nothing on disk beyond the (created) root itself
    expect_equal(length(dir(root, recursive = TRUE)), 0L)
})

test_that("bb_sync downloads, is idempotent, and reports per-file notes", {
    skip_if_not_installed("webfakes")
    root <- tempfile("bbsync")
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    cf <- bb_add(bb_config(local_file_root = root), make_test_source())
    st <- bb_sync(cf, create_root = TRUE,
                  confirm_downloads_larger_than = NULL)
    expect_true(all(st$status))
    ff <- st$files[[1]]
    expect_equal(nrow(ff), 3L)
    expect_true(all(ff$note == "downloaded"))
    expect_true(all(file.exists(ff$file)))
    expect_true(all(grepl(root, ff$file, fixed = TRUE)))
    ## second sync: server unchanged, conditional GETs come back 304 and
    ## nothing is re-downloaded. NOTE: the bb_sync documentation says this
    ## note value is "local copy" but the implementation (sync.R, note
    ## assignment) writes "existing copy"; this test pins the actual
    ## behaviour, and the doc/code mismatch should be resolved one way or
    ## the other
    st2 <- bb_sync(cf, confirm_downloads_larger_than = NULL)
    expect_true(all(st2$status))
    expect_true(all(st2$files[[1]]$note == "existing copy"))
    ## and the files themselves are untouched
    expect_true(all(file.exists(st2$files[[1]]$file)))
})
