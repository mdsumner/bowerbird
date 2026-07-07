context("bb_rget offline: parallel downloads")

web <- if (requireNamespace("webfakes", quietly = TRUE)) {
    webfakes::local_app_process(bb_test_app())
} else {
    NULL
}

## download /data/ at level 2 and return a canonical summary
grab <- function(...) {
    r <- bb_rget(web$url("/data/"), level = 2, no_host = TRUE, ...)
    expect_true(isTRUE(r$ok))
    ff <- r$files[[1]][order(r$files[[1]]$url), ]
    list(urls = ff$url, files = ff$file, was_downloaded = ff$was_downloaded,
         content = lapply(ff$file, function(f) if (file.exists(f)) readLines(f) else NA))
}

test_that("parallel downloads produce results identical to sequential", {
    skip_if_not_installed("webfakes")
    seq_out <- bb_with_tempdir(grab())
    par_out <- bb_with_tempdir(grab(parallel_downloads = 4))
    expect_true(all(seq_out$was_downloaded))
    expect_identical(seq_out, par_out)
})

test_that("clobber semantics are preserved under parallel downloads", {
    skip_if_not_installed("webfakes")
    bb_with_tempdir({
        r1 <- grab(parallel_downloads = 4)
        expect_true(all(r1$was_downloaded))
        ## second pass, clobber = 1: nothing changed on the server, so
        ## conditional requests are made and nothing is re-downloaded
        r2 <- grab(parallel_downloads = 4, clobber = 1)
        expect_false(any(r2$was_downloaded))
        expect_identical(r1$content, r2$content)
        ## clobber = 0: skip existing files without asking the server
        r0 <- grab(parallel_downloads = 4, clobber = 0)
        expect_false(any(r0$was_downloaded))
        ## clobber = 2: re-download everything unconditionally
        r3 <- grab(parallel_downloads = 4, clobber = 2)
        expect_true(all(r3$was_downloaded))
        expect_identical(r1$content, r3$content)
    })
})

test_that("server-side updates are picked up under parallel clobber = 1", {
    skip_if_not_installed("webfakes")
    bb_with_tempdir({
        url <- web$url("/store/data.nc")
        httr::GET(web$url("/ctl/reset"))
        r1 <- bb_rget(url, level = 0, parallel_downloads = 2)
        expect_true(r1$files[[1]]$was_downloaded)
        p <- r1$files[[1]]$file
        expect_equal(readLines(p), "store-content-v1")
        ## unchanged: conditional request, no download
        r2 <- bb_rget(url, level = 0, parallel_downloads = 2, clobber = 1)
        expect_false(r2$files[[1]]$was_downloaded)
        ## bumped on the server: picked up, and remote_time applied
        httr::GET(web$url("/ctl/bump"))
        r3 <- bb_rget(url, level = 0, parallel_downloads = 2, clobber = 1)
        expect_true(r3$files[[1]]$was_downloaded)
        expect_equal(readLines(p), "store-content-v2")
        stamp1 <- as.POSIXct("2021-06-15 12:00:00", tz = "GMT")
        expect_true(abs(as.numeric(difftime(file.info(p)$mtime, stamp1,
                                            units = "secs"))) < 5)
        httr::GET(web$url("/ctl/reset"))
    })
})

test_that("transient errors are retried per-file within the pool", {
    skip_if_not_installed("webfakes")
    bb_with_tempdir({
        ## a mixed batch: one flaky file (2 transient failures) and one
        ## static file, fetched concurrently; both must succeed
        httr::GET(web$url("/ctl/flaky?fails=2"))
        r <- bb_rget(c(web$url("/flaky/unstable.nc"),
                       web$url("/data/README.txt")),
                     level = 0, parallel_downloads = 2, retries = 3,
                     no_host = TRUE)
        expect_true(isTRUE(r$ok))
        ff <- r$files[[1]]
        expect_equal(nrow(ff), 2L)
        expect_true(all(ff$was_downloaded))
        expect_true(all(file.exists(ff$file)))
    })
})

test_that("exhausted retries and permanent errors warn (or stop)", {
    skip_if_not_installed("webfakes")
    bb_with_tempdir({
        ## more transient failures than retries: warning, not error
        httr::GET(web$url("/ctl/flaky?fails=10"))
        expect_warning(r <- bb_rget(web$url("/flaky/unstable.nc"), level = 0,
                                    parallel_downloads = 2, retries = 1),
                       "Error downloading")
        expect_false(r$files[[1]]$was_downloaded)
        httr::GET(web$url("/ctl/flaky?fails=0"))
        ## a permanent 404 warns without retrying
        expect_warning(r <- bb_rget(web$url("/gone/missing.nc"), level = 0,
                                    parallel_downloads = 2),
                       "Error downloading")
        expect_false(r$files[[1]]$was_downloaded)
        ## and stop_on_download_error escalates: bb_rget catches the
        ## error and reports it via ok = FALSE and message, identically
        ## to the sequential path
        r <- suppressWarnings(
            bb_rget(web$url("/gone/missing.nc"), level = 0,
                    parallel_downloads = 2, stop_on_download_error = TRUE))
        expect_false(isTRUE(r$ok))
        expect_match(r$message, "Error downloading")
    })
})

test_that("parallel_downloads flows through a bb_source method definition", {
    skip_if_not_installed("webfakes")
    root <- tempfile("bbsyncpar")
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    src <- bb_source(id = "bbtest-mini-sst-par",
                     name = "Test mini SST collection (parallel)",
                     description = "Hermetic test data source",
                     doc_url = web$url("/data/"),
                     citation = "test fixture, not for citation",
                     license = "MIT",
                     source_url = web$url("/data/"),
                     method = list("bb_handler_rget", level = 2,
                                   accept_download = "\\.nc$",
                                   reject_download = "prelim",
                                   parallel_downloads = 4))
    cf <- bb_add(bb_config(local_file_root = root), src)
    st <- bb_sync(cf, create_root = TRUE,
                  confirm_downloads_larger_than = NULL)
    expect_true(all(st$status))
    ff <- st$files[[1]]
    expect_equal(nrow(ff), 3L)
    expect_true(all(ff$note == "downloaded"))
    expect_true(all(file.exists(ff$file)))
    ## and idempotent on a second pass
    st2 <- bb_sync(cf, confirm_downloads_larger_than = NULL)
    expect_true(all(st2$files[[1]]$note == "existing copy"))
})

test_that("large queues do not exhaust R's connection table", {
    skip_if_not_installed("webfakes")
    ## R allows at most 128 simultaneously open connections; a queue
    ## much larger than that must be transferred with only
    ## parallel_downloads connections open at a time (refill from
    ## completion callbacks, not add-everything-up-front)
    bb_with_tempdir({
        n_base <- nrow(showConnections())
        urls <- vapply(1:200, function(i) web$url(sprintf("/many/f%04d.nc", i)), "")
        r <- bb_rget(urls, level = 0, parallel_downloads = 8, no_host = TRUE)
        expect_true(isTRUE(r$ok))
        ff <- r$files[[1]]
        expect_equal(nrow(ff), 200L)
        expect_true(all(ff$was_downloaded))
        expect_true(all(file.exists(ff$file)))
        ## spot-check content integrity at scale
        expect_equal(readLines(ff$file[grepl("f0137", ff$file)]),
                     sub("\n$", "", bb_test_payload("/many/f0137.nc")))
        ## no connections leaked
        expect_equal(nrow(showConnections()), n_base)
    })
})

test_that("wait > 0 falls back to sequential, dry_run stays dry", {
    skip_if_not_installed("webfakes")
    bb_with_tempdir({
        ## politeness beats concurrency: correctness is unchanged
        r <- bb_rget(web$url("/data/"), level = 1, no_host = TRUE,
                     parallel_downloads = 4, wait = 0.1)
        expect_true(all(r$files[[1]]$was_downloaded))
        expect_true(file.exists("data/README.txt"))
    })
    bb_with_tempdir({
        ## dry_run with parallel_downloads enumerates but writes nothing
        r <- bb_rget(web$url("/data/"), level = 2, no_host = TRUE,
                     parallel_downloads = 4, dry_run = TRUE)
        expect_true(isTRUE(r$ok))
        expect_equal(nrow(r$files[[1]]), 5L)
        expect_false(any(r$files[[1]]$was_downloaded))
        expect_equal(length(dir(recursive = TRUE)), 0L)
    })
})
