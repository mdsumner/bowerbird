context("bb_rget offline: spidering and filtering")

## all tests in this file run against a local webfakes server; no
## external network access is required
web <- if (requireNamespace("webfakes", quietly = TRUE)) {
    webfakes::local_app_process(bb_test_app())
} else {
    NULL
}

## run bb_rget as a dry run and return the sorted, host-stripped
## relative paths of the URLs it selected for download
spider_urls <- function(...) {
    res <- bb_rget(..., dry_run = TRUE)
    expect_true(isTRUE(res$ok))
    sort(sub("^https?://[^/]+/", "", res$files[[1]]$url))
}

test_that("recursion level controls which pages contribute downloads", {
    skip_if_not_installed("webfakes")
    base <- web$url("/data/")
    ## level 0: no spidering, and the start URL is not itself a download
    expect_equal(spider_urls(base, level = 0), character(0))
    ## level 1: files linked from the start page only
    expect_equal(spider_urls(base, level = 1), "data/README.txt")
    ## level 2: also files linked from pages one level down
    expect_equal(spider_urls(base, level = 2),
                 c("data/1997/prelim_19970103.nc",
                   "data/1997/sst_19970101.nc",
                   "data/1997/sst_19970102.nc",
                   "data/1998/sst_19980101.nc",
                   "data/README.txt"))
    ## level 3: descends into deeper/
    expect_true("data/1997/deeper/sst_deep.nc" %in%
                spider_urls(base, level = 3))
})

test_that("accept/reject download filters compose as documented", {
    skip_if_not_installed("webfakes")
    base <- web$url("/data/")
    ## restrict to .nc only: README is excluded
    expect_equal(spider_urls(base, level = 2, accept_download = "\\.nc$"),
                 c("data/1997/prelim_19970103.nc",
                   "data/1997/sst_19970101.nc",
                   "data/1997/sst_19970102.nc",
                   "data/1998/sst_19980101.nc"))
    ## reject_download prunes matching candidates
    expect_equal(spider_urls(base, level = 2, accept_download = "\\.nc$",
                             reject_download = "prelim"),
                 c("data/1997/sst_19970101.nc",
                   "data/1997/sst_19970102.nc",
                   "data/1998/sst_19980101.nc"))
    ## accept_download_extra adds to, rather than replaces, the accept set
    expect_equal(spider_urls(base, level = 2, accept_download = "\\.nc$",
                             accept_download_extra = "README\\.txt$"),
                 c("data/1997/prelim_19970103.nc",
                   "data/1997/sst_19970101.nc",
                   "data/1997/sst_19970102.nc",
                   "data/1998/sst_19980101.nc",
                   "data/README.txt"))
    ## reject_follow prunes the spidering process, not the download set:
    ## the 1997/ index page is never visited, but a direct link to one of
    ## its files from notes.html is still a legitimate download candidate
    expect_equal(spider_urls(base, level = 2, reject_follow = "1997"),
                 c("data/1997/sst_19970101.nc",
                   "data/1998/sst_19980101.nc",
                   "data/README.txt"))
})

test_that("accept_download as a function (TRUE/FALSE/NA contract)", {
    skip_if_not_installed("webfakes")
    base <- web$url("/data/")
    ## NA marks a non-download (followable) link, TRUE downloads,
    ## FALSE is a download link that is not wanted
    f <- function(u) {
        out <- rep(NA, length(u))
        isfile <- grepl("\\.(nc|txt)$", u)
        out[isfile] <- grepl("1998", u[isfile])
        out
    }
    expect_equal(spider_urls(base, level = 2, accept_download = f),
                 "data/1998/sst_19980101.nc")
})

test_that("no_parent_download controls out-of-tree downloads", {
    skip_if_not_installed("webfakes")
    base <- web$url("/data/")
    ## by default a link from notes.html to /elsewhere/ is outside the
    ## tree rooted at the start URL, so it is not downloaded
    expect_false(any(grepl("elsewhere", spider_urls(base, level = 2))))
    ## relaxing no_parent_download allows the download, while spidering
    ## itself still cannot ascend out of the tree
    expect_true("elsewhere/extra.nc" %in%
                spider_urls(base, level = 2, no_parent_download = FALSE))
})

test_that("dry_run enumerates intended paths but does not touch disk", {
    skip_if_not_installed("webfakes")
    base <- web$url("/data/")
    bb_with_tempdir({
        res <- bb_rget(base, level = 1, dry_run = TRUE)
        expect_true(isTRUE(res$ok))
        ff <- res$files[[1]]
        expect_equal(nrow(ff), 1L)
        expect_false(any(ff$was_downloaded))
        ## the local path is populated (host+port directory convention)
        expect_match(ff$file, "^127\\.0\\.0\\.1\\+[0-9]+/data/README\\.txt$")
        ## but nothing has been written
        expect_false(any(file.exists(ff$file)))
        expect_equal(length(dir(recursive = TRUE)), 0L)
    })
})

test_that("directory_from_url derives local paths as documented", {
    dfu <- bb_internal("directory_from_url")
    expect_equal(dfu("http://some.where:8080/a/b/c.nc"), "some.where+8080/a/b/")
    expect_equal(dfu("http://some.where/a/b/c.nc", no_host = TRUE), "a/b/")
    expect_equal(dfu("http://some.where/a/b/c.nc", cut_dirs = 1), "some.where/b/")
    expect_equal(dfu("http://some.where/a/b/c.nc", no_host = TRUE, cut_dirs = 1),
                 "b/")
})
