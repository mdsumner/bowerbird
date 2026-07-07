context("S3 offline: paws-based source and target paths")

## two local servers: the web data site (a download source) and an
## S3-compatible mock (used as both an upload target and a bucket source)
web <- if (requireNamespace("webfakes", quietly = TRUE)) {
    webfakes::local_app_process(bb_test_app())
} else {
    NULL
}
s3web <- if (requireNamespace("webfakes", quietly = TRUE)) {
    webfakes::local_app_process(bb_s3_app())
} else {
    NULL
}

## s3_args pointing at the mock, in the same form a user would supply
## for any custom (non-AWS) endpoint
s3_endpoint_args <- function() {
    u <- httr::parse_url(s3web$url("/"))
    list(base_url = paste0(u$hostname, ":", u$port), region = "", use_https = FALSE,
         anonymous = TRUE)
}

test_that("legacy bucket-in-region workaround pattern is translated", {
    skip_if_not_installed("webfakes")
    skip_if_not_installed("paws.storage")
    cl <- bb_internal("paws_s3_client")(list(bucket = "", region = "silo-open-data.s3",
                                             base_url = "amazonaws.com"))
    expect_equal(cl$bucket, "silo-open-data")
})

test_that("get_aws_s3_url composition is unchanged (compatibility pin)", {
    gu <- bb_internal("get_aws_s3_url")
    expect_equal(gu(bucket = "b", region = "", base_url = "host:1234",
                    path = "/k/f.nc", use_https = FALSE),
                 "http://host:1234/b/k/f.nc")
})

test_that("aws_list_objects checks, creates, paginates, and caps", {
    skip_if_not_installed("webfakes")
    skip_if_not_installed("paws.storage")
    ## aws_list_objects is not exported: resolve it whether the package
    ## is properly loaded or its sources have been sourced directly
    aws_list_objects <- bb_internal("aws_list_objects")
    args <- c(list(bucket = "listbkt"), s3_endpoint_args())
    ## bucket does not exist and create is FALSE
    expect_error(aws_list_objects(args, create = FALSE), "bucket does not exist")
    ## create on demand; empty listing
    bx <- aws_list_objects(args, create = TRUE)
    expect_equal(nrow(bx), 0L)
    ## seed objects directly via paws, more than one mock page (3)
    cl <- bb_internal("paws_s3_client")(args)
    for (i in 1:7) cl$svc$put_object(Bucket = "listbkt",
                                     Key = sprintf("pfx/f%02d.nc", i),
                                     Body = charToRaw(paste0("c", i)))
    cl$svc$put_object(Bucket = "listbkt", Key = "other/x.nc", Body = charToRaw("x"))
    ## prefix filter plus pagination across mock pages
    bx <- aws_list_objects(c(args, list(prefix = "pfx/")), create = FALSE)
    expect_equal(nrow(bx), 7L)
    expect_true(inherits(bx$LastModified, "POSIXct"))
    ## the max cap is honoured
    bx2 <- aws_list_objects(c(args, list(prefix = "pfx/", max = 4)), create = FALSE)
    expect_equal(nrow(bx2), 4L)
})

test_that("bb_rget downloads a web source into an s3 target", {
    skip_if_not_installed("webfakes")
    skip_if_not_installed("paws.storage")
    tgt <- c(list(bucket = "tgtbkt"), s3_endpoint_args())
    r <- bb_rget(web$url("/data/"), level = 2, accept_download = "\\.nc$",
                 reject_download = "prelim", target_s3_args = tgt)
    expect_true(isTRUE(r$ok))
    ff <- r$files[[1]]
    expect_equal(nrow(ff), 3L)
    expect_true(all(ff$was_downloaded))
    ## the file column holds URLs into the s3 target
    expect_true(all(grepl("^http://", ff$file)))
    expect_true(all(grepl("tgtbkt", ff$file)))
    ## the objects landed in the bucket with the right bytes
    cl <- bb_internal("paws_s3_client")(tgt)
    keys <- bb_internal("paws_list_keys")(cl)$Key
    expect_equal(length(keys), 3L)
    k <- grep("19970101", keys, value = TRUE)
    g <- cl$svc$get_object(Bucket = "tgtbkt", Key = k)
    expect_equal(rawToChar(g$Body), bb_test_payload("/data/1997/sst_19970101.nc"))
    ## second run, clobber = 1: source files are unchanged, so the
    ## conditional requests short-circuit and nothing is re-uploaded
    r2 <- bb_rget(web$url("/data/"), level = 2, accept_download = "\\.nc$",
                  reject_download = "prelim", target_s3_args = tgt, clobber = 1)
    expect_true(isTRUE(r2$ok))
    expect_false(any(r2$files[[1]]$was_downloaded))
})

test_that("bb_handler_aws_s3 syncs a bucket source to local files", {
    skip_if_not_installed("webfakes")
    skip_if_not_installed("paws.storage")
    ## seed a source bucket with more objects than one mock page, plus
    ## one file that the accept_download filter should exclude
    ep <- s3_endpoint_args()
    srcargs <- c(list(bucket = "srcbkt"), ep)
    cl <- bb_internal("paws_s3_client")(srcargs)
    cl$svc$create_bucket(Bucket = "srcbkt")
    for (i in 1:5) cl$svc$put_object(Bucket = "srcbkt",
                                     Key = sprintf("monthly/rain_%d.nc", 2000 + i),
                                     Body = charToRaw(paste0("rain-", i)))
    cl$svc$put_object(Bucket = "srcbkt", Key = "monthly/readme.txt",
                      Body = charToRaw("readme"))
    root <- tempfile("bbs3src")
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    src <- bb_source(id = "s3-mock-src", name = "S3 mock source",
                     description = "Hermetic S3 source",
                     doc_url = "http://example.invalid/",
                     citation = "test fixture, not for citation",
                     license = "MIT",
                     method = list("bb_handler_aws_s3", bucket = "srcbkt",
                                   base_url = ep$base_url, region = "",
                                   use_https = FALSE, prefix = "monthly/",
                                   accept_download = "\\.nc$"))
    cf <- bb_add(bb_config(local_file_root = root), src)
    st <- bb_sync(cf, create_root = TRUE, confirm_downloads_larger_than = NULL)
    expect_true(all(st$status))
    ff <- st$files[[1]]
    expect_equal(nrow(ff), 5L)
    expect_true(all(file.exists(ff$file)))
    expect_true(all(grepl("\\.nc$", ff$file)))
    f2003 <- ff$file[grepl("rain_2003", ff$file)]
    ## byte-exact comparison (the seeded object has no trailing newline,
    ## so readLines would warn; raw comparison is stricter anyway)
    expect_identical(readBin(f2003, "raw", n = file.size(f2003)),
                     charToRaw("rain-3"))
})
