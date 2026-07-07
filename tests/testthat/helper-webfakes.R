## Hermetic test server for bowerbird's offline tests
##
## This file defines a webfakes application that emulates a small,
## fully controlled "data provider" website, so that the core bb_rget
## semantics (spidering, filtering, clobber behaviour, retries,
## redirects, authentication) can be tested without any external
## network access.
##
## Site layout served by bb_test_app():
##
##   /data/                  HTML index: README.txt, 1997/, 1998/, notes.html
##   /data/README.txt        small text file
##   /data/1997/             HTML index: sst_19970101.nc, sst_19970102.nc,
##                           prelim_19970103.nc, deeper/
##   /data/1997/deeper/      HTML index: sst_deep.nc
##   /data/1998/             HTML index: sst_19980101.nc
##   /data/notes.html        links to /elsewhere/extra.nc (outside the /data/
##                           tree, for no_parent tests) and a duplicate link
##                           to 1997/sst_19970101.nc
##   /elsewhere/extra.nc     a file outside the /data/ tree
##   /redirect/              302 to /data/ (absolute Location header)
##   /auth/                  basic-auth-protected index: secret.nc
##   /auth/secret.nc         basic-auth-protected file
##   /flaky/unstable.nc      returns 500 for the first N requests, then 200
##   /store/data.nc          stateful file with Last-Modified and
##                           If-Modified-Since (304) support
##
## Control endpoints (test plumbing, not part of the emulated site):
##
##   /ctl/flaky?fails=N      set the flaky route to fail N more times
##   /ctl/bump               update /store/data.nc content and Last-Modified
##   /ctl/reset              reset /store/data.nc to its original state

bb_test_user <- "user"
bb_test_password <- "passwd"

## the exact body served for a given path, so tests can assert content
bb_test_payload <- function(path) paste0("payload-of:", path, "\n")

## RFC 7231 IMF-fixdate formatting/parsing, with a locale guard so that
## month/day names are always English regardless of the session locale
bb_http_date <- function(t) {
    lct <- Sys.getlocale("LC_TIME")
    on.exit(try(Sys.setlocale("LC_TIME", lct), silent = TRUE), add = TRUE)
    try(Sys.setlocale("LC_TIME", "C"), silent = TRUE)
    format(t, "%a, %d %b %Y %H:%M:%S GMT", tz = "GMT")
}

bb_parse_http_date <- function(x) {
    lct <- Sys.getlocale("LC_TIME")
    on.exit(try(Sys.setlocale("LC_TIME", lct), silent = TRUE), add = TRUE)
    try(Sys.setlocale("LC_TIME", "C"), silent = TRUE)
    as.POSIXct(strptime(x, "%a, %d %b %Y %H:%M:%S", tz = "GMT"))
}

## resolve an internal (non-exported) bowerbird function whether the
## package is loaded normally (R CMD check) or its sources have been
## sourced directly during development
bb_internal <- function(name) {
    if ("bowerbird" %in% loadedNamespaces()) {
        get(name, envir = asNamespace("bowerbird"))
    } else {
        get(name)
    }
}

## evaluate expr with a temporary directory as the working directory
## (bb_rget writes relative to the working directory); the directory is
## removed afterwards
bb_with_tempdir <- function(expr) {
    d <- tempfile("bbtest")
    dir.create(d)
    owd <- setwd(d)
    on.exit({ setwd(owd); unlink(d, recursive = TRUE) }, add = TRUE)
    expr
}

bb_test_app <- function() {
    app <- webfakes::new_app()

    ## IMPORTANT: the app runs in a subprocess, and handler closures are
    ## serialized along with this function's evaluation frame but NOT
    ## with the global environment. Anything a handler needs must
    ## therefore be captured here as a local binding (or live in a
    ## package namespace).
    payload <- bb_test_payload
    http_date <- bb_http_date
    parse_http_date <- bb_parse_http_date
    expected_auth <- paste("Basic", jsonlite::base64_enc(
        charToRaw(paste0(bb_test_user, ":", bb_test_password))))

    ## fixed timestamps used by the emulated site
    app$locals$t0 <- as.POSIXct("2020-01-01 00:00:00", tz = "GMT")
    app$locals$t1 <- as.POSIXct("2021-06-15 12:00:00", tz = "GMT")
    app$locals$store_stamp <- app$locals$t0
    app$locals$store_content <- "store-content-v1\n"
    app$locals$flaky_remaining <- 0L

    html_index <- function(res, hrefs) {
        links <- paste0(sprintf("<a href=\"%s\">%s</a>", hrefs, hrefs),
                        collapse = "\n")
        res$set_type("text/html")$send(
            paste0("<html><body>\n", links, "\n</body></html>"))
    }

    send_payload <- function(req, res, stamp = req$app$locals$t0) {
        res$set_type("application/octet-stream")
        res$set_header("Last-Modified", http_date(stamp))
        res$send(payload(req$path))
    }

    ## --- control endpoints ------------------------------------------------
    app$get("/ctl/flaky", function(req, res) {
        n <- suppressWarnings(as.integer(req$query$fails))
        if (is.na(n)) n <- 0L
        req$app$locals$flaky_remaining <- n
        res$send("ok")
    })
    app$get("/ctl/bump", function(req, res) {
        req$app$locals$store_stamp <- req$app$locals$t1
        req$app$locals$store_content <- "store-content-v2\n"
        res$send("ok")
    })
    app$get("/ctl/reset", function(req, res) {
        req$app$locals$store_stamp <- req$app$locals$t0
        req$app$locals$store_content <- "store-content-v1\n"
        res$send("ok")
    })

    ## --- stateful file with conditional GET support ------------------------
    app$get("/store/data.nc", function(req, res) {
        stamp <- req$app$locals$store_stamp
        ims <- req$get_header("If-Modified-Since")
        if (!is.null(ims)) {
            ims_t <- parse_http_date(ims)
            if (!is.na(ims_t) && stamp <= ims_t) {
                res$set_status(304L)
                res$set_header("Last-Modified", http_date(stamp))
                return(res$send(""))
            }
        }
        res$set_type("application/octet-stream")
        res$set_header("Last-Modified", http_date(stamp))
        res$send(req$app$locals$store_content)
    })

    ## --- flaky file: 500 for the first N requests --------------------------
    app$get("/flaky/unstable.nc", function(req, res) {
        if (req$app$locals$flaky_remaining > 0L) {
            req$app$locals$flaky_remaining <-
                req$app$locals$flaky_remaining - 1L
            res$set_status(500L)
            return(res$send("server having a moment"))
        }
        send_payload(req, res)
    })

    ## --- redirect entry points ----------------------------------------------
    app$get("/redirect/", function(req, res) {
        host <- req$get_header("Host")
        res$set_status(302L)
        res$set_header("Location", paste0("http://", host, "/data/"))
        res$send("")
    })
    ## relative Location header: legal per RFC 7231, resolved by curl
    app$get("/redirect-rel/", function(req, res) {
        res$set_status(302L)
        res$set_header("Location", "/data/")
        res$send("")
    })
    ## two-hop chain: /redirect-chain/ -> /redirect/ -> /data/
    app$get("/redirect-chain/", function(req, res) {
        host <- req$get_header("Host")
        res$set_status(302L)
        res$set_header("Location", paste0("http://", host, "/redirect/"))
        res$send("")
    })

    ## --- basic-auth-protected subtree ---------------------------------------
    authorized <- function(req, res) {
        auth <- req$get_header("Authorization")
        if (is.null(auth) || !identical(auth, expected_auth)) {
            res$set_status(401L)
            res$set_header("WWW-Authenticate",
                           "Basic realm=\"bowerbird test\"")
            res$send("unauthorized")
            return(FALSE)
        }
        TRUE
    }
    app$get("/auth/", function(req, res) {
        if (!authorized(req, res)) return(invisible(NULL))
        html_index(res, "secret.nc")
    })
    app$get("/auth/secret.nc", function(req, res) {
        if (!authorized(req, res)) return(invisible(NULL))
        send_payload(req, res)
    })

    ## --- the emulated data site ---------------------------------------------
    app$get("/data/", function(req, res) {
        html_index(res, c("README.txt", "1997/", "1998/", "notes.html"))
    })
    app$get("/data/1997/", function(req, res) {
        html_index(res, c("sst_19970101.nc", "sst_19970102.nc",
                          "prelim_19970103.nc", "deeper/"))
    })
    app$get("/data/1997/deeper/", function(req, res) {
        html_index(res, "sst_deep.nc")
    })
    app$get("/data/1998/", function(req, res) {
        html_index(res, "sst_19980101.nc")
    })
    app$get("/data/notes.html", function(req, res) {
        html_index(res, c("/elsewhere/extra.nc", "1997/sst_19970101.nc"))
    })

    ## a path that always 404s (the generic handler below would
    ## otherwise serve any .nc path, so permanent-error tests need this)
    app$get(webfakes::new_regexp("^/gone/"), function(req, res) {
        res$set_status(404L)
        res$send("not found")
    })

    ## generic handler for any remaining files on the emulated site
    app$get(webfakes::new_regexp("[.](nc|txt)$"), function(req, res) {
        send_payload(req, res)
    })

    app
}
