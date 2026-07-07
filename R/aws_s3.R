#' Handler for public AWS S3 data sources
#'
#' This is a handler function to be used with AWS S3 data providers. This function is not intended to be called directly, but rather is specified as a \code{method} option in \code{\link{bb_source}}. Note that this currently only works with public data sources that are accessible without an S3 key.
#' The method arguments accepted by \code{bb_handler_aws_s3} are currently:
#' \itemize{
#'   \item "bucket" string: name of the bucket (defaults to "")
#'   \item "base_url" string: the S3 endpoint host (e.g. "s3.amazonaws.com" for AWS, or a custom endpoint such as "projects.pawsey.org.au")
#'   \item "region" string: the S3 region; for non-AWS endpoints this is prepended to the base_url if non-empty
#'   \item "use_https" logical: if TRUE (the default), use https for S3 requests
#'   \item "prefix" string: only keys in the bucket that begin with the specified prefix will be processed
#'   \item "anonymous" logical: if TRUE, make unsigned (anonymous) requests; if FALSE, require the standard credential chain to resolve; if not given, credentials are used when they can be resolved and requests are anonymous otherwise
#'   \item and other parameters passed to the \code{\link{bb_rget}} function, including "accept_download", "accept_download_extra", "reject_download"
#' }
#' Note that the "prefix", "accept_download", "accept_download_extra", "reject_download" parameters can be used to restrict which files are downloaded from the bucket.
#'
#' @param ... : parameters, see Description
#'
#' @return A tibble with columns \code{ok}, \code{files}, \code{message}
#' @examples
#' \dontrun{
#'   ## an example AWS S3 data source
#'   src <- bb_source(
#'            name = "SILO climate data",
#'            id = "silo-open-data",
#'            description = "Australian climate data from 1889 to yesterday.
#'                           This source includes a single example monthly rainfall data file.
#'                           Adjust the 'accept_download' parameter to change this.",
#'            doc_url = "https://www.longpaddock.qld.gov.au/silo/gridded-data/",
#'            citation = "SILO datasets are constructed by the Queensland Government using
#'                        observational data provided by the Australian Bureau of Meteorology
#'                        and are available under the Creative Commons Attribution 4.0 license",
#'            license = "CC-BY 4.0",
#'            method = list("bb_handler_aws_s3", region = "silo-open-data.s3",
#'                          base_url = "amazonaws.com", prefix = "Official/annual/monthly_rain/",
#'                          accept_download = "2005\\.monthly_rain\\.nc$"),
#'            comment = "The unusual specification of region and base_url is a legacy
#'                       workaround pattern that is still recognised, see the package NEWS",
#'            postprocess = NULL,
#'            collection_size = 0.02,
#'            data_group = "Climate")
#'    temp_root <- tempdir()
#'    status <- bb_get(src, local_file_root = temp_root, verbose = TRUE)
#' }
#'
#' @export
bb_handler_aws_s3 <- function(...) {
    bb_handler_aws_s3_inner(...)
}

# @param config bb_config: a bowerbird configuration (as returned by \code{bb_config}) with a single data source
# @param verbose logical: if TRUE, provide additional progress output
# @param local_dir_only logical: if TRUE, just return the local directory into which files from this data source would be saved
#
# @return TRUE on success or the directory name if local_dir_only is TRUE
bb_handler_aws_s3_inner <- function(config, verbose = FALSE, local_dir_only = FALSE, ...) {

    assert_that(is(config, "bb_config"))
    assert_that(nrow(bb_data_sources(config)) == 1)
    assert_that(is.flag(verbose), !is.na(verbose))
    assert_that(is.flag(local_dir_only), !is.na(local_dir_only))

    myargs <- list(...)
    if (is.null(myargs[["accept_download"]])) myargs$accept_download <- bowerbird::bb_rget_default_downloads()

    s3args <- myargs
    if (is.null(s3args$bucket)) s3args$bucket <- ""
    ##if (!"max" %in% names(s3args)) s3args$max <- 1000L
    ## args to pass to all s3HTTP calls
    s3HTTP_args <- s3args[intersect(names(s3args), c("bucket", "base_url", "region", "use_https", "anonymous", "key", "secret"))]
    ## "key" and "secret" could go here but aren't (yet) propagated into the rget calls below
    if (local_dir_only) {
        this_url <- file.path(do.call(get_aws_s3_url, c(list(path = paste0("/", s3args$prefix)), s3HTTP_args)), "dummy")
        config$data_sources <- bb_modify_source(config$data_sources, method = list("bb_rget"), source_url = this_url)
        return(bb_handler_rget(config, verbose = verbose, local_dir_only = TRUE))
    }

    ## get list of objects in bucket that match our specs
    if (!is.null(myargs$bucketlist_json)) warning("the `bucketlist_json` parameter has been replaced by `bucket_browser_url`, ignoring")
    if (is.null(myargs$bucket_browser_url)) {
        ## TODO handle multiple buckets (in s3HTTP_args)
        ## list the bucket contents (anonymously, unless credentials are
        ## discoverable); note that unlike the s3 target path we do not
        ## head_bucket first, because some public buckets permit listing
        ## but not HEAD
        client <- paws_s3_client(s3HTTP_args)
        bx <- paws_list_keys(client, prefix = s3args$prefix, max = s3args$max)
        all_urls <- vapply(bx$Key, function(z) do.call(get_aws_s3_url, c(list(path = paste0("/", z)), s3HTTP_args)), FUN.VALUE = "", USE.NAMES = FALSE)
        ## haven't tried or tested sources with hierarchical structure
    } else {
        ## for providers that don't support bucket indexing
        all_urls <- unlist(lapply(seq_along(myargs$bucket_browser_url), function(bi) s3_faux_bucket_list(bucket_browser_url = myargs$bucket_browser_url[bi], bucket = s3args$bucket[bi], prefix = s3args$prefix, s3HTTP_args = s3HTTP_args)))
    }
    ## apply accept_download etc filters
    idx <- rep(TRUE, length(all_urls))
    if (!is.null(myargs[["accept_download"]]) && length(myargs[["accept_download"]]) > 0) {
        idx <- vapply(all_urls, function(this_url) {
            all(vapply(myargs[["accept_download"]], function(rgx) grepl(rgx, this_url), FUN.VALUE = TRUE))
        }, FUN.VALUE = TRUE)
    }
    if (!is.null(myargs[["accept_download_extra"]]) && length(myargs[["accept_download_extra"]]) > 0) {
        idx <- idx | vapply(all_urls, function(this_url) {
            all(vapply(myargs[["accept_download_extra"]], function(rgx) grepl(rgx, this_url), FUN.VALUE = TRUE))
        }, FUN.VALUE = TRUE)
    }
    all_urls <- all_urls[idx]
    if (!is.null(myargs[["reject_download"]]) && length(myargs[["reject_download"]]) > 0) {
        idx <- vapply(all_urls, function(this_url) {
            !any(vapply(myargs[["reject_download"]], function(rgx) grepl(rgx, this_url), FUN.VALUE = TRUE))
        }, FUN.VALUE = TRUE)
        all_urls <- all_urls[idx]
    }
    ## for aadc sources, we need to force local file names, otherwise they are named with the ?prefix=... nonsense
    ## (hierarchical sources should look like e.g.  https://data.aad.gov.au/dataset/UUID//object/download?prefix=multi/level/structure/file.xyz, so this still works)
    local_fnames <- if (!is.null(myargs$bucket_browser_url) && all(grepl("data.aad.gov.au", all_urls)) && all(grepl("\\?prefix=[^&]+$", all_urls))) {
                        stringr::str_match(all_urls, "\\?prefix=(.+)$")[, 2]
                    } else {
                        NULL
                    }
    if (length(local_fnames) > 0) myargs$force_local_filename <- local_fnames
    ## do all in one to avoid the repeated "downloading file 1 of 1" messages
    dummy <- config
    dummy$data_sources$method[[1]] <- list("bb_rget")
    dummy$data_sources$source_url <- list(all_urls)
    ## NOTE to support providers that require authorization, we would need to set some extra headers on the curl call - see e.g. inside aws.s3::s3HTTP
    rget_args <- c(list(dummy, verbose = verbose), myargs[intersect(names(myargs), names(formals("bb_rget")))])
    do.call(bb_handler_rget, rget_args)
}

## construct s3 URL
get_aws_s3_url <- function(bucket, region = NULL, path, base_url, verbose = FALSE, use_https = TRUE) {
    if (missing(base_url)) base_url <- Sys.getenv("AWS_S3_ENDPOINT", "s3.amazonaws.com")
    if (length(base_url) < 1) stop("base_url has not been provided for S3 endpoint")
    if (base_url != "s3.amazonaws.com") {
        if (!is.null(region) && nzchar(region)) base_url <- paste0(region, ".", base_url)
    } else {
        if (!is.null(region) && nzchar(region) && region != "us-east-1") base_url <- paste0("s3-", region, ".amazonaws.com")
    }
    url <- paste0("http", if (isTRUE(use_https)) "s", "://", base_url)
    url <- sapply(bucket, function(b) if (nzchar(b)) paste0(url, "/", b) else url, USE.NAMES = FALSE) ## multiple buckets OK, but we'll return multiple URLs
    terminal_slash <- grepl("/$", path)
    path <- if (nzchar(path)) paste(vapply(strsplit(path, "/")[[1]], function(i) URLencode(i, TRUE), USE.NAMES = FALSE, FUN.VALUE = ""), collapse = "/") else "/"
    url <- if (grepl("^[\\/].*", path)) paste0(url, path) else paste(url, path, sep = "/")
    if (isTRUE(terminal_slash)) url <- paste0(url, "/")
    url
}

## this is a horrible workaround for providers that do not implement the standard endpoint for listing objects in a bucket
s3_faux_bucket_list <- function(bucket_browser_url, bucket, prefix, s3HTTP_args) {
    temp <- httr::parse_url(bucket_browser_url)
    if (isTRUE(temp$hostname == "data.aad.gov.au" && grepl("^eds/api/dataset/[^/]+/objects", temp$path))) {
        ## it's an aadc non-standards bucket list URL
        out <- get_json(bucket_browser_url) ## df of objects
        ## convert to urls, download links look like
        ## https://data.aad.gov.au/eds/api/dataset/UUID/object/download?prefix=OBJECTNAME
        paste0(sub("objects.*", "object/download?prefix=", bucket_browser_url), URLencode(out$name))
    } else {
        ## nocov start
        ## (slow) recursive listing of objects, to emulate bucket listing for providers that don't support it
        objs <- s3_faux_inner(bucket_browser_url, bucket, prefix)
        vapply(objs, function(z) do.call(get_aws_s3_url, c(list(path = z), s3HTTP_args)), FUN.VALUE = "", USE.NAMES = FALSE)
        ## nocov end
    }
}
## nocov start - don't have any providers any more to test this against (but we'll leave the code intact in case some reappear)
s3_faux_inner <- function(bucket_browser_url, bucket, prefix, out = c(), seen = c(), lv = 0L, max_lv = 99L) {
    if (lv >= max_lv) return(out)
    if (is.null(prefix)) prefix <- ""
    if (prefix %in% seen) return(out)
    seen <- c(seen, prefix)
    url <- sub("/+$", "/", file.path(bucket_browser_url, bucket, prefix, ""))
    obj <- jsonlite::fromJSON(url)$objects
    ##cat(str(obj))
    to_follow <- !is.na(obj$prefix)
    if (any(to_follow)) {
        c(out, obj$name[!to_follow],
          unlist(lapply(obj$prefix[to_follow], function(prfx) {
              ##cat("following prefix: ", prfx, "\n")
              s3_faux_inner(bucket_browser_url, bucket = bucket, prefix = URLencode(prfx), out = out, seen = seen, lv = lv + 1L)
          })))
    } else {
        c(out, obj$name)
    }
}
## nocov end

## Internal helper: translate bowerbird's aws.s3-style s3_args into a
## paws.storage client plus an effective bucket name. The argument
## names accepted here (bucket, base_url, region, use_https, key,
## secret) are unchanged from the previous aws.s3-based implementation,
## so existing source definitions continue to work.
##
## Endpoint composition follows the same rules as get_aws_s3_url:
##  - base_url "s3.amazonaws.com" (or missing) means standard AWS, and
##    the region (if any, and not us-east-1) selects a regional endpoint
##  - any other base_url is a custom endpoint (e.g. "projects.pawsey.org.au"),
##    optionally prefixed with the region, and is addressed path-style
## One workaround pattern is also recognised: some older source
## definitions encode the bucket in the region (e.g. region =
## "silo-open-data.s3", base_url = "amazonaws.com" with an empty
## bucket); that is translated back to a standard AWS endpoint with the
## bucket extracted from the region.
##
## Credentials: explicit key/secret in s3_args are used if provided;
## otherwise, if AWS credentials are discoverable from the environment
## they are used (the standard paws credential chain); otherwise the
## request is made anonymously (suitable for public buckets).
paws_s3_client <- function(s3_args) {
    bucket <- if (!is.null(s3_args$bucket)) s3_args$bucket else ""
    base_url <- if (!is.null(s3_args$base_url) && nzchar(s3_args$base_url)) s3_args$base_url else "s3.amazonaws.com"
    region <- if (!is.null(s3_args$region)) s3_args$region else ""
    use_https <- if (!is.null(s3_args$use_https)) isTRUE(s3_args$use_https) else TRUE
    cfg <- list()
    if (!nzchar(bucket) && identical(base_url, "amazonaws.com") && grepl("\\.s3$", region)) {
        ## the aws.s3 workaround pattern: bucket encoded in the region
        bucket <- sub("\\.s3$", "", region)
        region <- ""
        base_url <- "s3.amazonaws.com"
    }
    if (identical(base_url, "s3.amazonaws.com")) {
        ## standard AWS: let paws construct the endpoint from the region
        cfg$region <- if (nzchar(region)) region else "us-east-1"
    } else {
        host <- if (nzchar(region)) paste0(region, ".", base_url) else base_url
        cfg$endpoint <- paste0("http", if (use_https) "s", "://", host)
        cfg$region <- if (nzchar(region)) region else "us-east-1"
        ## custom (non-AWS) endpoints generally require path-style addressing
        cfg$s3_force_path_style <- TRUE
    }
    if (!is.null(s3_args$key) && !is.null(s3_args$secret)) {
        creds <- list(access_key_id = s3_args$key, secret_access_key = s3_args$secret)
        if (!is.null(s3_args$session_token)) creds$session_token <- s3_args$session_token
        cfg$credentials <- list(creds = creds)
    } else if (isTRUE(s3_args$anonymous)) {
        ## explicitly requested anonymous (unsigned) requests
        cfg$credentials <- list(anonymous = TRUE)
    } else if (!isFALSE(s3_args$anonymous)) {
        ## no explicit instruction: use the standard paws credential
        ## chain if it can actually resolve credentials, otherwise fall
        ## back to anonymous (suitable for public buckets). Note that
        ## merely having a credentials file is not enough: it must
        ## resolve (e.g. a file containing only non-default profiles,
        ## with no AWS_PROFILE set, does not)
        creds_ok <- tryCatch({ paws.common::locate_credentials(); TRUE }, error = function(e) FALSE)
        if (!creds_ok) cfg$credentials <- list(anonymous = TRUE)
    }
    ## (s3_args$anonymous = FALSE forces the default credential chain,
    ## surfacing its error if credentials cannot be resolved)
    list(svc = paws.storage::s3(config = cfg), bucket = bucket)
}

## Internal helper: list the objects in a bucket (honouring an optional
## prefix and an optional cap on the number of keys), following
## continuation tokens across pages. Returns a tibble with columns Key
## and LastModified (POSIXct), matching what the previous
## aws.s3::get_bucket_df-based code provided to its callers.
paws_list_keys <- function(client, prefix = NULL, max = NULL) {
    out_key <- character(0)
    out_lm <- as.POSIXct(character(0))
    token <- NULL
    repeat {
        rgs <- list(Bucket = client$bucket)
        if (!is.null(prefix) && nzchar(prefix)) rgs$Prefix <- prefix
        if (!is.null(token)) rgs$ContinuationToken <- token
        res <- do.call(client$svc$list_objects_v2, rgs)
        for (o in res$Contents) {
            out_key <- c(out_key, o$Key)
            out_lm <- c(out_lm, o$LastModified)
        }
        if (!isTRUE(res$IsTruncated) || length(res$NextContinuationToken) < 1) break
        if (!is.null(max) && length(out_key) >= max) break
        token <- res$NextContinuationToken
    }
    if (!is.null(max) && length(out_key) > max) {
        out_key <- out_key[seq_len(max)]
        out_lm <- out_lm[seq_len(max)]
    }
    tibble(Key = out_key, LastModified = out_lm)
}

## internal helper, list bucket contents, checking bucket existence (and optionally creating the bucket) first
aws_list_objects <- function(s3_args, create = FALSE) {
    s3_args <- check_s3_args(s3_args)
    client <- paws_s3_client(s3_args)
    bucket_exists <- tryCatch({ client$svc$head_bucket(Bucket = client$bucket); TRUE }, error = function(e) FALSE)
    if (!bucket_exists) {
        if (isTRUE(create)) {
            tryCatch(client$svc$create_bucket(Bucket = client$bucket), error = function(e) stop("Could not create bucket. ", conditionMessage(e)))
        } else {
            stop("bucket does not exist")
        }
    }
    tryCatch(paws_list_keys(client, prefix = s3_args$prefix, max = s3_args$max),
             error = function(e) stop("Could not retrieve bucket contents. Error message was: ", conditionMessage(e)))
}

## helper function to see if a source has been specified as an s3 target
is_s3_target <- function(x) {
    ## `x` can be a data source, or just its method target_s3_args
    if ("method" %in% names(x)) return("bucket" %in% names(x$method[[1]]$target_s3_args))
    "bucket" %in% names(x)
}

## check s3 parms, insert defaults if missing
check_s3_args <- function(s3_args) {
    ## NOTE: this previously tested `"bucket" %in% s3_args` (values, not
    ## names), so the base_url/region requirement was never actually
    ## enforced. The names bug is fixed here, and the hard requirement
    ## dropped: paws_s3_client supplies defaults (base_url
    ## "s3.amazonaws.com", region "") for anything not given
    if (length(s3_args) < 1 || !"bucket" %in% names(s3_args)) return(s3_args)
    if (is.null(s3_args$region)) s3_args$region <- "" ## default to empty string
    s3_args
}
