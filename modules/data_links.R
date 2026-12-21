# data_links.R
#
# Download links for the downloadable version of the app, so it can read
# bucket files without having the bucket keys (Railway bucket keys always
# have full read/write/delete access, so they can't be shipped to users).
#
#   https://<site>/?data=spectral_data/Sand.txt
#
# answers with a redirect to a presigned link for that one file: a normal
# URL that downloads it straight from the bucket and stops working after a
# few minutes. The keys stay on Railway; the website only signs the link
# (no download through the website, so it's fast and uses no memory).
#
# Only files in the folders listed in DATA_LINK_PREFIXES can be requested
# (default: spectral_data/, pretrained_pca/, site_messages/ - what the
# Customized Model and Build Your Own Model pages read). Anything else gets
# a 403. Links last DATA_LINK_EXPIRE_SEC seconds (default 300).
#
# Like ?status, this is answered before the app loads (load_balancer_ui() in
# load_balancer.R), so it doesn't start a session or take up a user slot.

data_link_prefixes <- local({
  p <- trimws(strsplit(Sys.getenv("DATA_LINK_PREFIXES",
                                  "spectral_data/,pretrained_pca/,site_messages/"), ",")[[1]])
  p[nzchar(p)]
})
data_link_expire <- suppressWarnings(as.integer(Sys.getenv("DATA_LINK_EXPIRE_SEC", "300")))
if (is.na(data_link_expire) || data_link_expire < 30) data_link_expire <- 300L

# The file name must be in an allowed folder, use only ordinary characters,
# and can't step out of the folder ("..")
data_link_allowed <- function(key) {
  length(key) == 1 && !is.na(key) &&
    grepl("^[A-Za-z0-9_./-]+$", key) && !grepl("..", key, fixed = TRUE) &&
    any(startsWith(key, data_link_prefixes))
}

# AWS Signature Version 4 "query string" signing, which S3-compatible
# buckets (including Railway's) accept for presigned GET links.
presign_bucket_url <- function(key, expires = data_link_expire, now = Sys.time()) {
  access <- Sys.getenv("AWS_ACCESS_KEY_ID"); secret <- Sys.getenv("AWS_SECRET_ACCESS_KEY")
  endpoint <- sub("/+$", "", Sys.getenv("AWS_ENDPOINT_URL"))
  if (!nzchar(access) || !nzchar(secret) || !nzchar(endpoint)) stop("bucket settings missing")
  if (!grepl("^https?://", endpoint)) endpoint <- paste0("https://", endpoint)
  host   <- sub("^https?://", "", endpoint)
  region <- Sys.getenv("AWS_DEFAULT_REGION", Sys.getenv("AWS_REGION", "us-east-1"))
  enc <- function(x) {   # RFC 3986 encoding, as SigV4 requires
    vapply(x, function(s) {
      ch <- strsplit(s, "")[[1]]
      ok <- grepl("[A-Za-z0-9_.~-]", ch)
      ch[!ok] <- vapply(ch[!ok], function(c) paste0("%", toupper(as.character(charToRaw(c))), collapse = ""), "")
      paste(ch, collapse = "")
    }, "", USE.NAMES = FALSE)
  }
  amz_date <- format(now, "%Y%m%dT%H%M%SZ", tz = "UTC")
  day      <- substr(amz_date, 1, 8)
  scope    <- paste(day, region, "s3", "aws4_request", sep = "/")
  # Path-style address: https://<endpoint>/<bucket>/<key>
  path <- paste0("/", enc(bucket_name()), "/",
                 paste(enc(strsplit(key, "/", fixed = TRUE)[[1]]), collapse = "/"))
  params <- c("X-Amz-Algorithm" = "AWS4-HMAC-SHA256",
              "X-Amz-Credential" = paste0(access, "/", scope),
              "X-Amz-Date" = amz_date,
              "X-Amz-Expires" = as.character(as.integer(expires)),
              "X-Amz-SignedHeaders" = "host")
  params <- params[order(names(params))]
  query  <- paste(enc(names(params)), enc(params), sep = "=", collapse = "&")
  canonical <- paste("GET", path, query, paste0("host:", host), "", "host", "UNSIGNED-PAYLOAD", sep = "\n")
  to_sign <- paste("AWS4-HMAC-SHA256", amz_date, scope,
                   as.character(openssl::sha256(charToRaw(canonical))), sep = "\n")
  hmac <- function(key, msg) as.raw(openssl::sha256(charToRaw(msg), key = key))
  k <- hmac(charToRaw(paste0("AWS4", secret)), day)
  k <- hmac(k, region); k <- hmac(k, "s3"); k <- hmac(k, "aws4_request")
  signature <- as.character(openssl::sha256(charToRaw(to_sign), key = k))
  paste0(endpoint, path, "?", query, "&X-Amz-Signature=", signature)
}

# The response to ?data=<file>: a redirect to the presigned link
data_link_response <- function(query) {
  key  <- query$data
  deny <- function(code, text) httpResponse(code, content_type = "text/plain; charset=UTF-8",
                                            content = text, headers = list("Cache-Control" = "no-store"))
  if (!data_link_allowed(key)) {
    return(deny(403, paste("Not available. Allowed folders:", paste(data_link_prefixes, collapse = ", "))))
  }
  url <- tryCatch(presign_bucket_url(key), error = function(e) {
    message("Data link failed for ", key, " | ", conditionMessage(e)); NULL
  })
  if (is.null(url)) return(deny(500, "Download link could not be made"))
  httpResponse(302, content_type = "text/plain; charset=UTF-8", content = "",
               headers = list(Location = url, "Cache-Control" = "no-store"))
}
