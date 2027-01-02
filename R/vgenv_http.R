# Authenticated requests go only to the fixed API host. Signed media
# transfers below use a separate handle, without the project credentials.
.vgenv_key <- function() {
  key <- trimws(Sys.getenv("VGENV_API_KEY"))
  if (!nzchar(key) || grepl("[[:cntrl:]]",key))
    .gen_stop("missing_credential", params=list(credential="VGENV_API_KEY"),
      stage="preflight", outcome="not_started")
  key
}

.vgenv_http <- function(method, path, json, headers, timeout) {
  args <- list(url=paste0("https://api.vgenv.com",path), httr::add_headers(.headers=headers),
    httr::timeout(timeout), httr::config(followlocation=0))
  if (!is.null(json)) {
    args$body <- json
    args$encode <- "raw"
  }
  do.call(switch(method, GET=httr::GET, POST=httr::POST, DELETE=httr::DELETE),args)
}

.vgenv_request <- function(method, path, body=NULL, timeout=60, stage="preflight", key=NULL) {
  headers <- c(Authorization=paste("Bearer",.vgenv_key()), Accept="application/json")
  if (!is.null(key)) headers["Idempotency-Key"] <- key
  json <- NULL
  if (!is.null(body)) {
    headers["Content-Type"] <- "application/json"
    # Serialize once, including the exact seed and any already uploaded asset IDs.
    json <- charToRaw(enc2utf8(as.character(jsonlite::toJSON(body,auto_unbox=TRUE,
      digits=NA, null="null", na="null"))))
  }
  retry <- method=="GET" || (method=="POST" && path=="/v4/videos" && !is.null(key))
  budget <- .gen_image_budget(timeout)
  uncertain <- FALSE
  for (i in 1:3) {
    left <- budget()
    response <- tryCatch(.vgenv_http(method,path,json,headers,left),error=function(e) NULL)
    status <- response$status_code %||% 0L
    if (status %in% 200:299) {
      if (method=="DELETE" && status==204L) return(list())
      return(.gen_provider_json(response,stage))
    }
    if (status==0L || status==408L || status>=500L) uncertain <- TRUE
    if (!retry || i==3L || !status %in% c(0L,408L,429L,500L,502L,503L,504L)) break
    after <- suppressWarnings(as.numeric(response$headers[["retry-after"]] %||% "0"))
    delay <- 2^(i-1L) + as.integer(openssl::rand_bytes(1L))/512
    if (is.finite(after)) delay <- max(delay,after)
    if (delay >= budget()) break
    Sys.sleep(delay)
  }
  # After an ambiguous creation, a later HTTP rejection is not proof the
  # first attempt failed. Never authorize a fresh billable attempt on that basis.
  if (stage=="submit" && uncertain)
    .gen_stop("provider_unavailable",stage=stage,outcome="unknown",retryable=FALSE)
  if (status==0L)
    .gen_stop("provider_unavailable",stage=stage,
      outcome=if (stage=="preflight") "not_started" else "unknown")
  if (status %in% c(409L,422L))
    .gen_stop(if (status==409L) "vgenv_conflict" else "vgenv_configuration",
      stage=stage,outcome=if (stage=="preflight") "not_started" else if (status==409L) "unknown" else "failed")
  .gen_provider_check(response,stage=stage)
}

.vgenv_id <- function(id) .gen_scalar(id) && grepl("^[A-Za-z0-9_-]{1,200}$",id)

.vgenv_public_ip <- function(ip) {
  if (!.gen_scalar(ip) || !grepl("^([0-9]{1,3}[.]){3}[0-9]{1,3}$",ip)) return(FALSE)
  octets <- as.integer(strsplit(ip,".",fixed=TRUE)[[1L]])
  all(octets<=255L) && octets[1]<224L && !octets[1] %in% c(0,10,127) &&
    !(octets[1]==100 && octets[2] %in% 64:127) &&
    !(octets[1]==169 && octets[2]==254) &&
    !(octets[1]==172 && octets[2] %in% 16:31) &&
    !(octets[1]==192 && octets[2] %in% c(0,88,168)) &&
    !(octets[1]==198 && octets[2] %in% c(18,19,51)) &&
    !(octets[1]==203 && octets[2]==0 && octets[3]==113)
}

.vgenv_signed <- function(url, budget, file=NULL, headers=list()) {
  uploading <- !is.null(file)
  fail <- function() .gen_stop("vgenv_transfer",
    stage=if (uploading) "preflight" else "download",
    outcome=if (uploading) "not_started" else "succeeded")
  if (!.gen_scalar(url) || !grepl("^https://[a-zA-Z0-9.-]+[.][a-zA-Z]{2,63}/",url) ||
      grepl("[[:cntrl:] \\\\#]",url)) fail()
  host <- sub("^https://([^/]+)/.*$","\\1",url)
  if (length(headers) && (is.null(names(headers)) ||
      any(!grepl("^(content-type|content-md5|cache-control|x-[a-z0-9-]+)$",names(headers),ignore.case=TRUE)) ||
      !all(vapply(headers,function(h) .gen_scalar(h) && !grepl("[[:cntrl:]]",h),logical(1))))) fail()
  # Object storage hostnames vary by region. Pin a checked public IP for this
  # one connection, retain TLS hostname checks and never follow redirects.
  ip <- tryCatch(curl::nslookup(host,ipv4_only=TRUE),error=function(e) NULL)
  if (!.vgenv_public_ip(ip)) fail()
  config <- httr::config(resolve=paste0(host,":443:",ip), proxy="", followlocation=0,
    fresh_connect=1L, forbid_reuse=1L, maxfilesize=512*1024^2)
  if (!uploading) {
    path <- tempfile("genflow-vgenv-", fileext=".mp4")
    ok <- FALSE
    on.exit(if (!ok) unlink(path), add=TRUE)
  }
  response <- tryCatch({
    if (uploading) httr::PUT(url, httr::add_headers(.headers=unlist(headers)),
      httr::timeout(budget()), config, body=httr::upload_file(file),
      handle=httr::handle(url))
    else httr::GET(url, httr::write_disk(path), httr::timeout(budget()), config,
      handle=httr::handle(url))
  },error=function(e) NULL)
  if (is.null(response) || !response$status_code %in% (if (uploading) 200:299 else 200L)) fail()
  ok <- TRUE
  if (!uploading) path else invisible(TRUE)
}

.vgenv_asset <- function(media, budget) {
  type <- media$mime
  ext <- switch(type, "video/mp4"="mp4", "audio/mpeg"="mp3", "audio/wav"="wav")
  request <- list(fileName=paste0("reference.",ext),contentType=type,sizeBytes=media$bytes)
  ticket <- .vgenv_request("POST","/v1/assets/uploads",request,budget())
  id <- ticket$asset$id
  invalid <- function() .gen_stop("vgenv_media",stage="preflight",outcome="not_started")
  if (!.vgenv_id(id) || !is.list(ticket$upload)) invalid()
  .vgenv_signed(ticket$upload$url,budget,media$path,ticket$upload$headers)
  path <- paste0("/v1/assets/",id)
  item <- .vgenv_request("POST",paste0(path,"/complete"),timeout=budget())
  repeat {
    asset <- item$asset %||% item
    if (!identical(asset$id,id)) invalid()
    if (identical(asset$status,"ready")) return(list(asset_id=id))
    if (!.gen_scalar(asset$status) || !asset$status %in% c("pending","processing","uploading","uploaded","preparing"))
      invalid()
    Sys.sleep(min(1,budget()))
    item <- .vgenv_request("GET",path,timeout=budget())
  }
}
