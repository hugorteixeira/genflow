# Read just the layout facts needed by the supported transports. Resolve local
# schema references only. Keep catalog values as data, never as request keys.
.gen_size_field <- function(field, schemas, depth=0L) {
  if (!is.list(field) || depth > 5L) return(list())
  ref <- field[["$ref"]]
  if (!is.null(ref)) {
    if (!.gen_scalar(ref) || !startsWith(ref,"#/components/schemas/")) return(list())
    base <- .gen_size_field(schemas[[sub("^#/components/schemas/","",ref)]],schemas,depth+1L)
    field <- .genflow_merge_fields(base,field)
  }
  for (branch in c("allOf","anyOf","oneOf")) {
    choices <- field[[branch]]
    if (!is.list(choices) || !length(choices) || length(choices)>32L) next
    parts <- lapply(choices,.gen_size_field,schemas=schemas,depth=depth+1L)
    parts <- Filter(function(x) length(x) && !identical(x$type,"null"),parts)
    # An object and a string enum can both describe the same fal image_size.
    for (item in parts) {
      if (length(item$enum) || length(item$properties) || length(parts)==1L || branch=="allOf")
        field <- .genflow_merge_fields(item,field)
    }
    values <- lapply(parts,function(p) p$enum %||% if (!is.null(p$const)) list(p$const))
    values <- Filter(length,values)
    if (length(values)>1L) field$enum <- if (branch=="allOf") Reduce(intersect,values) else unique(do.call(c,values))
    if (length(values)==1L && !length(field$enum)) field$enum <- values[[1L]]
  }
  field
}

.gen_size_enum <- function(field,ratio=FALSE) {
  numeric_enum <- !ratio && length(field$enum)>0L &&
    all(vapply(field$enum,function(x) .gen_scalar(x,c("double","integer")) && is.finite(x) && x>0,logical(1)))
  if (numeric_enum) {
    field$enum <- as.list(as.character(unlist(field$enum,use.names=FALSE)))
    if (is.numeric(field$default)) field$default <- as.character(field$default)
  }
  values <- .gen_size_tokens(list(values=field$enum),ratio)
  if (!length(values)) return(NULL)
  choice <- list(type="enum",values=as.list(unname(values)))
  if (numeric_enum) choice$numeric <- TRUE
  if (.gen_scalar(field$default) && field$default %in% values) choice$default <- field$default
  choice
}

.gen_size_int <- function(n) {
  .gen_scalar(n,c("integer","double")) && is.finite(n) && n>=1 && n<=.Machine$integer.max && n==floor(n)
}

.gen_pixel_axis <- function(p) {
  if (!is.list(p) || !any(unlist(p$type) %in% c("integer","number"))) return(NULL)
  axis <- list(minimum=1L,step=1L)
  for (k in c("minimum","maximum","multipleOf")) {
    n <- p[[k]]
    if (is.null(n)) next
    if (k=="minimum" && is.numeric(n) && length(n)==1L && is.finite(n) && n<=0) next
    if (!.gen_size_int(n)) return(NULL)
    axis[[if (k=="multipleOf") "step" else k]] <- as.integer(n)
  }
  if (is.numeric(p$exclusiveMinimum) && .gen_size_int(p$exclusiveMinimum))
    axis$minimum <- max(axis$minimum,p$exclusiveMinimum+1)
  if (is.numeric(p$exclusiveMaximum) && .gen_size_int(p$exclusiveMaximum))
    axis$maximum <- min(axis$maximum %||% Inf,p$exclusiveMaximum-1)
  axis$minimum <- ceiling(axis$minimum/axis$step)*axis$step
  if (!is.null(axis$maximum)) axis$maximum <- floor(axis$maximum/axis$step)*axis$step
  if (axis$minimum > (axis$maximum %||% Inf)) return(NULL)
  if (length(p$enum)) {
    axis$enum <- unique(Filter(function(x) .gen_axis_fits(axis,x),as.list(p$enum)))
    if (!length(axis$enum)) return(NULL)
  }
  if (.gen_axis_fits(axis,p$default)) axis$default <- p$default
  axis
}

.gen_axis_fits <- function(axis,n) {
  .gen_size_int(n) && n >= axis$minimum && n <= (axis$maximum %||% Inf) &&
    n %% axis$step == 0 && (!length(axis$enum) || n %in% unlist(axis$enum))
}

.gen_grid_fits <- function(grid,w,h) {
  .gen_axis_fits(grid$width,w) && .gen_axis_fits(grid$height,h) &&
    as.double(w)*h <= .gen_image_max_pixels
}

.gen_discover_image_size <- function(limits,props,schemas) {
  params <- list()
  for (key in intersect(c("aspect_ratio","resolution","image_size","size","megapixels"),names(props))) {
    params[[key]] <- .gen_size_enum(props[[key]],key=="aspect_ratio")
  }
  if (length(params)) limits$parameters <- params
  limits$pixel_grid <- .gen_discover_grid(props,schemas)
  if ("image_size" %in% names(props) && is.null(limits$pixel_grid) && !length(params$image_size))
    limits$untyped_image_size <- TRUE
  limits
}

.gen_discover_grid <- function(props,schemas,video=FALSE) {
  # Coexistence of width/height with an aspect ratio often requires an
  # explicit custom mode. Do not guess when no such mode is documented.
  aliases <- unlist(props$aspect_ratio$enum,use.names=FALSE)
  custom <- intersect(c("custom","Custom"),aliases)
  for (field in c("dimensions",if (video) "video_size" else "image_size","size")) {
    if (field=="dimensions" && length(aliases) && !length(custom)) next
    axes <- if (field=="dimensions") props else props[[field]]$properties
    if (!all(c("width","height") %in% names(axes))) next
    axis <- function(key) .gen_pixel_axis(.gen_size_field(axes[[key]],schemas))
    grid <- list(field=field,width=axis("width"),height=axis("height"))
    if (is.null(grid$width) || is.null(grid$height)) next
    if (field=="dimensions" && length(custom)) grid$custom <- custom[[1L]]
    return(grid)
  }
  NULL
}

.gen_video_tokens <- function(values,ratio=FALSE) {
  x <- .gen_size_tokens(list(values=values),ratio)
  if (!ratio) x <- x[grepl("^[[:alnum:]][[:alnum:]_ .*-]{0,63}$",x)]
  x[!duplicated(tolower(x))]
}

.gen_video_limits <- function(limits, ratios, levels, level_key="resolution", defaults=list(), durations=NULL) {
  for (key in c("aspect_ratio","resolution")) {
    ratio <- key=="aspect_ratio"
    name <- if (ratio) "aspect_ratios" else "resolutions"
    wire <- .gen_video_tokens(if (ratio) ratios else levels,ratio)
    if (!length(wire)) next
    tokens <- if (ratio) wire else tolower(wire)
    # A reviewed adapter may deliberately implement only a subset.
    if (length(limits[[name]])) tokens <- intersect(tokens,unlist(limits[[name]]))
    limits[[name]] <- as.list(tokens)
    if (!ratio && length(tokens)) {
      limits$resolution_field <- level_key
      limits$resolution_values <- as.list(wire[match(tokens,tolower(wire))])
    }
    default <- defaults[[key]]
    if (.gen_scalar(default) && tolower(default) %in% tokens)
      limits$size_defaults[[key]] <- tolower(default)
  }
  if (length(durations) && !length(limits$durations)) {
    values <- unlist(durations,use.names=FALSE)
    values <- sort(unique(as.integer(grep("^([2-9]|[1-3][0-9]|4[0-5])$",values,value=TRUE))))
    if (length(values)) limits$durations <- as.list(values)
  }
  limits
}

.gen_discover_video_size <- function(limits,props,schemas) {
  limits$pixel_grid <- .gen_discover_grid(props,schemas,TRUE)
  key <- "resolution"
  for (name in c("resolution","video_size","size")) if (length(props[[name]]$enum)) {
    key <- name
    break
  }
  duration <- if ("duration" %in% names(props)) "duration" else "duration_seconds"
  p <- props[[duration]]
  durations <- p$enum
  if (!length(durations) && identical(p$type,"integer") && .gen_size_int(p$maximum)) {
    axis <- .gen_pixel_axis(p)
    if (length(axis)) durations <- as.list(Filter(function(n) .gen_axis_fits(axis,n),2:45))
  }
  if (length(durations) && !length(limits$durations)) {
    limits$duration_field <- duration
    limits$duration_type <- if (identical(p$type,"string") || is.character(durations[[1L]])) "string" else "integer"
  }
  tiers <- .gen_size_enum(props[[key]])
  if (isTRUE(tiers$numeric)) limits$resolution_numeric <- TRUE
  .gen_video_limits(limits,props$aspect_ratio$enum,tiers$values,key,
    list(aspect_ratio=props$aspect_ratio$default,resolution=tiers$default),durations)
}

.gen_openrouter_video_limits <- function(x,limits) {
  video <- Filter(function(o) is.list(o) && identical(o$type,"video"),x$output_modalities)
  p <- if (length(video)) video[[1L]]$supported_parameters
  limits <- .gen_video_limits(limits,x$supported_aspect_ratios %||% p$aspect_ratio$values,
    x$supported_resolutions %||% p$resolution$values,
    defaults=list(aspect_ratio=x$default_aspect_ratio %||% p$aspect_ratio$default,
                  resolution=x$default_resolution %||% p$resolution$default),
    durations=x$supported_durations %||% p$duration$values)
  sizes <- .gen_size_tokens(list(values=x$supported_sizes %||% p$size$values))
  sizes <- grep("^[1-9][0-9]{1,4}x[1-9][0-9]{1,4}$",sizes,value=TRUE)
  if (length(sizes)) limits$supported_sizes <- as.list(sizes)
  limits
}
