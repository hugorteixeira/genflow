# Token spelling belongs to the endpoint (e.g. 4K). Keep the portable
# contract lowercase, even if a provider later changes case.
.gen_video_wire_level <- function(limits,resolution) {
  values <- .gen_video_tokens(limits$resolution_values)
  i <- match(resolution,tolower(values))
  if (is.na(i)) resolution else values[[i]]
}

# Only an advertised exact size or a typed pair enables pixel dispatch.
.gen_video_exact <- function(limits,level) {
  if (!.gen_scalar(level) || !grepl("^[1-9][0-9]{0,4}x[1-9][0-9]{0,4}$",level)) return(NULL)
  if (level %in% unlist(limits$supported_sizes,use.names=FALSE)) return(list(size=level))
  grid <- limits$pixel_grid
  dims <- as.integer(strsplit(level,"x",fixed=TRUE)[[1L]])
  if (!is.null(grid) && .gen_grid_fits(grid,dims[1],dims[2]))
    .gen_grid_wire(grid,list(width=dims[1],height=dims[2]))
}

.gen_video_wire_size <- function(limits,resolution) {
  exact <- .gen_video_exact(limits,resolution)
  if (length(exact)) return(exact)
  level <- .gen_video_wire_level(limits,resolution)
  if (isTRUE(limits$resolution_numeric)) level <- as.numeric(level)
  if (identical(limits$resolution_field,"size")) return(list(size=level))
  if (identical(limits$resolution_field,"video_size")) return(list(video_size=level))
  list(resolution=level)
}

# Only preview a published canvas when the tier and ratio identify it
# unambiguously. Size lists can be incomplete (and tiers are not universal).
.gen_video_canvases <- function(limits,ratios,levels) {
  sizes <- unlist(limits$supported_sizes,use.names=FALSE)
  sizes <- unique(grep("^[1-9][0-9]{1,4}x[1-9][0-9]{1,4}$",sizes,value=TRUE))
  if (!length(sizes)) return(list())
  pairs <- lapply(strsplit(sizes,"x",fixed=TRUE),as.integer)
  result <- list()
  for (level in levels) {
    edge <- if (grepl("^[0-9]{2,5}p$",level)) as.integer(sub("p$","",level)) else if (level=="4k") 2160L
    if (!length(edge)) next
    for (ratio in ratios) {
      if (!grepl("^[0-9]+:[0-9]+$",ratio)) next
      r <- as.numeric(strsplit(ratio,":",fixed=TRUE)[[1L]])
      matched <- Filter(function(p) min(p)==edge && abs(p[1]*r[2]-p[2]*r[1]) <= max(r),pairs)
      if (length(matched)==1L) result[[length(result)+1L]] <-
        .gen_image_canvas(ratio,level,matched[[1]][1],matched[[1]][2])
    }
  }
  result
}

.gen_video_controls <- function(schema,args,directory=NULL) {
  if (!.gen_scalar(args$service) || !.gen_scalar(args$model)) return(schema)
  routes <- Filter(function(r) identical(r$operation,"video.generate") && !is.null(r$transport),
                   gen_model_routes(args$service,args$model,directory))
  if (!length(routes)) {
    schema[["x-ui"]]$media_size <- list(kind="video",mode="provider")
    return(schema)
  }
  props <- schema$properties
  ratios <- unlist(props$aspect_ratio$enum,use.names=FALSE)
  levels <- unlist(props$resolution$enum,use.names=FALSE)
  limits <- routes[[1L]]$limits
  # An explicit WxH is an alternative to the two nominal selectors. It is
  # not a new tier, even when validating an already configured job.
  exact <- unlist(limits$supported_sizes,use.names=FALSE)
  if (length(exact) || length(limits$pixel_grid))
    levels <- intersect(levels,tolower(unlist(limits$resolutions,use.names=FALSE)))
  sizes <- .gen_image_choices(ratios,levels)
  if (length(limits$pixel_grid)) sizes$pixel_options <- .gen_image_grid_options(limits$pixel_grid)
  if (length(exact)) sizes$exact <- as.list(exact)
  if (length(sizes$pixel_options) || length(exact)) sizes$mode <- "choices"
  sizes$kind <- "video"
  defaults <- limits$size_defaults %||% list()
  labels <- props$resolution[["x-ui"]]$enum_labels
  if (args$service=="local-native") {
    profile <- .gen_native_video_profiles[[args$model]]
    sizes$presets <- list()
    if (!is.null(profile)) {
      for (ratio in ratios) for (level in intersect(levels,profile$resolutions)) {
        dims <- .gen_native_video_size(ratio,level,NULL,profile)
        sizes$presets[[length(sizes$presets)+1L]] <- .gen_image_canvas(ratio,level,dims[1],dims[2])
      }
      defaults <- list(aspect_ratio="16:9",resolution=profile$resolutions[[1L]])
      sizes$follows_input <- is.null(profile$canvases)
    }
  } else {
    if (args$service=="vgenv") defaults <- list(aspect_ratio="16:9",resolution="768p")
    sizes$presets <- .gen_video_canvases(limits,ratios,levels)
    for (level in levels) {
      wire <- .gen_video_wire_level(limits,level)
      if (!identical(wire,level)) labels[[level]] <- wire
    }
  }
  if (length(labels)) sizes$labels <- labels
  if (length(defaults$aspect_ratio) && defaults$aspect_ratio %in% ratios) sizes$default_ratio <- defaults$aspect_ratio
  if (length(defaults$resolution) && defaults$resolution %in% levels) sizes$default_resolution <- defaults$resolution
  schema[["x-ui"]]$media_size <- sizes
  schema
}
