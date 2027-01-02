# Audit the staged CSV with a single index, before any file is published.
# An unadvertised capability is valid. A malformed control is not.
.gen_size_audit <- function(service, catalog, directory) {
  if (!service %in% c("local-native","hf","openai","qwencloud","gemini","vgenv","modal",
                       "fal","replicate","openrouter") || !nrow(catalog)) return(NULL)
  previous <- options(genflow.model_routes=NULL)
  on.exit(options(previous),add=TRUE)
  ctx <- .gen_record_context(service,directory)
  result <- list()
  for (i in which(!duplicated(catalog$model))) {
    model <- as.character(catalog$model[[i]])
    routes <- .gen_model_record(ctx,model,as.character(catalog$type[[i]]))$routes
    info <- .gen_audit_media_routes(service,model,routes)
    for (name in names(info)) {
      counts <- result[[name]] %||% list(total=0L,configured=0L,suggested=0L,provider=0L)
      status <- info[[name]]
      counts$total <- counts$total+1L
      counts[[status]] <- counts[[status]]+1L
      result[[name]] <- counts
    }
  }
  if (length(result)) result
}

.gen_audit_media_routes <- function(service,model,routes) {
  result <- list()
  for (route in routes) {
    if (is.null(route$transport)) next
    limits <- route$limits
    if (identical(route$operation,"image.generate")) {
      choices <- .gen_image_sizes(service,model,limits=limits)
      if (!is.null(limits$pixel_grid) && is.null(.gen_image_grid(choices)))
        stop("Invalid pixel range for ",model,call.=FALSE)
      if (length(choices$presets)) {
        keys <- vapply(choices$presets,function(p) paste(p$aspect_ratio,p$resolution),"")
        if (anyDuplicated(keys)) stop("Duplicate image size for ",model,call.=FALSE)
      }
      result$image <- if (is.null(choices) || identical(choices$mode,"provider")) "provider" else
        if (isTRUE(choices$suggested)) "suggested" else "configured"
    } else if (identical(route$operation,"video.generate")) {
      ratios <- .gen_video_tokens(limits$aspect_ratios,TRUE)
      levels <- .gen_video_tokens(limits$resolutions)
      if (length(limits$resolution_values) &&
          !identical(tolower(unlist(limits$resolution_values,use.names=FALSE)),levels))
        stop("Invalid video resolution mapping for ",model,call.=FALSE)
      if (length(limits$pixel_grid) && is.null(.gen_image_grid_options(limits$pixel_grid)))
        stop("Invalid pixel range for ",model,call.=FALSE)
      if (length(ratios) || length(levels) || length(limits$supported_sizes) || length(limits$pixel_grid))
        result$video <- if (!length(ratios) && !length(levels) &&
          !length(limits$supported_sizes) && isTRUE(.gen_image_grid_options(limits$pixel_grid)$suggested)) "suggested" else "configured"
      else if (is.null(result$video)) result$video <- "provider"
    }
  }
  result
}
