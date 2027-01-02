# The generic image contract predates schema discovery. Its 1920 x 1072
# defaults must never become a new explicit request on an existing job.
.gen_image_grid_options <- function(grid) {
  widths <- grid$width
  heights <- grid$height
  common <- c(.gen_image_common(),list(.gen_image_canvas("16:9","1080p",1920,1080),
    .gen_image_canvas("9:16","1080p",1080,1920),.gen_image_canvas("1:1","512",512,512),
    .gen_image_canvas("1:1","768",768,768)))
  fit <- function(p) .gen_grid_fits(grid,p$width,p$height)
  presets <- Filter(fit,common)
  initial <- function(axis) {
    if (!is.null(axis$default)) return(axis$default)
    if (length(axis$enum)) return(axis$enum[[1L]])
    max(axis$minimum,min(axis$maximum %||% Inf,round(1024/axis$step)*axis$step))
  }
  w <- initial(widths); h <- initial(heights)
  if (!.gen_grid_fits(grid,w,h)) {
    w <- if (length(widths$enum)) min(unlist(widths$enum)) else widths$minimum
    h <- if (length(heights$enum)) min(unlist(heights$enum)) else heights$minimum
  }
  if (!.gen_grid_fits(grid,w,h)) return(NULL)
  if (!any(vapply(presets,function(p) p$width==w && p$height==h,logical(1)))) {
    gcd <- function(a,b) if (b==0) a else gcd(b,a%%b)
    div <- gcd(w,h)
    presets <- c(list(.gen_image_canvas(sprintf("%d:%d",w/div,h/div),sprintf("%dx%d",w,h),w,h)),presets)
  }
  .gen_image_pixels(if (widths$step==heights$step) widths$step,presets,
    grid=grid,initial=list(width=w,height=h),suggested=is.null(widths$maximum) || is.null(heights$maximum))
}

.gen_image_grid <- function(sizes) sizes$grid %||% sizes$pixel_options$grid

.gen_size_override <- function(args) {
  keys <- c("aspect_ratio","resolution","image_size","size","megapixels","width","height")
  length(intersect(keys,c(names(args$replicate_input),names(args$model_options))))>0L
}

.gen_grid_preset <- function(args,supplied) {
  if (!any(c("y","h") %in% supplied) || .gen_size_override(args) ||
      !.gen_size_int(args$y) || !.gen_size_int(args$h)) return(NULL)
  defaults <- gen_block_contracts("gen_img")$arguments$properties
  if (args$y==defaults$y$default && args$h==defaults$h$default) return(NULL)
  grid <- .gen_image_limits(args$service,args$model)$pixel_grid
  if (!is.null(grid)) {
    if (!all(c("y","h") %in% supplied)) return(list())
    list(width=args$y,height=args$h)
  }
}

.gen_grid_wire <- function(grid,preset) {
  if (is.null(grid) || !.gen_grid_fits(grid,preset$width,preset$height))
    .gen_stop("image_preset_invalid",stage="preflight",outcome="not_started")
  pair <- list(width=as.integer(preset$width),height=as.integer(preset$height))
  if (identical(grid$field,"image_size")) return(list(image_size=pair))
  if (identical(grid$field,"size")) return(list(size=pair))
  if (identical(grid$field,"video_size")) return(list(video_size=pair))
  if (!identical(grid$field,"dimensions")) .gen_stop("image_preset_invalid",stage="preflight")
  if (length(grid$custom) && grid$custom %in% c("custom","Custom")) pair$aspect_ratio <- grid$custom
  pair
}
