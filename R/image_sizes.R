# Image adapters expose either exact canvases or provider-owned tokens. A model
# name alone is never evidence that an endpoint accepts a given option.
.gen_image_ratios <- c("1:1"=1, "16:9"=16/9, "9:16"=9/16, "4:3"=4/3,
                       "3:4"=3/4, "3:2"=3/2, "2:3"=2/3)
.gen_flux3_tiers <- c("1K"=1024, "2K"=2048, "4K"=4096)
.gen_image_canvas <- function(ratio, tier, width, height) {
  list(aspect_ratio=ratio, resolution=tier, width=as.integer(width), height=as.integer(height))
}

# Match the BFL Klein demo's pixel budget, rounding and long-edge cap.
# https://huggingface.co/spaces/black-forest-labs/flux-3-image-klein/commit/c4366152fee6bc732edda1e3dc96bf85dd795dc1
.gen_flux3_dimensions <- function(ratio, tier) {
  target <- .gen_flux3_tiers[[tier]] * c(sqrt(ratio), 1 / sqrt(ratio))
  step <- .gen_flux3_step
  dims <- as.integer(pmax(256, pmin(4096, step * round(target * min(1,4096/max(target)) / step))))
  list(y=dims[1L], h=dims[2L])
}

.gen_image_pixels <- function(step=NULL, presets=list(), ...) {
  list(mode="pixels", step=step, presets=presets, ...)
}

.gen_image_common <- function() {
  # Exact aspect ratios suitable for common exports, including portraits.
  result <- list(.gen_image_canvas("1:1","1K",1024,1024), .gen_image_canvas("1:1","2K",2048,2048))
  pair <- function(ratio, level, w, h) {
    inverse <- paste(rev(strsplit(ratio,":",fixed=TRUE)[[1L]]),collapse=":")
    result <<- c(result,list(.gen_image_canvas(ratio,level,w,h),.gen_image_canvas(inverse,level,h,w)))
  }
  pair("16:9","720p",1280,720)
  pair("16:9","1152p",2048,1152)
  pair("16:9","UHD",3840,2160)
  pair("4:3","1K",1152,864)
  pair("4:3","2K",2048,1536)
  pair("3:2","1K",1248,832)
  pair("3:2","1536",1536,1024)
  pair("5:4","1K",1280,1024)
  result
}

# Legacy pixel adapters round to eights. Their menus are suggestions, since
# an endpoint without a published range can have stricter hardware limits.
.gen_image_snap <- function(x) pmax(8,round(x/8)*8)

.gen_image_suggestions <- function() {
  common <- Filter(function(p) p$width*p$height <= 2048^2 && p$resolution!="UHD",.gen_image_common())
  .gen_image_pixels(8L,c(common,list(.gen_image_canvas("16:9","1080p",1920,1080),
                                    .gen_image_canvas("9:16","1080p",1080,1920))),suggested=TRUE)
}

.gen_image_choices <- function(ratios=character(), resolutions=character(), field="resolution") {
  if (!length(ratios) && !length(resolutions)) return(list(mode="provider"))
  list(mode="choices", ratios=as.list(unname(ratios)), resolutions=as.list(unname(resolutions)), field=field)
}

.gen_image_limits <- function(service, model, directory=NULL) {
  routes <- Filter(function(r) identical(r$operation,"image.generate") && !is.null(r$transport),
                   gen_model_routes(service,model,directory))
  if (length(routes)) routes[[1L]]$limits else list()
}

.gen_size_tokens <- function(x, ratio=FALSE) {
  if (!is.list(x) || !identical(x$type %||% "enum","enum") || !length(x$values)) return(character())
  values <- unname(Filter(function(v) .gen_scalar(v) && nzchar(v) && nchar(v)<=64, as.list(x$values)))
  tokens <- unique(as.character(unlist(values)))
  if (ratio) grep("^([1-9][0-9]{0,4}:[1-9][0-9]{0,4}|auto|match_input_image)$",tokens,value=TRUE)
  else grep("^[A-Za-z0-9][A-Za-z0-9_.: *-]{0,63}$",tokens,value=TRUE)
}

.gen_image_sizes <- function(service, model, directory=NULL, limits=.gen_image_limits(service,model,directory)) {
  if (!.gen_scalar(service) || !.gen_scalar(model)) return(NULL)
  if (.gen_is_flux3("gen_img", service, model)) {
    choices <- list()
    for (ratio in names(.gen_image_ratios)) for (tier in names(.gen_flux3_tiers)) {
      dims <- .gen_flux3_dimensions(.gen_image_ratios[[ratio]],tier)
      choices[[length(choices)+1L]] <- .gen_image_canvas(ratio,tier,dims$y,dims$h)
    }
    exact <- Filter(function(p) p$aspect_ratio %in% c("16:9","9:16","5:4","4:5"),.gen_image_common())
    return(.gen_image_pixels(.gen_flux3_step,c(choices,exact),reference=as.list(names(.gen_flux3_tiers)),
                             warning_pixels=4e6, warning_levels=list("2K","4K"), max_pixels=.gen_image_max_pixels))
  }
  if (service=="openai") {
    if (!is.null(.gen_openai_image_profile(model)))
      return(.gen_image_pixels(16L,Filter(function(p) .gen_openai_image_size_ok(p$width,p$height),.gen_image_common())))
    fixed <- .gen_openai_fixed_sizes(model)
    if (!is.null(fixed)) return(list(mode="fixed",presets=fixed))
    return(NULL)
  }
  if (service=="qwencloud") {
    if (.gen_qwen_fixed(model)) return(list(mode="fixed",presets=.gen_qwen_sizes()))
    return(.gen_image_pixels(16L,Filter(function(p) max(p$width,p$height)<=2048,.gen_image_common()),
                             minimum=512L, maximum=2048L))
  }
  if (service=="hf") return(.gen_image_suggestions())
  if (service=="gemini") return(.gen_image_choices(names(.gen_image_ratios)))
  if (!service %in% c("fal","replicate","openrouter")) return(NULL)
  grid <- if (!is.null(limits$pixel_grid)) .gen_image_grid_options(limits$pixel_grid)
  fields <- limits$parameters
  ratios <- .gen_size_tokens(fields$aspect_ratio,TRUE)
  for (key in c("resolution", if (service!="openrouter") c("image_size","size","megapixels"))) {
    levels <- .gen_size_tokens(fields[[key]])
    if (length(levels)) break
  }
  if (length(levels) || length(ratios)) {
    choices <- .gen_image_choices(ratios,levels,key)
    choices$pixel_options <- grid
    if (isTRUE(fields[[key]]$numeric)) choices$numeric <- TRUE
    if (length(fields$aspect_ratio$default) && fields$aspect_ratio$default %in% ratios)
      choices$default_ratio <- fields$aspect_ratio$default
    if (length(fields[[key]]$default) && fields[[key]]$default %in% levels)
      choices$default_resolution <- fields[[key]]$default
    return(choices)
  }
  if (!is.null(grid)) return(grid)
  if (service=="replicate" && identical(tolower(model),"black-forest-labs/flux-schnell"))
    return(.gen_image_choices(names(.gen_replicate_ratios)))
  if (service=="fal" && !isTRUE(limits$untyped_image_size) && ("image_size" %in% unlist(limits$properties) || model %in% c("fal-ai/flux/schnell","flux/schnell")))
    return(.gen_image_suggestions())
  list(mode="provider")
}

.gen_image_find_canvas <- function(sizes, preset) {
  for (p in sizes$presets) if (identical(p$aspect_ratio,preset$aspect_ratio) &&
      identical(p$resolution,preset$resolution)) return(list(y=p$width,h=p$height))
  NULL
}

.gen_image_allowed <- function(dims, properties) {
  all(vapply(c("y","h"), function(k) is.null(properties[[k]]) ||
    !length(.gen_schema_errors(dims[[k]],properties[[k]])), logical(1)))
}

#' Resolve a pixel preset without generating an image
#'
#' @param service,model Exact provider and model identifiers.
#' @param preset Named list with `aspect_ratio` and `resolution` from
#'   [gen_block_configuration()] image size presets. A model publishing a pixel
#'   grid can also take explicit `width` and `height`.
#' @param reference For local automatic framing, metadata with positive
#'   `width` and `height` of the first reference.
#' @param parameter_schema Optional frozen profile to check against the result.
#' @return A pair of `gen_img` arguments, `y` (width) and `h` (height).
#'   Provider-defined resolution tokens have no guaranteed pixel dimensions.
#' @export
gen_image_dimensions <- function(service, model, preset, reference=NULL, parameter_schema=NULL) {
  model <- .gen_media_profile(service,model,"gen_img")
  sizes <- .gen_image_sizes(service,model)
  fail <- function(code) .gen_stop(code, path="/args/image_preset", stage="preflight", outcome="not_started")
  grid <- .gen_image_grid(sizes)
  if (!is.null(grid) && .gen_object(preset) && setequal(names(preset),c("width","height"))) {
    if (!.gen_grid_fits(grid,preset$width,preset$height)) fail("image_preset_invalid")
    dims <- list(y=preset$width,h=preset$height)
  } else {
    sizes <- sizes$pixel_options %||% sizes
    keys <- if (identical(sizes$mode,"fixed")) "resolution" else c("aspect_ratio","resolution")
    if (!.gen_object(preset) || !setequal(names(preset),keys) ||
        !all(vapply(preset,.gen_scalar,logical(1)))) fail("image_preset_invalid")
    if (identical(preset$aspect_ratio,"auto") && preset$resolution %in% sizes$reference) {
      if (!is.list(reference) || !all(vapply(c("width","height"), function(k) {
        x <- reference[[k]]
        .gen_scalar(x,c("integer","double")) && is.finite(x) && x > 0 && x==floor(x)
      }, logical(1)))) fail("image_preset_reference")
      dims <- .gen_flux3_dimensions(reference$width/reference$height,preset$resolution)
    } else dims <- .gen_image_find_canvas(sizes,preset)
  }
  if (!is.null(parameter_schema) && (!.gen_object(parameter_schema) ||
      length(.gen_parameter_snapshot_errors(parameter_schema,service,model,"gen_img",TRUE))))
    fail("parameter_schema_invalid")
  if (is.null(dims) || !.gen_image_allowed(dims, parameter_schema$schema$properties))
    fail("image_preset_invalid")
  dims
}

# Apply a pixel choice before model defaults and validation. Keep the actual
# pair in snapshots. Only the first-reference mode needs deferred resolution.
.gen_image_prepare_size <- function(args, supplied, bound, bindings_known, check_capabilities) {
  preset <- args$image_preset
  fail <- function(code="image_preset_invalid") list(args=args,
    errors=list(.gen_issue(code,"/args/image_preset",gen_error_message(code))))
  if (!.gen_object(preset) || !length(preset)) return(fail())
  sizes <- .gen_image_sizes(args$service,args$model)
  grid <- .gen_image_grid(sizes)
  if (.gen_size_override(args) && args$service=="replicate") return(fail("image_preset_conflict"))
  if (setequal(names(preset),c("width","height"))) {
    if (!.gen_size_int(preset$width) || !.gen_size_int(preset$height) ||
        !args$service %in% c("fal","replicate")) return(fail())
    if (check_capabilities && (is.null(grid) || !.gen_grid_fits(grid,preset$width,preset$height))) return(fail())
    dims <- list(y=preset$width,h=preset$height)
    for (key in names(dims)) {
      if (key %in% bound || (key %in% supplied && !.gen_json_equal(dims[[key]],args[[key]])))
        return(fail("image_preset_conflict"))
      args[[key]] <- dims[[key]]
    }
    return(list(args=args,supplied=union(supplied,names(dims)),errors=list()))
  }
  if (length(setdiff(names(preset),c("aspect_ratio","resolution"))) ||
      !all(vapply(preset,.gen_scalar,logical(1)))) return(fail())
  if (identical(sizes$mode,"choices")) {
    if (!.gen_image_choice_ok(sizes,preset)) return(fail())
    if ("match_input_image" %in% preset && bindings_known && !"add_img" %in% bound && !length(args$add_img))
      return(fail("image_preset_reference"))
  } else if (identical(preset$aspect_ratio,"auto") && .gen_scalar(preset$resolution) &&
             preset$resolution %in% sizes$reference) {
    if (bindings_known && !"add_img" %in% bound && !length(args$add_img)) return(fail("image_preset_reference"))
  } else if (length(sizes$mode) && sizes$mode %in% c("pixels","fixed")) {
    dims <- .gen_image_find_canvas(sizes,preset)
    if (is.null(dims)) return(fail())
    for (key in names(dims)) {
      if (key %in% bound || (key %in% supplied && !.gen_json_equal(dims[[key]],args[[key]])))
        return(fail("image_preset_conflict"))
      args[[key]] <- dims[[key]]
    }
    args["image_preset"] <- list(if (!is.null(grid)) list(width=dims$y,height=dims$h))
    supplied <- union(supplied,names(dims))
  } else if (check_capabilities || !args$service %in% c("openrouter","fal","replicate")) return(fail())
  list(args=args,supplied=supplied,errors=list())
}

.gen_image_nearest_ratio <- function(width,height,ratios) {
  ratios <- grep("^[1-9][0-9]*:[1-9][0-9]*$",ratios,value=TRUE)
  if (!length(ratios)) return(NULL)
  values <- vapply(strsplit(ratios,":",fixed=TRUE),function(x) as.numeric(x[1])/as.numeric(x[2]),numeric(1))
  ratios[[which.min(abs(log(values/(width/height))))]]
}

.gen_image_choice_ok <- function(sizes,preset) {
  identical(sizes$mode,"choices") &&
    (is.null(preset$aspect_ratio) || preset$aspect_ratio %in% sizes$ratios) &&
    (is.null(preset$resolution) || preset$resolution %in% sizes$resolutions)
}

# Only the mapper selects a wire key. Catalog data can narrow its value set.
.gen_image_wire_size <- function(service,model,preset) {
  if (is.null(preset)) return(list())
  sizes <- .gen_image_sizes(service,model)
  if (setequal(names(preset),c("width","height"))) return(.gen_grid_wire(.gen_image_grid(sizes),preset))
  if (!.gen_image_choice_ok(sizes,preset))
    .gen_stop("image_preset_invalid",stage="preflight")
  wire <- list()
  if (!is.null(preset$aspect_ratio)) wire$aspect_ratio <- preset$aspect_ratio
  if (!is.null(preset$resolution)) wire[[sizes$field]] <- if (isTRUE(sizes$numeric)) as.numeric(preset$resolution) else preset$resolution
  wire
}

.gen_image_controls <- function(schema,args,directory=NULL) {
  sizes <- .gen_image_sizes(args$service,args$model,directory)
  if (is.null(sizes)) sizes <- list(mode="provider")
  props <- schema$properties
  if (length(sizes$presets)) {
    sizes$presets <- Filter(function(p) .gen_image_allowed(list(y=p$width,h=p$height),props),sizes$presets)
  }
  if (length(sizes$pixel_options$presets))
    sizes$pixel_options$presets <- Filter(function(p) .gen_image_allowed(list(y=p$width,h=p$height),props),sizes$pixel_options$presets)
  # The preview describes the adapter's effective request even for legacy
  # widths/heights which map to the nearest supported ratio or fixed size.
  w <- args$y; h <- args$h
  positive <- function(n) .gen_scalar(n,c("integer","double")) && is.finite(n) && n>0
  if (positive(w) && positive(h)) {
    if (sizes$mode=="choices") {
      if (args$service %in% c("gemini","openrouter") ||
          (args$service=="replicate" && args$model=="black-forest-labs/flux-schnell"))
        sizes$legacy_ratio <- .gen_image_nearest_ratio(w,h,unlist(sizes$ratios))
    } else if (sizes$mode %in% c("pixels","fixed")) {
      if (args$service=="qwencloud") {
        dims <- as.integer(strsplit(.qwencloud_image_size(w,h,args$model),"*",fixed=TRUE)[[1L]])
      } else if (sizes$mode=="fixed") {
        dims <- as.integer(strsplit(.gen_img_openai_size(args$model,w,h),"x",fixed=TRUE)[[1L]])
      } else if (is.null(sizes$grid) && args$service %in% c("hf","fal")) dims <- .gen_image_snap(c(w,h))
      else dims <- c(w,h)
      sizes$requested <- list(width=w,height=h)
      sizes$effective <- list(width=dims[[1L]],height=dims[[2L]])
    }
  }
  schema[["x-ui"]]$image_size <- sizes
  schema
}

.gen_fixed_canvas <- function(w,h) .gen_image_canvas(NULL,sprintf("%d \u00d7 %d",w,h),w,h)

.gen_openai_fixed_sizes <- function(model) {
  id <- tolower(trimws(model))
  square <- .gen_fixed_canvas(1024,1024)
  if (grepl("^(gpt-image-|chatgpt-image-)",id)) return(list(square, .gen_fixed_canvas(1024,1536),.gen_fixed_canvas(1536,1024)))
  if (grepl("^dall-e-3($|-)",id)) return(list(square,.gen_fixed_canvas(1792,1024), .gen_fixed_canvas(1024,1792)))
  if (grepl("^dall-e-2($|-)",id)) return(list(.gen_fixed_canvas(256,256),.gen_fixed_canvas(512,512),square))
  NULL
}

.gen_qwen_fixed <- function(model) tolower(trimws(model)) %in% c("qwen-image","qwen-image-plus","qwen-image-max")

.gen_qwen_sizes <- function() {
  list(.gen_fixed_canvas(1664,928),.gen_fixed_canvas(1472,1140),.gen_fixed_canvas(1328,1328),
       .gen_fixed_canvas(1140,1472),.gen_fixed_canvas(928,1664))
}

.gen_replicate_ratios <- c("1:1"=1,"16:9"=16/9,"21:9"=21/9,"3:2"=3/2,"2:3"=2/3,"4:5"=4/5,
                           "5:4"=5/4,"3:4"=3/4,"4:3"=4/3,"9:16"=9/16,"9:21"=9/21)
