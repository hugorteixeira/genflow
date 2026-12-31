# OpenAI's model list is not an option schema. Only IDs reviewed in
# openai_models.R (including their explicit snapshots) inherit these rules.
# https://developers.openai.com/api/docs/guides/image-generation#customize-image-output
.gen_openai_image_profile <- function(model) {
  id <- .openai_record(model)$canonical_id
  if (is.null(id) || !startsWith(id, "gpt-image-2")) return(NULL)
  advanced <- id %in% c("gpt-image-2.5-sunburst", "gpt-image-2.5-flare",
                        "gpt-image-2.6-sunburst", "gpt-image-2.6-flare")
  if (!advanced && id != "gpt-image-2") return(NULL)
  choice <- function(title, values, description) list(type = "string", title = title,
    enum = as.list(values), description = description)
  options <- list(quality = choice("Qualidade", c("auto","low","medium","high",if (advanced) c("xhigh","max")),
    "Controla a qualidade de renderização. Valores mais altos podem aumentar tempo e custo."))
  if (advanced) {
    options$complexity <- choice("Complexidade", c("low","medium","high"),
      "Define a complexidade da composição. Quando omitida, a OpenAI usa high.")
    options$background <- choice("Fundo", c("auto","opaque","transparent"),
      "Para transparência use PNG ou WebP.")
  }
  options$output_format <- choice("Formato de saída", c("png","jpeg","webp"), "O formato padrão é PNG.")
  options$output_compression <- list(type="integer", minimum=0L, maximum=100L,
    title="Compressão da imagem", description="De 0 a 100, apenas com JPEG ou WebP.")
  edge <- list(type="integer", maximum=3840L, description=paste(
    "Use múltiplos de 16, proporção de 1:3 a 3:1 e de 655.360 a 8.294.400 pixels.",
    "Para 16:9, use 2048 × 1152 ou 3840 × 2160."))
  list(type="object", properties=list(y=edge, h=edge, model_options=list(
    type="object", properties=options, additionalProperties=FALSE)),
    required=list(), additionalProperties=FALSE)
}

.gen_openai_image_size_ok <- function(width, height) {
  pixels <- as.double(width) * height
  width %% 16 == 0 && height %% 16 == 0 && max(width,height) <= 3840 &&
    max(width,height) <= 3 * min(width,height) && pixels >= 655360 && pixels <= 8294400
}

# Imported profiles may narrow the supported options, never expand what the
# HTTP adapter can send. Enforce this even when a profile is pinned or edited.
.gen_openai_image_errors <- function(options, profile) {
  schema <- profile$properties$model_options
  errors <- .gen_schema_errors(options, schema, "/args/model_options")
  if (length(errors)) return(errors)
  format <- options[["output_format"]] %||% "png"
  if (identical(options[["background"]], "transparent") && format == "jpeg")
    return(list(.gen_issue("image_openai_transparency", "/args/model_options/background")))
  if (!is.null(options[["output_compression"]]) && format == "png")
    return(list(.gen_issue("image_openai_compression", "/args/model_options/output_compression")))
  list()
}
