# Authoritative default editorial instructions owned by the installed Genflow package.
# Callers can inspect these prompts, duplicate and customize them per block, or save
# personal templates, while JSON schemas and author data remain protected by contracts.

.gen_prompt_override_keys <- function(content_type) {
  switch(
    as.character(content_type %||% ""),
    screenplay_extract = "screenplay_extract",
    screenplay_analyze = "screenplay_analyze",
    screenplay_develop = "screenplay_develop",
    storyboard_decoupage = c(
      "decoupage_authoring",
      "decoupage_direction",
      "decoupage_scene",
      "decoupage_review",
      "decoupage_repair"
    ),
    stage3d_direction = "stage3d_direction",
    image = "stage3d_image_guide",
    video = "stage3d_video_guide",
    character()
  )
}

.gen_screenplay_edit_default_instructions <- function(action = c("analyze", "develop")) {
  action <- match.arg(action)
  if (action == "analyze") {
    paste(
      "Review this literary screenplay scene by scene in its written language.",
      "Find unclear actions, conflicting narration and action, unexplained changes of place or time,",
      "missing causal links, motivations and continuity of what each character knows.",
      "When the original story is supplied, use it to clarify intent and identify missing events that make the screenplay hard to follow.",
      "For each real problem cite the scene_id and element_id where applicable, state the issue",
      "and suggest the smallest concrete change the audience could see or hear.",
      "Respect intentional ambiguity. Do not ask for production details such as shot angles or lighting.",
      "Return an empty findings array when no correction is needed."
    )
  } else {
    paste(
      "Apply the findings to the supplied screenplay, in its own language.",
      "Return only the edits needed. Address contradictory narration or dialogue directly when appropriate.",
      "Use existing scene and element IDs as anchors. Use new unique IDs for insertions.",
      "For insertions after_id points to an existing sibling; omit it to insert first.",
      "Preserve unaffected passages and the story's intent. Leave production choices to later stages.",
      "An empty edits array means the screenplay needs no changes."
    )
  }
}

.gen_validate_custom_instructions <- function(instructions, arg = "instructions") {
  if (is.null(instructions)) return(NULL)
  if (!.gen_scalar(instructions) || !grepl("\\S", instructions, perl = TRUE))
    stop(arg, " must be a non-empty string.", call. = FALSE)
  instructions
}

.gen_read_bundled_prompt <- function(path) {
  paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
}

#' List the default editorial prompts owned by Genflow
#'
#' Returns the exact built-in editorial instructions used by screenplay and
#' storyboard decoupage prompt builders. Output JSON schemas, examples and
#' structured author data are always appended automatically by each builder so
#' customizations remain schema-safe.
#'
#' @return A named list of prompt specifications, each containing `key`,
#'   `content_type`, `stage`, `label`, `short_label`, `description`, `content`,
#'   and `protected_note`.
#' @export
gen_default_prompts <- function() {
  decoupage_dir <- system.file("storyboard", "v2", "prompts", package = "genflow", mustWork = TRUE)
  read_decoupage <- function(name) .gen_read_bundled_prompt(file.path(decoupage_dir, paste0(name, ".md")))
  list(
    screenplay_extract = list(
      key = "screenplay_extract",
      content_type = "screenplay_extract",
      stage = NULL,
      label = "Roteiro (extração / desenvolvimento)",
      short_label = "Roteiro",
      description = "Instruções enviadas à IA para transformar a história ou ideia original em um roteiro literário estruturado (Genflow Screenplay v1).",
      content = .gen_read_bundled_prompt(.gen_screenplay_file("authoring.md")),
      protected_note = "O schema JSON de saída (Genflow Screenplay v1) e os dados de entrada (modo, idioma e linhas da história) são anexados automaticamente."
    ),
    screenplay_analyze = list(
      key = "screenplay_analyze",
      content_type = "screenplay_analyze",
      stage = NULL,
      label = "Análise de roteiro",
      short_label = "Análise",
      description = "Instruções usadas pela IA para revisar o roteiro cena a cena e produzir achados e sugestões estruturadas.",
      content = .gen_screenplay_edit_default_instructions("analyze"),
      protected_note = "O schema JSON de revisão e os dados de entrada (roteiro e história original) são anexados automaticamente."
    ),
    screenplay_develop = list(
      key = "screenplay_develop",
      content_type = "screenplay_develop",
      stage = NULL,
      label = "Reescrita de roteiro",
      short_label = "Reescrita",
      description = "Instruções usadas pela IA para aplicar as sugestões da análise gerando apenas as edições necessárias no roteiro.",
      content = .gen_screenplay_edit_default_instructions("develop"),
      protected_note = "O schema JSON de alterações e os dados de entrada (roteiro base e análise) são anexados automaticamente."
    ),
    decoupage_authoring = list(
      key = "decoupage_authoring",
      content_type = "storyboard_decoupage",
      stage = "authoring",
      label = "Decupagem · Regras gerais",
      short_label = "Geral",
      description = "Preâmbulo comum aplicado em todas as etapas da decupagem (direção, cenas, revisão e correção).",
      content = read_decoupage("authoring"),
      protected_note = "O schema JSON da etapa, o exemplo estrutural e os dados do roteiro/referências são anexados automaticamente."
    ),
    decoupage_direction = list(
      key = "decoupage_direction",
      content_type = "storyboard_decoupage",
      stage = "direction",
      label = "Decupagem · Direção do filme",
      short_label = "Direção",
      description = "Etapa 1: define estilo visual, fichas de personagens, alturas/escalas 3D, cenários, regras de continuidade e revelações.",
      content = read_decoupage("direction"),
      protected_note = "As regras gerais, o schema JSON de direção, o exemplo e o roteiro completo são anexados automaticamente."
    ),
    decoupage_scene = list(
      key = "decoupage_scene",
      content_type = "storyboard_decoupage",
      stage = "scene",
      label = "Decupagem · Planejamento de cena",
      short_label = "Cena",
      description = "Etapa 2 (executada para cada cena): cria planos, durações, câmera, blocking, atuações, palco 3D, falas, música, efeitos e legendas.",
      content = read_decoupage("scene"),
      protected_note = "As regras gerais, o schema JSON de cena, o exemplo, a direção do filme e a cena atual/anterior são anexados automaticamente."
    ),
    decoupage_review = list(
      key = "decoupage_review",
      content_type = "storyboard_decoupage",
      stage = "review",
      label = "Decupagem · Revisão técnica",
      short_label = "Revisão",
      description = "Etapa 3 (executada para cada cena): audita continuidade, direção de olhar, enquadramento, palco 3D, tempos de fala e revelações.",
      content = read_decoupage("review"),
      protected_note = "As regras gerais, o schema JSON de achados, o exemplo e a cena proposta são anexados automaticamente."
    ),
    decoupage_repair = list(
      key = "decoupage_repair",
      content_type = "storyboard_decoupage",
      stage = "repair",
      label = "Decupagem · Correção de cena",
      short_label = "Correção",
      description = "Etapa 4 (executada quando a revisão ou validação aponta falhas): corrige a cena preservando IDs e decisões válidas.",
      content = read_decoupage("repair"),
      protected_note = "As regras gerais, o schema JSON de cena, o exemplo, os achados da revisão e os diagnósticos são anexados automaticamente."
    )
  )
}
