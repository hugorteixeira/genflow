# Local multi-track rendering for genflow-composition scenes via FFmpeg.

.gen_render_part_ms <- function(part) {
  ends <- vapply(part$elements %||% list(), function(e) {
    as.double(e$start_ms %||% 0) + as.double(e$duration_ms %||% 0)
  }, numeric(1))
  max(1, as.double(part$minimum_ms %||% 0), ends)
}

.gen_render_dimensions <- function(resolution, first_scene) {
  dims <- switch(resolution,
    "480p" = c(854L, 480L),
    "720p" = c(1280L, 720L),
    "1080p" = c(1920L, 1080L),
    "vertical_720p" = c(720L, 1280L),
    "vertical_1080p" = c(1080L, 1920L),
    "scene" = c(
      as.integer(first_scene$canvas$width %||% 1920L),
      as.integer(first_scene$canvas$height %||% 1080L)
    ),
    stop("Unsupported resolution preset.", call. = FALSE)
  )
  dims <- pmax(16L, pmin(4096L, dims))
  as.integer(pmax(2L, round(dims / 2) * 2))
}

.gen_render_encode_args <- function(format, quality) {
  threads <- as.character(max(1L, min(4L, suppressWarnings(parallel::detectCores()) %||% 2L)))
  if (format == "webm") {
    video <- switch(quality,
      draft = c("-c:v", "libvpx-vp9", "-deadline", "realtime", "-cpu-used", "8", "-crf", "36", "-b:v", "0"),
      standard = c("-c:v", "libvpx-vp9", "-deadline", "good", "-cpu-used", "4", "-crf", "30", "-b:v", "0"),
      high = c("-c:v", "libvpx-vp9", "-deadline", "good", "-cpu-used", "2", "-crf", "24", "-b:v", "0"),
      stop("Unsupported quality preset.", call. = FALSE)
    )
    bitrate <- switch(quality, draft = "128k", standard = "160k", high = "192k")
    return(c(video, "-row-mt", "1", "-threads", threads, "-pix_fmt", "yuv420p",
             "-c:a", "libopus", "-b:a", bitrate, "-ar", "48000", "-ac", "2"))
  }
  video <- switch(quality,
    draft = c("-c:v", "libx264", "-preset", "veryfast", "-crf", "27"),
    standard = c("-c:v", "libx264", "-preset", "medium", "-crf", "20"),
    high = c("-c:v", "libx264", "-preset", "slow", "-crf", "16"),
    stop("Unsupported quality preset.", call. = FALSE)
  )
  bitrate <- switch(quality, draft = "128k", standard = "192k", high = "256k")
  extra <- if (format %in% c("mp4", "mov")) c("-movflags", "+faststart") else character()
  c(video, "-threads", threads, "-pix_fmt", "yuv420p",
    "-c:a", "aac", "-b:a", bitrate, "-ar", "48000", "-ac", "2", extra)
}

.gen_render_atempo <- function(rate) {
  if (abs(rate - 1) < 1e-6) return(character())
  parts <- character()
  r <- rate
  while (r < 0.5) {
    parts <- c(parts, "atempo=0.5")
    r <- r / 0.5
  }
  while (r > 2.0) {
    parts <- c(parts, "atempo=2.0")
    r <- r / 2.0
  }
  if (abs(r - 1) >= 1e-6) parts <- c(parts, sprintf("atempo=%.6f", r))
  parts
}

.gen_render_audio_delay <- function(start_ms) {
  if (start_ms <= 0) return(character())
  # With atempo, adelay may emit the initial silence with no timestamp.
  # Count *all* samples, including that silence, before atrim/amix can drop it.
  ms <- as.integer(round(start_ms))
  c(sprintf("adelay=%d|%d", ms, ms), "asetpts=N/SR/TB")
}

.gen_render_audio_gain <- function(e) {
  vol <- max(0, min(1, as.double(e$volume %||% 100) / 100))
  dur_s <- as.double(e$duration_ms) / 1000
  f <- e$audio_fades
  in_ms <- as.double(f$in_ms %||% 0)
  out_ms <- as.double(f$out_ms %||% 0)
  in_off <- as.double(f$in_offset_ms %||% 0)
  out_off <- as.double(f$out_offset_ms %||% 0)
  if (in_ms <= 0 && out_ms <= 0) {
    return(sprintf("volume=%.6f", vol))
  }
  if (in_off <= 0 && out_off <= 0) {
    chain <- character()
    if (in_ms > 0) {
      d <- min(in_ms / 1000, dur_s)
      if (d > 0) chain <- c(chain, sprintf("afade=t=in:st=0:d=%.6f", d))
    }
    if (out_ms > 0) {
      d <- min(out_ms / 1000, dur_s)
      st <- max(0, dur_s - d)
      if (d > 0) chain <- c(chain, sprintf("afade=t=out:st=%.6f:d=%.6f", st, d))
    }
    if (abs(vol - 1) >= 1e-6) chain <- c(chain, sprintf("volume=%.6f", vol))
    return(chain)
  }
  in_expr <- if (in_ms > 0) sprintf("((t+%.6f)/%.6f)", in_off / 1000, in_ms / 1000) else "1"
  out_expr <- if (out_ms > 0) sprintf("((%.6f-t+%.6f)/%.6f)", dur_s, out_off / 1000, out_ms / 1000) else "1"
  sprintf("volume='max(0,min(1,min(%s,%s)))*%.6f':eval=frame", in_expr, out_expr, vol)
}

# ---- ASS subtitle & text overlay generator (mirrors Studio preview) ----

.gen_ass_clock <- function(ms) {
  t <- max(0, round(as.double(ms) / 10))
  h <- floor(t / 360000)
  m <- floor(t / 6000) %% 60
  s <- floor(t / 100) %% 60
  cs <- t %% 100
  sprintf("%d:%02d:%02d.%02d", as.integer(h), as.integer(m), as.integer(s), as.integer(cs))
}

.gen_ass_bgr <- function(hex, fallback = "#FFFFFF") {
  h <- if (.gen_scalar(hex) && grepl("^#[0-9A-Fa-f]{6}$", hex)) hex else fallback
  paste0("&H", toupper(substr(h, 6L, 7L)), toupper(substr(h, 4L, 5L)), toupper(substr(h, 2L, 3L)), "&")
}

.gen_ass_escape <- function(s, keep_newlines = FALSE) {
  s <- gsub("\\", "\\\u2060", s, fixed = TRUE)
  s <- gsub("{", "\\{", s, fixed = TRUE)
  s <- gsub("}", "\\}", s, fixed = TRUE)
  if (keep_newlines) {
    s <- gsub("\r\n|\r|\n", "\\N", s, perl = TRUE)
  } else {
    s <- gsub("[\r\n]+", " ", s, perl = TRUE)
  }
  s
}

.gen_ass_accent <- function(cue) {
  if (.gen_scalar(cue$color) && grepl("^#[0-9A-Fa-f]{6}$", cue$color)) return(cue$color)
  palette <- c("#FFD184", "#8FE1C8", "#FFB4C9", "#ABD2FF", "#D8B8FF")
  speaker <- if (.gen_scalar(cue$speaker)) cue$speaker else ""
  codes <- utf8ToInt(enc2utf8(speaker))
  hash <- 0
  for (code in codes) hash <- (hash * 31 + as.double(code)) %% 4294967296
  palette[[as.integer(hash %% length(palette)) + 1L]]
}

.gen_ass_measure <- function(text, size) {
  nchar(text, type = "chars") * size * 0.58
}

.gen_ass_wrap <- function(text, max_width, size) {
  words <- strsplit(text, " ", fixed = TRUE)[[1L]]
  lines <- character()
  line <- ""
  for (word in words) {
    if (nzchar(line) && .gen_ass_measure(paste(line, word), size) > max_width) {
      lines <- c(lines, line)
      line <- ""
    }
    if (.gen_ass_measure(word, size) > max_width) {
      chars <- strsplit(word, "", fixed = TRUE)[[1L]]
      for (ch in chars) {
        if (nzchar(line) && .gen_ass_measure(paste0(line, ch), size) > max_width) {
          lines <- c(lines, line)
          line <- ""
        }
        line <- paste0(line, ch)
      }
    } else {
      line <- if (nzchar(line)) paste(line, word) else word
    }
  }
  if (nzchar(line)) lines <- c(lines, line)
  if (!length(lines)) "" else lines
}

.gen_ass_pages <- function(text) {
  words <- strsplit(trimws(text), "[[:space:]]+", perl = TRUE)[[1L]]
  words <- words[nzchar(words)]
  result <- character()
  page <- ""
  for (word in words) {
    if (nzchar(page) && (nchar(page, type = "chars") + nchar(word, type = "chars") > 86L ||
        (nchar(page, type = "chars") >= 36L && grepl("[.!?…]$", page, perl = TRUE)))) {
      result <- c(result, page)
      page <- ""
    }
    page <- if (nzchar(page)) paste(page, word) else word
  }
  if (nzchar(page)) result <- c(result, page)
  result
}

.gen_ass_subtitle_windows <- function(doc) {
  parts <- list()
  total <- 0
  for (p in doc$parts %||% list()) {
    dur <- .gen_render_part_ms(p)
    parts[[length(parts) + 1L]] <- list(p = p, start = total, duration = dur)
    total <- total + dur
  }
  entries <- list()
  for (cue in doc$subtitles$cues %||% list()) {
    if (!.gen_scalar(cue$text) || !nzchar(trimws(cue$text))) next
    if (!is.numeric(cue$start_ms) || !is.numeric(cue$end_ms) || cue$end_ms <= cue$start_ms) next
    shot <- NULL
    if (.gen_scalar(cue$plan)) {
      matched <- Filter(function(item) identical(item$p$id, cue$plan), parts)
      if (!length(matched)) next
      shot <- matched[[1L]]
    }
    spans <- .gen_ass_pages(cue$text)
    if (!length(spans)) next
    weight <- sum(nchar(spans, type = "chars"))
    duration <- as.double(cue$end_ms) - as.double(cue$start_ms)
    consumed <- 0
    for (page_idx in seq_along(spans)) {
      txt <- spans[[page_idx]]
      from <- round(duration * consumed / weight)
      consumed <- consumed + nchar(txt, type = "chars")
      to <- round(duration * consumed / weight)
      add_entry <- function(st, en) {
        if (en > st) entries[[length(entries) + 1L]] <<- list(start = st, end = en, cue = cue, text = txt, page = page_idx - 1L)
      }
      if (is.null(cue$voice)) {
        anchor <- if (!is.null(shot)) shot$start else 0
        limit <- anchor + if (!is.null(shot)) shot$duration else total
        add_entry(anchor + as.double(cue$start_ms) + from, min(limit, anchor + as.double(cue$start_ms) + to))
        next
      }
      a <- as.double(cue$voice_start_ms %||% 0) + from
      b <- as.double(cue$voice_start_ms %||% 0) + to
      targets <- if (!is.null(shot)) list(shot) else parts
      for (item in targets) {
        for (layer in item$p$elements %||% list()) {
          if (isTRUE(layer$disabled)) next
          if (!identical(layer$role, "voice")) next
          voice_key <- layer$speech_id %||% layer$input %||% layer$id
          if (!identical(voice_key, cue$voice)) next
          rate <- as.double(layer$speed_percent %||% 100) / 100
          st_base <- item$start + as.double(layer$start_ms)
          in_ms <- as.double(layer$in_ms %||% 0)
          lo <- max(a, in_ms)
          hi <- min(b, in_ms + as.double(layer$duration_ms) * rate)
          add_entry(st_base + round((lo - in_ms) / rate), st_base + round((hi - in_ms) / rate))
        }
      }
      for (layer in doc$elements %||% list()) {
        if (isTRUE(layer$disabled)) next
        if (!identical(layer$role, "voice")) next
        voice_key <- layer$speech_id %||% layer$input %||% layer$id
        if (!identical(voice_key, cue$voice)) next
        rate <- as.double(layer$speed_percent %||% 100) / 100
        st_base <- as.double(layer$start_ms %||% 0)
        in_ms <- as.double(layer$in_ms %||% 0)
        lo <- max(a, in_ms)
        hi <- min(b, in_ms + as.double(layer$duration_ms) * rate)
        seg_st <- st_base + round((lo - in_ms) / rate)
        seg_en <- min(total, st_base + round((hi - in_ms) / rate))
        if (!is.null(shot)) {
          seg_st <- max(shot$start, seg_st)
          seg_en <- min(shot$start + shot$duration, seg_en)
        }
        add_entry(seg_st, seg_en)
      }
    }
  }
  if (!length(entries)) return(list())
  ord <- order(
    vapply(entries, function(x) x$cue$id %||% "", character(1)),
    vapply(entries, function(x) x$page, numeric(1)),
    vapply(entries, function(x) x$start, numeric(1))
  )
  entries <- entries[ord]
  merged <- list()
  for (item in entries) {
    n <- length(merged)
    if (n > 0L && identical(merged[[n]]$cue$id, item$cue$id) &&
        identical(merged[[n]]$page, item$page) && item$start <= merged[[n]]$end) {
      merged[[n]]$end <- max(merged[[n]]$end, item$end)
    } else {
      merged[[n + 1L]] <- item
    }
  }
  ord2 <- order(
    vapply(merged, function(x) x$start, numeric(1)),
    vapply(merged, function(x) x$cue$id %||% "", character(1))
  )
  merged[ord2]
}

.gen_ass_rect_path <- function(w, h, r) {
  k <- 0.552285
  r <- min(r, w / 2, h / 2)
  fmt <- function(...) paste(round(c(...), 2), collapse = " ")
  paste(c(
    paste0("m ", fmt(r, 0)),
    paste0("l ", fmt(w - r, 0)),
    paste0("b ", fmt(w - r + k * r, 0, w, r - k * r, w, r)),
    paste0("l ", fmt(w, h - r)),
    paste0("b ", fmt(w, h - r + k * r, w - r + k * r, h, w - r, h)),
    paste0("l ", fmt(r, h)),
    paste0("b ", fmt(r - k * r, h, 0, h - r + k * r, 0, h - r)),
    paste0("l ", fmt(0, r)),
    paste0("b ", fmt(0, r - k * r, r - k * r, 0, r, 0))
  ), collapse = " ")
}

.gen_render_ass_build <- function(scenes, width, height, burn_subtitles = TRUE) {
  fonts <- list(sans = "Noto Sans", serif = "Noto Serif", rounded = "Manrope")
  metrics <- list(sans = c(1.124, 0.395), serif = c(1.069, 0.389), rounded = c(1.066, 0.30))
  defaults <- list(font = "sans", size_pct = 4.2, color = "#FFF9EB", background = "#172335", opacity = 86, show_speaker = TRUE)

  events <- character()
  add_dialogue <- function(layer, start_ms, end_ms, style_name, tags, text) {
    s_clk <- .gen_ass_clock(start_ms)
    e_clk <- .gen_ass_clock(end_ms)
    if (identical(s_clk, e_clk)) return()
    events[[length(events) + 1L]] <<- paste0(
      "Dialogue: ", layer, ",", s_clk, ",", e_clk, ",", style_name, ",,0,0,0,,{", tags, "}", text
    )
  }
  add_rect <- function(layer, start_ms, end_ms, x, y, w, h, r, color, opacity) {
    alpha <- sprintf("%02X", as.integer(max(0, min(255, round(255 * (1 - opacity / 100))))))
    tags <- paste0("\\an7\\pos(", round(x, 2), ",", round(y, 2), ")\\p1\\bord0\\shad0\\1c", .gen_ass_bgr(color), "\\1a&H", alpha, "&")
    add_dialogue(layer, start_ms, end_ms, "Default", tags, .gen_ass_rect_path(w, h, r))
  }

  emit_text_overlay <- function(e, base_offset, max_end, base_layer) {
    if (isTRUE(e$disabled)) return()
    if (!identical(e$role, "title") && !identical(e$role, "caption") && !identical(e$role, "text")) return()
    txt <- e$text %||% ""
    if (!.gen_scalar(txt) || !nzchar(trimws(txt))) return()
    st <- base_offset + as.double(e$start_ms)
    en <- min(max_end, st + as.double(e$duration_ms))
    if (en <= st) return()
    px <- width * as.double(e$x %||% 50) / 100
    py <- height * as.double(e$y %||% 50) / 100
    box_w <- max(60, width * as.double(e$width %||% 90) / 100)
    fsize <- round(height * if (identical(e$role, "title")) 0.056 else 0.038, 2)
    raw_lines <- unlist(lapply(strsplit(txt, "\r\n|\r|\n", perl = TRUE)[[1L]], function(line) {
      if (!nzchar(trimws(line))) "" else .gen_ass_wrap(line, box_w, fsize)
    }), use.names = FALSE)
    if (identical(e$role, "caption")) {
      pad_x <- fsize * 0.45
      pad_y <- fsize * 0.30
      text_w <- max(vapply(raw_lines, .gen_ass_measure, numeric(1), size = fsize), fsize * 2)
      rect_w <- min(box_w, text_w + pad_x * 2)
      rect_h <- length(raw_lines) * fsize * 1.22 + pad_y * 2
      add_rect(base_layer, st, en, px - rect_w / 2, py - rect_h / 2, rect_w, rect_h, fsize * 0.16, "#0A0B0D", 77)
    }
    bold_tag <- if (identical(e$role, "title")) "\\b1" else "\\b0"
    tags <- paste0("\\an5\\pos(", round(px, 2), ",", round(py, 2), ")\\fnNoto Sans", bold_tag,
                   "\\fs", round(fsize * 1.35, 2), "\\1c&HFFFFFF&\\3c&H000000&\\bord2.2\\shad1.5")
    add_dialogue(base_layer + 1L, st, en, "Overlay", tags, paste(vapply(raw_lines, .gen_ass_escape, character(1)), collapse = "\\N"))
  }

  scene_offset <- 0
  for (doc in scenes) {
    part_offset <- 0
    for (p in doc$parts %||% list()) {
      dur <- .gen_render_part_ms(p)
      for (e in p$elements %||% list()) {
        emit_text_overlay(e, scene_offset + part_offset, scene_offset + part_offset + dur, 2L)
      }
      part_offset <- part_offset + dur
    }
    for (e in doc$elements %||% list()) {
      emit_text_overlay(e, scene_offset, scene_offset + part_offset, 4L)
    }

    if (isTRUE(burn_subtitles) && is.list(doc$subtitles) && identical(doc$subtitles$format, "genflow-subtitles") && length(doc$subtitles$cues)) {
      style <- utils::modifyList(defaults, doc$subtitles$style %||% list())
      font_key <- if (style$font %in% names(fonts)) style$font else "sans"
      font_name <- fonts[[font_key]]
      ad <- metrics[[font_key]]
      ascent <- ad[[1L]]
      descent <- ad[[2L]]
      clips <- .gen_ass_subtitle_windows(doc)
      n_clips <- length(clips)
      first <- 1L
      while (first <= n_clips) {
        end_t <- clips[[first]]$end
        nxt <- first + 1L
        while (nxt <= n_clips && clips[[nxt]]$start < end_t) {
          end_t <- max(end_t, clips[[nxt]]$end)
          nxt <- nxt + 1L
        }
        group <- clips[first:(nxt - 1L)]
        free <- numeric()
        slots <- integer(length(group))
        for (gi in seq_along(group)) {
          lane <- which(free <= group[[gi]]$start)
          if (length(lane)) {
            slots[[gi]] <- lane[[1L]] - 1L
            free[[lane[[1L]]]] <- group[[gi]]$end
          } else {
            slots[[gi]] <- length(free)
            free <- c(free, group[[gi]]$end)
          }
        }
        columns <- if (length(free) >= 3L && width / height >= 1.2) 2L else 1L
        rows <- as.integer(ceiling(length(free) / columns))
        gap <- height * 0.014
        band <- width * 0.90
        col_w <- (band - gap * (columns - 1L)) / columns
        size <- height * as.double(style$size_pct) / 100
        make_boxes <- function(sz) {
          lapply(group, function(item) {
            padding <- sz * 0.42
            label_sz <- sz * 0.68
            avail <- max(sz * 2, col_w - padding * 2 - sz * 0.18)
            lines <- .gen_ass_wrap(item$text, avail, sz)
            speaker <- if (isTRUE(style$show_speaker) && .gen_scalar(item$cue$speaker)) item$cue$speaker else ""
            label_lines <- if (nzchar(speaker)) .gen_ass_wrap(speaker, avail, label_sz) else character()
            w_text <- max(c(
              vapply(lines, .gen_ass_measure, numeric(1), size = sz),
              vapply(label_lines, .gen_ass_measure, numeric(1), size = label_sz),
              sz * 2
            ))
            bw <- min(col_w, w_text + padding * 2 + sz * 0.18)
            bh <- padding * 1.6 + length(lines) * sz * 1.19 + length(label_lines) * label_sz * 1.25
            list(size = sz, padding = padding, label_size = label_sz, lines = lines, label_lines = label_lines, width = bw, height = bh)
          })
        }
        boxes <- make_boxes(size)
        row_heights <- function(bxs) {
          vapply(seq_len(rows) - 1L, function(r) {
            idx <- which(floor(slots / columns) == r)
            if (length(idx)) max(vapply(bxs[idx], `[[`, numeric(1), "height")) else 0
          }, numeric(1))
        }
        heights <- row_heights(boxes)
        while (sum(heights) + gap * (rows - 1L) > height * 0.78 && size > height * 0.008) {
          size <- size * 0.9
          boxes <- make_boxes(size)
          heights <- row_heights(boxes)
        }
        for (gi in seq_along(group)) {
          box <- boxes[[gi]]
          item <- group[[gi]]
          row_idx <- as.integer(floor(slots[[gi]] / columns))
          col_idx <- as.integer(slots[[gi]] %% columns)
          below <- if (row_idx > 0L) sum(heights[seq_len(row_idx)] + gap) else 0
          bottom <- height * 0.945 - below
          center <- width * 0.05 + col_w / 2 + col_idx * (col_w + gap)
          bx <- center - box$width / 2
          by <- bottom - box$height
          st <- scene_offset + item$start
          en <- scene_offset + item$end
          add_rect(0L, st, en, bx, by, box$width, box$height, box$size * 0.27, style$background, as.double(style$opacity))
          add_rect(0L, st, en, bx + box$size * 0.16, by + box$padding, box$size * 0.085, max(1, box$height - box$padding * 2), box$size * 0.04, .gen_ass_accent(item$cue), 100)
          ty <- by + box$padding * 0.76
          tx <- bx + box$padding + box$size * 0.13
          for (ltxt in box$label_lines) {
            tags <- paste0("\\an7\\pos(", round(tx, 2), ",", round(ty + box$label_size * (0.87 - ascent), 2), ")\\fn", font_name, "\\b1\\fs", round(box$label_size * (ascent + descent), 2), "\\1c", .gen_ass_bgr(.gen_ass_accent(item$cue)))
            add_dialogue(1L, st, en, "Default", tags, .gen_ass_escape(ltxt))
            ty <- ty + box$label_size * 1.25
          }
          for (ltxt in box$lines) {
            tags <- paste0("\\an7\\pos(", round(tx, 2), ",", round(ty + box$size * (0.87 - ascent), 2), ")\\fn", font_name, "\\b1\\fs", round(box$size * (ascent + descent), 2), "\\1c", .gen_ass_bgr(style$color))
            add_dialogue(1L, st, en, "Default", tags, .gen_ass_escape(ltxt))
            ty <- ty + box$size * 1.19
          }
        }
        first <- nxt
      }
    }
    scene_offset <- scene_offset + part_offset
  }

  if (!length(events)) return(NULL)
  header <- c(
    "[Script Info]",
    "ScriptType: v4.00+",
    "WrapStyle: 2",
    "ScaledBorderAndShadow: yes",
    paste0("PlayResX: ", width),
    paste0("PlayResY: ", height),
    "",
    "[V4+ Styles]",
    "Format: Name, Fontname, Fontsize, PrimaryColour, SecondaryColour, OutlineColour, BackColour, Bold, Italic, Underline, StrikeOut, ScaleX, ScaleY, Spacing, Angle, BorderStyle, Outline, Shadow, Alignment, MarginL, MarginR, MarginV, Encoding",
    "Style: Default,Noto Sans,40,&H00FFFFFF,&H00FFFFFF,&H00000000,&H00000000,-1,0,0,0,100,100,0,0,1,0,0,7,0,0,0,1",
    "Style: Overlay,Noto Sans,40,&H00FFFFFF,&H00FFFFFF,&H00000000,&H80000000,0,0,0,0,100,100,0,0,1,2,1.5,5,0,0,0,1",
    "",
    "[Events]",
    "Format: Layer, Start, End, Style, Name, MarginL, MarginR, MarginV, Effect, Text"
  )
  paste(c(header, events), collapse = "\n")
}

.gen_image_motions <- c("push_in", "pull_out", "pan_left", "pan_right")

# The viewport stays inside the fitted image, including for portrait stills.
# Generate all frames from the first frame, scaling the source just once.
.gen_render_motion <- function(motion, idx, path, w, h, fps, seconds, start, label, probe) {
  if (!.gen_scalar(motion) || !motion %in% .gen_image_motions) .gen_stop("scene_document")
  meta <- probe(path, "image")
  fit <- min(w / meta$width, h / meta$height)
  dims <- pmax(2L, as.integer(round(c(meta$width, meta$height) * fit)))
  count <- max(1L, ceiling(seconds * fps))
  progress <- sprintf("(0.5-0.5*cos(PI*on/%d))", max(1L,count-1L))
  zoom <- switch(motion, push_in = paste0("1+0.08*",progress),
                 pull_out = paste0("1.08-0.08*",progress), "1.08")
  center <- switch(motion, pan_right = progress, pan_left = paste0("(1-",progress,")"), "0.5")
  sprintf(paste0("[%d:v]trim=end_frame=1,scale=%d:%d,format=yuva444p,",
    "zoompan=z='%s':x='(iw-iw/zoom)*%s':y='(ih-ih/zoom)/2':d=%d:s=%dx%d:fps=%d,",
    "setpts=PTS-STARTPTS+%.6f/TB,setsar=1,format=rgba[%s]"),
    idx, min(4096L,2L*dims[1]),min(4096L,2L*dims[2]),zoom,center,count,dims[1],dims[2],fps,start,label)
}

.gen_render_part <- function(part, width, height, fps, resolve_asset, probe_cache, scratch, index, budget) {
  dur_ms <- .gen_render_part_ms(part)
  dur_s <- dur_ms / 1000
  dur_str <- sprintf("%.6f", dur_s)

  inputs <- c(
    "-f", "lavfi", "-t", dur_str, "-i", sprintf("color=c=0x151a20:s=%dx%d:r=%d", width, height, fps),
    "-f", "lavfi", "-t", dur_str, "-i", "anullsrc=r=48000:cl=stereo"
  )
  next_idx <- 2L
  v_filters <- character()
  a_filters <- character()
  v_cur <- "0:v"
  v_step <- 0L
  a_labels <- character()

  for (e in part$elements %||% list()) {
    if (isTRUE(e$disabled)) next
    role <- e$role %||% ""
    if (role %in% c("title", "caption", "text")) next
    if (is.null(e$asset_id)) stop("Scene element '", e$name %||% e$id, "' has no media asset.", call. = FALSE)
    media_path <- resolve_asset(e$asset_id)
    start_ms <- as.double(e$start_ms %||% 0)
    layer_ms <- as.double(e$duration_ms %||% 1)
    start_s <- start_ms / 1000
    layer_s <- layer_ms / 1000
    end_ms <- start_ms + layer_ms
    end_s <- end_ms / 1000
    in_s <- as.double(e$in_ms %||% 0) / 1000
    speed <- as.double(e$speed_percent %||% 100) / 100
    src_dur_s <- layer_s * speed

    if (role %in% c("image", "character", "video")) {
      idx <- next_idx
      next_idx <- next_idx + 1L
      box_w <- max(2L, as.integer(round(width * as.double(e$width %||% 100) / 100)))
      x_pct <- as.double(e$x %||% 50)
      y_pct <- as.double(e$y %||% 50)
      v_step <- v_step + 1L
      scaled <- paste0("vs", v_step)
      out_v <- paste0("vc", v_step)
      enable_expr <- if (end_ms >= dur_ms - 1) sprintf("gte(t,%.6f)", start_s) else sprintf("gte(t,%.6f)*lt(t,%.6f)", start_s, end_s)

      if (role == "video") {
        inputs <- c(inputs, "-i", media_path)
        v_filters <- c(v_filters, sprintf(
          "[%d:v]trim=start=%.6f:duration=%.6f,setpts=(PTS-STARTPTS)/%.6f+%.6f/TB,fps=%d,scale=w=%d:h=%d:force_original_aspect_ratio=decrease,setsar=1,format=rgba[%s]",
          idx, in_s, src_dur_s, speed, start_s, fps, box_w, height, scaled
        ))
        meta <- probe_cache(media_path, "video")
        if (isTRUE(meta$has_audio) && as.double(e$volume %||% 100) > 0) {
          al <- paste0("a", length(a_labels) + 1L)
          chain <- c(
            "aformat=sample_fmts=fltp:sample_rates=48000:channel_layouts=stereo",
            sprintf("atrim=start=%.6f:duration=%.6f", in_s, src_dur_s),
            "asetpts=PTS-STARTPTS",
            .gen_render_atempo(speed),
            .gen_render_audio_gain(e),
            .gen_render_audio_delay(start_ms),
            sprintf("atrim=0:%.6f", dur_s),
            sprintf("apad=whole_dur=%.6f", dur_s)
          )
          a_filters <- c(a_filters, paste0("[", idx, ":a]", paste(chain, collapse = ","), "[", al, "]"))
          a_labels <- c(a_labels, al)
        }
      } else if (!is.null(e$image_motion)) {
        inputs <- c(inputs, "-i", media_path)
        v_filters <- c(v_filters,.gen_render_motion(e$image_motion,idx,media_path,box_w,height,
                                                   fps,layer_s,start_s,scaled,probe_cache))
      } else {
        inputs <- c(inputs, "-loop", "1", "-framerate", as.character(fps), "-t", sprintf("%.6f", layer_s), "-i", media_path)
        v_filters <- c(v_filters, sprintf(
          "[%d:v]setpts=PTS-STARTPTS+%.6f/TB,scale=w=%d:h=%d:force_original_aspect_ratio=decrease,setsar=1,format=rgba[%s]",
          idx, start_s, box_w, height, scaled
        ))
      }
      v_filters <- c(v_filters, sprintf(
        "[%s][%s]overlay=x='round(W*%.4f/100-w/2)':y='round(H*%.4f/100-h/2)':eof_action=pass:shortest=0:enable='%s'[%s]",
        v_cur, scaled, x_pct, y_pct, enable_expr, out_v
      ))
      v_cur <- out_v
    } else if (role %in% c("voice", "music", "sound")) {
      if (as.double(e$volume %||% 100) <= 0) next
      idx <- next_idx
      next_idx <- next_idx + 1L
      inputs <- c(inputs, "-i", media_path)
      al <- paste0("a", length(a_labels) + 1L)
      chain <- c(
        "aformat=sample_fmts=fltp:sample_rates=48000:channel_layouts=stereo",
        sprintf("atrim=start=%.6f:duration=%.6f", in_s, src_dur_s),
        "asetpts=PTS-STARTPTS",
        .gen_render_atempo(speed),
        .gen_render_audio_gain(e),
        .gen_render_audio_delay(start_ms),
        sprintf("atrim=0:%.6f", dur_s),
        sprintf("apad=whole_dur=%.6f", dur_s)
      )
      a_filters <- c(a_filters, paste0("[", idx, ":a]", paste(chain, collapse = ","), "[", al, "]"))
      a_labels <- c(a_labels, al)
    }
  }

  v_filters <- c(v_filters, sprintf("[%s]fps=%d,format=yuv420p[vout]", v_cur, fps))
  if (length(a_labels)) {
    mix_in <- paste0("[1:a]", paste0("[", a_labels, "]", collapse = ""))
    a_filters <- c(a_filters, sprintf(
      "%samix=inputs=%d:duration=first:dropout_transition=0:normalize=0,alimiter=limit=0.98:attack=5:release=50[aout]",
      mix_in, length(a_labels) + 1L
    ))
    a_map <- "[aout]"
  } else {
    a_map <- "1:a"
  }

  filter_graph <- paste(c(v_filters, a_filters), collapse = ";")
  out_name <- sprintf("part-%04d.mkv", index)
  out_path <- file.path(scratch, out_name)
  threads <- as.character(max(1L, min(4L, suppressWarnings(parallel::detectCores()) %||% 2L)))

  .gen_video_ffmpeg(c(
    inputs,
    "-filter_complex", filter_graph,
    "-map", "[vout]", "-map", a_map,
    "-t", dur_str,
    "-c:v", "libx264", "-preset", "ultrafast", "-crf", "14", "-threads", threads, "-pix_fmt", "yuv420p",
    "-c:a", "pcm_s16le", "-ar", "48000", "-ac", "2",
    out_path
  ), budget)
  out_name
}

.gen_render_scene_tracks <- function(part_segments, scene_elements, dur_ms, width, height, fps, resolve_asset, probe_cache, scratch, scene_index, budget) {
  dur_s <- dur_ms / 1000
  dur_str <- sprintf("%.6f", dur_s)

  list_name <- sprintf("scene-%04d-parts.txt", scene_index)
  writeLines(sprintf("file '%s'", part_segments), file.path(scratch, list_name), useBytes = TRUE)

  inputs <- c("-f", "concat", "-safe", "1", "-i", list_name)
  next_idx <- 1L
  v_filters <- character()
  a_filters <- character()
  v_cur <- "0:v"
  v_step <- 0L
  a_labels <- character()

  for (e in scene_elements) {
    if (isTRUE(e$disabled)) next
    role <- e$role %||% ""
    if (role %in% c("title", "caption", "text")) next
    start_ms <- as.double(e$start_ms %||% 0)
    if (start_ms >= dur_ms) next
    if (is.null(e$asset_id)) stop("Scene element '", e$name %||% e$id, "' has no media asset.", call. = FALSE)
    media_path <- resolve_asset(e$asset_id)
    layer_ms <- as.double(e$duration_ms %||% 1)
    start_s <- start_ms / 1000
    layer_s <- layer_ms / 1000
    end_ms <- min(dur_ms, start_ms + layer_ms)
    end_s <- end_ms / 1000
    vis_dur_s <- max(0.001, end_s - start_s)
    in_s <- as.double(e$in_ms %||% 0) / 1000
    speed <- as.double(e$speed_percent %||% 100) / 100
    src_dur_s <- layer_s * speed

    if (role %in% c("image", "character", "video")) {
      idx <- next_idx
      next_idx <- next_idx + 1L
      box_w <- max(2L, as.integer(round(width * as.double(e$width %||% 100) / 100)))
      x_pct <- as.double(e$x %||% 50)
      y_pct <- as.double(e$y %||% 50)
      v_step <- v_step + 1L
      scaled <- paste0("vs", v_step)
      out_v <- paste0("vc", v_step)
      enable_expr <- if (end_ms >= dur_ms - 1) sprintf("gte(t,%.6f)", start_s) else sprintf("gte(t,%.6f)*lt(t,%.6f)", start_s, end_s)

      if (role == "video") {
        inputs <- c(inputs, "-i", media_path)
        v_filters <- c(v_filters, sprintf(
          "[%d:v]trim=start=%.6f:duration=%.6f,setpts=(PTS-STARTPTS)/%.6f+%.6f/TB,fps=%d,scale=w=%d:h=%d:force_original_aspect_ratio=decrease,setsar=1,format=rgba[%s]",
          idx, in_s, src_dur_s, speed, start_s, fps, box_w, height, scaled
        ))
        meta <- probe_cache(media_path, "video")
        if (isTRUE(meta$has_audio) && as.double(e$volume %||% 100) > 0) {
          al <- paste0("a", length(a_labels) + 1L)
          chain <- c(
            "aformat=sample_fmts=fltp:sample_rates=48000:channel_layouts=stereo",
            sprintf("atrim=start=%.6f:duration=%.6f", in_s, src_dur_s),
            "asetpts=PTS-STARTPTS",
            .gen_render_atempo(speed),
            .gen_render_audio_gain(e),
            .gen_render_audio_delay(start_ms),
            sprintf("atrim=0:%.6f", dur_s),
            sprintf("apad=whole_dur=%.6f", dur_s)
          )
          a_filters <- c(a_filters, paste0("[", idx, ":a]", paste(chain, collapse = ","), "[", al, "]"))
          a_labels <- c(a_labels, al)
        }
      } else if (!is.null(e$image_motion)) {
        inputs <- c(inputs, "-i", media_path)
        v_filters <- c(v_filters,.gen_render_motion(e$image_motion,idx,media_path,box_w,height,
                                                   fps,vis_dur_s,start_s,scaled,probe_cache))
      } else {
        inputs <- c(inputs, "-loop", "1", "-framerate", as.character(fps), "-t", sprintf("%.6f", vis_dur_s), "-i", media_path)
        v_filters <- c(v_filters, sprintf(
          "[%d:v]setpts=PTS-STARTPTS+%.6f/TB,scale=w=%d:h=%d:force_original_aspect_ratio=decrease,setsar=1,format=rgba[%s]",
          idx, start_s, box_w, height, scaled
        ))
      }
      v_filters <- c(v_filters, sprintf(
        "[%s][%s]overlay=x='round(W*%.4f/100-w/2)':y='round(H*%.4f/100-h/2)':eof_action=pass:shortest=0:enable='%s'[%s]",
        v_cur, scaled, x_pct, y_pct, enable_expr, out_v
      ))
      v_cur <- out_v
    } else if (role %in% c("voice", "music", "sound")) {
      if (as.double(e$volume %||% 100) <= 0) next
      idx <- next_idx
      next_idx <- next_idx + 1L
      inputs <- c(inputs, "-i", media_path)
      al <- paste0("a", length(a_labels) + 1L)
      chain <- c(
        "aformat=sample_fmts=fltp:sample_rates=48000:channel_layouts=stereo",
        sprintf("atrim=start=%.6f:duration=%.6f", in_s, src_dur_s),
        "asetpts=PTS-STARTPTS",
        .gen_render_atempo(speed),
        .gen_render_audio_gain(e),
        .gen_render_audio_delay(start_ms),
        sprintf("atrim=0:%.6f", dur_s),
        sprintf("apad=whole_dur=%.6f", dur_s)
      )
      a_filters <- c(a_filters, paste0("[", idx, ":a]", paste(chain, collapse = ","), "[", al, "]"))
      a_labels <- c(a_labels, al)
    }
  }

  if (v_step == 0L && !length(a_labels)) return(part_segments)

  if (v_step > 0L) {
    v_filters <- c(v_filters, sprintf("[%s]fps=%d,format=yuv420p[vout]", v_cur, fps))
    v_map <- "[vout]"
  } else {
    v_map <- "0:v"
  }
  if (length(a_labels)) {
    mix_in <- paste0("[0:a]", paste0("[", a_labels, "]", collapse = ""))
    a_filters <- c(a_filters, sprintf(
      "%samix=inputs=%d:duration=first:dropout_transition=0:normalize=0,alimiter=limit=0.98:attack=5:release=50[aout]",
      mix_in, length(a_labels) + 1L
    ))
    a_map <- "[aout]"
  } else {
    a_map <- "0:a"
  }

  filter_graph <- paste(c(v_filters, a_filters), collapse = ";")
  out_name <- sprintf("scene-%04d.mkv", scene_index)
  threads <- as.character(max(1L, min(4L, suppressWarnings(parallel::detectCores()) %||% 2L)))

  .gen_video_ffmpeg(c(
    inputs,
    "-filter_complex", filter_graph,
    "-map", v_map, "-map", a_map,
    "-t", dur_str,
    "-c:v", if (v_step > 0L) c("libx264", "-preset", "ultrafast", "-crf", "14", "-threads", threads, "-pix_fmt", "yuv420p") else "copy",
    "-c:a", "pcm_s16le", "-ar", "48000", "-ac", "2",
    out_name
  ), budget, wd = scratch)
  out_name
}

#' Render one or more Genflow scene compositions into a video file
#'
#' Renders an ordered list of `genflow-composition` scene documents (images,
#' videos, voices, music, sound effects, trims, speeds, audio fades, text
#' overlays and burned-in subtitles) into one playable video using FFmpeg.
#' Image and character layers can specify `image_motion` as `push_in`,
#' `pull_out`, `pan_left` or `pan_right`. Omit it for a static frame.
#' The camera moves over the layer's duration, cropping up to an 8% zoom.
#'
#' @param scenes A `genflow-composition` list, a list of composition documents,
#'   or a character vector of JSON file paths.
#' @param assets Optional named list or character vector mapping `asset_id`
#'   identifiers inside the scene documents to local media file paths.
#' @param format Output container extension: `"mp4"`, `"mkv"`, `"webm"`, or `"mov"`.
#' @param resolution Target resolution preset (`"scene"`, `"480p"`, `"720p"`,
#'   `"1080p"`, `"vertical_720p"`, `"vertical_1080p"`). `"scene"` uses the first
#'   scene's canvas dimensions.
#' @param fps Output frame rate (`24`, `25`, `30`, or `60`).
#' @param quality Encoding quality preset (`"draft"`, `"standard"`, or `"high"`).
#' @param burn_subtitles Whether to burn scene subtitle tracks into the video.
#' @param normalize_audio Whether to normalize the final stereo mix for speech
#'   (target -16 LUFS, true peak limit -1.5 dBTP). Defaults to no processing.
#' @inheritParams gen_video_compose
#' @return A common Genflow video result pointing to the rendered video file.
#' @export
gen_video_render <- function(scenes, assets = list(), format = "mp4", resolution = "scene",
                             fps = 24L, quality = "standard", burn_subtitles = TRUE,
                             directory = NULL, label = NULL, persist = TRUE, timeout = 600,
                             normalize_audio = FALSE) {
  format <- tolower(as.character(format)[1L])
  if (!.gen_scalar(format) || !format %in% c("mp4", "mkv", "webm", "mov")) {
    stop("Unsupported video format; choose mp4, mkv, webm or mov.", call. = FALSE)
  }
  if (!.gen_scalar(resolution) || !resolution %in% c("scene", "480p", "720p", "1080p", "vertical_720p", "vertical_1080p")) {
    stop("Unsupported resolution preset.", call. = FALSE)
  }
  fps <- as.integer(fps)
  if (length(fps) != 1L || is.na(fps) || !fps %in% c(24L, 25L, 30L, 60L)) {
    stop("Unsupported frame rate; choose 24, 25, 30 or 60.", call. = FALSE)
  }
  if (!.gen_scalar(quality) || !quality %in% c("draft", "standard", "high")) {
    stop("Unsupported quality preset; choose draft, standard or high.", call. = FALSE)
  }
  if (!is.logical(burn_subtitles) || length(burn_subtitles) != 1L || is.na(burn_subtitles)) {
    stop("burn_subtitles must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.logical(normalize_audio) || length(normalize_audio) != 1L || is.na(normalize_audio)) {
    stop("normalize_audio must be TRUE or FALSE.", call. = FALSE)
  }

  if (is.character(scenes)) {
    if (!length(scenes) || anyNA(scenes)) stop("Supply one to 100 scene documents.", call. = FALSE)
    scenes <- lapply(scenes, function(p) {
      if (!file.exists(p)) stop("Scene document not found: ", p, call. = FALSE)
      jsonlite::fromJSON(p, simplifyVector = FALSE)
    })
  } else if (is.list(scenes) && identical(scenes$format, "genflow-composition")) {
    scenes <- list(scenes)
  }
  if (!is.list(scenes) || !length(scenes) || length(scenes) > 100L) {
    stop("Supply one to 100 scene documents.", call. = FALSE)
  }
  for (i in seq_along(scenes)) {
    doc <- scenes[[i]]
    if (!is.list(doc) || !identical(doc$format, "genflow-composition") || !identical(doc$layout, "timed")) {
      stop("Scene ", i, " must be a timed genflow-composition document.", call. = FALSE)
    }
  }

  total_parts <- sum(vapply(scenes, function(d) length(d$parts %||% list()), integer(1)))
  if (total_parts < 1L) stop("Scenes contain no plans to render.", call. = FALSE)
  total_ms <- sum(vapply(scenes, function(d) sum(vapply(d$parts %||% list(), .gen_render_part_ms, numeric(1))), numeric(1)))
  if (total_ms > 3600 * 1000) stop("Total rendered video duration is limited to one hour.", call. = FALSE)

  .gen_sound_tools()
  budget <- .gen_video_budget(timeout)
  dims <- .gen_render_dimensions(resolution, scenes[[1L]])
  width <- dims[[1L]]
  height <- dims[[2L]]

  asset_map <- if (is.character(assets)) as.list(assets) else assets
  resolve_asset <- function(id) {
    path <- if (is.list(asset_map) && id %in% names(asset_map)) asset_map[[id]] else id
    if (!.gen_scalar(path) || !file.exists(path)) stop("Media file not found for asset: ", id, call. = FALSE)
    normalizePath(path, winslash = "/", mustWork = TRUE)
  }
  probes <- new.env(parent = emptyenv())
  probe_cache <- function(path, kind) {
    key <- paste(kind, path, sep = "|")
    if (!exists(key, envir = probes, inherits = FALSE)) {
      probes[[key]] <- .gen_video_probe(path, kind, budget(), formats = c("mp4", "mkv", "webm", "mov"))
    }
    probes[[key]]
  }

  scratch <- tempfile("video-render-")
  dir.create(scratch, recursive = TRUE)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)

  segment_names <- character()
  part_idx <- 0L
  for (si in seq_along(scenes)) {
    doc <- scenes[[si]]
    scene_segs <- character()
    scene_dur_ms <- 0
    for (p in doc$parts %||% list()) {
      part_idx <- part_idx + 1L
      seg <- .gen_render_part(p, width, height, fps, resolve_asset, probe_cache, scratch, part_idx, budget)
      scene_segs <- c(scene_segs, seg)
      scene_dur_ms <- scene_dur_ms + .gen_render_part_ms(p)
    }
    scene_els <- doc$elements %||% list()
    if (length(scene_els) && length(scene_segs)) {
      merged <- .gen_render_scene_tracks(scene_segs, scene_els, scene_dur_ms, width, height, fps, resolve_asset, probe_cache, scratch, si, budget)
      # Only the merged scene is read by the final concat. Drop the private
      # intermediate segments now instead of keeping two copies of the film.
      if (!identical(merged, scene_segs)) unlink(file.path(scratch, scene_segs))
      scene_segs <- merged
    }
    segment_names <- c(segment_names, scene_segs)
  }

  manifest_path <- file.path(scratch, "concat.txt")
  writeLines(sprintf("file '%s'", segment_names), manifest_path, useBytes = TRUE)

  ass_text <- .gen_render_ass_build(scenes, width, height, burn_subtitles = burn_subtitles)
  vf_args <- character()
  if (!is.null(ass_text)) {
    writeLines(enc2utf8(ass_text), file.path(scratch, "episode.ass"), useBytes = TRUE)
    vf_args <- c("-vf", "ass=episode.ass")
  }

  out_name <- paste0("rendered.", format)
  out_path <- file.path(scratch, out_name)
  .gen_video_ffmpeg(c(
    "-f", "concat", "-safe", "1", "-i", "concat.txt",
    vf_args,
    if (normalize_audio) c("-af", "loudnorm=I=-16:TP=-1.5:LRA=11"),
    .gen_render_encode_args(format, quality),
    out_name
  ), budget, wd = scratch)

  .gen_video_local_result(out_path, directory, label, persist, budget, extension = format)
}
