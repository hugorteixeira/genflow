drama3_catalog_file <- function(path, family = "fish_drama3", architecture = "audiocpp") {
  # A numerical spec.version separates the two relevant string fields.
  uint <- function(n, size = 4L) as.raw(floor(n / 256^(seq_len(size) - 1L)) %% 256)
  string <- function(x) c(uint(nchar(x, type = "bytes"), 8L), charToRaw(x))
  writeBin(c(charToRaw("GGUF"), uint(3), uint(0, 8L), uint(3, 8L),
             string("general.architecture"), uint(8), string(architecture),
             string("audiocpp.model_spec.version"), uint(4), uint(1),
             string("audiocpp.model_spec.family"), uint(8), string(family)), path)
}
