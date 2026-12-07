.base64_alphabet_3d <- "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

base64_3d <- function(bytes) base64_encode_cpp(bytes)

base64_decode_3d <- function(text) {
  text <- gsub("[[:space:]]", "", text)
  if (!nzchar(text)) return(raw())
  chars <- strsplit(text, "", fixed = TRUE)[[1L]]
  pad <- sum(chars == "=")
  scene_assert(length(chars) %% 4L == 0L && pad <= 2L &&
    (!pad || all(tail(chars, pad) == "=")), "Invalid base64 padding")
  values <- match(chars[chars != "="], strsplit(.base64_alphabet_3d, "", fixed = TRUE)[[1L]]) - 1L
  scene_assert(!anyNA(values), "Invalid base64 data")
  m <- matrix(c(values, integer(pad)), 4L)
  v <- m[1L, ] * 262144L + m[2L, ] * 4096L + m[3L, ] * 64L + m[4L, ]
  bytes <- as.raw(rbind(v %/% 65536L, (v %/% 256L) %% 256L, v %% 256L))
  bytes[seq_len(length(bytes) - pad)]
}
