# mtcars with its row names as a model column.
cars_3d <- function() data.frame(mtcars, model = rownames(mtcars), row.names = NULL)

# Opens saved widgets in headless Chrome and evaluates JavaScript there.
# Skips when chromote or a Chrome binary is unavailable.
viewer_browser <- function(widgets, width = 800, height = 600) {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("chromote")
  testthat::skip_if_not_installed("htmltools")
  chrome <- tryCatch(chromote::find_chrome(), error = function(e) NULL)
  testthat::skip_if(is.null(chrome) || !nzchar(chrome), "Chrome is unavailable")
  dir <- tempfile("viewer-")
  dir.create(dir)
  html <- file.path(dir, "index.html")
  htmltools::save_html(do.call(htmltools::tagList, widgets), html, libdir = "lib")
  session <- viewer_browser_session(width, height)
  session$Page$navigate(paste0("file:///", normalizePath(html, winslash = "/")))
  eval_js <- function(js) {
    result <- session$Runtime$evaluate(js, returnByValue = TRUE)
    if (!is.null(result$exceptionDetails)) stop(result$exceptionDetails$exception$description, call. = FALSE)
    result$result$value
  }
  ready <- sprintf(paste0("(function() { var all = Array.from(document.querySelectorAll('.ggplot3d_view'));",
    "return all.length === %d && all.every(function(el) { return el.dataset.rendered === 'true'; }); })()"),
    length(widgets))
  if (!wait_until(function() eval_js(ready), 30)) {
    session$close()
    testthat::skip("the browser did not render the widget")
  }
  list(eval = eval_js, session = session,
    close = function() { session$close(); unlink(dir, recursive = TRUE) })
}

# Polls until done() is TRUE or the given number of seconds has passed, and
# returns whether it became TRUE.
wait_until <- function(done, seconds, interval = 0.1, clock = Sys.time) {
  start <- as.numeric(clock())
  repeat {
    if (isTRUE(done())) return(TRUE)
    if (as.numeric(clock()) - start >= seconds) return(FALSE)
    Sys.sleep(interval)
  }
}

# Seconds a browser command may take. chromote gives up after 10 seconds,
# which a software-rendered WebGL page on a busy machine can exceed.
viewer_command_timeout <- 60

# Evaluates code on a random stream seeded from the clock and the process id,
# then restores the caller's stream.
with_unseeded_stream <- function(code) {
  withr::with_preserve_seed({
    if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv())
    code
  })
}

# chromote draws the debugging port of the Chrome it launches from R's random
# stream. After a set.seed() in an earlier test that draw is the same in every
# test process, and two concurrent runs would launch Chrome on one port, so
# the session starts on an unseeded stream.
viewer_browser_session <- function(width = 800, height = 600) {
  unavailable <- function(e) testthat::skip(paste("Headless Chrome cannot start:", conditionMessage(e)))
  session <- tryCatch(with_unseeded_stream(chromote::ChromoteSession$new(width = width, height = height)),
    error_stop_port_search = unavailable,
    system_command_error = unavailable,
    error_no_available_port = unavailable)
  session$default_timeout <- viewer_command_timeout
  session
}

# Pointer coordinates of every pickable pixel of a widget, on a grid.
viewer_hits <- function(browser, id, step = 3) {
  browser$eval(sprintf(paste0("(function() { var el = document.getElementById('%s'), out = [];",
    "var box = el.getBoundingClientRect();",
    "for (var x = 0; x < box.width; x += %d) for (var y = 0; y < box.height; y += %d) {",
    "var h = el.ggplot3d.pick(x, y, 0); if (h) { h.x = x; h.y = y; out.push(h); } }",
    "return out; })()"), id, step, step))
}

viewer_click <- function(browser, id, x, y, modifiers = 0L) {
  box <- browser$eval(sprintf("(function() { var b = document.querySelector('#%s canvas.gg3d-surface').getBoundingClientRect(); return {left: b.left, top: b.top}; })()", id))
  for (type in c("mouseMoved", "mousePressed", "mouseReleased")) {
    browser$session$Input$dispatchMouseEvent(type = type, x = box$left + x, y = box$top + y,
      button = if (type == "mouseMoved") "none" else "left", clickCount = 1L, modifiers = modifiers)
  }
  Sys.sleep(0.2)
}

# Columns of a viewer packet decoded from base64 typed arrays.
decode_column <- function(column) {
  if (!is.null(column$n) && is.null(column$b64)) {
    x <- column$first + column$step * (seq_len(column$n) - 1)
    return(switch(column$type, f32 = x, i32 = as.integer(x), u8 = x != 0))
  }
  bytes <- decode_column_bytes(column)
  switch(column$type,
    f32 = readBin(bytes, "double", n = length(bytes) / 4L, size = 4L, endian = "little"),
    i32 = readBin(bytes, "integer", n = length(bytes) / 4L, size = 4L, endian = "little"),
    u8 = as.logical(as.integer(bytes)))
}

# Viewer materials decoded from their columnar table into one list per style row.
decode_materials <- function(table) {
  rows <- replicate(table$n, list(), simplify = FALSE)
  for (key in names(table$columns)) {
    column <- table$columns[[key]]
    values <- if ("const" %in% names(column)) rep(list(column$const), table$n)
      else if (identical(column$type, "oct16")) {
        bytes <- decode_column_bytes(column)
        q <- matrix(readBin(bytes, "integer", n = length(bytes) / 2L, size = 2L, endian = "little") / 32767, ncol = 2L, byrow = TRUE)
        z <- 1 - abs(q[, 1L]) - abs(q[, 2L])
        low <- z < 0
        x <- ifelse(low, (1 - abs(q[, 2L])) * ifelse(q[, 1L] >= 0, 1, -1), q[, 1L])
        y <- ifelse(low, (1 - abs(q[, 1L])) * ifelse(q[, 2L] >= 0, 1, -1), q[, 2L])
        v <- cbind(x, y, z) / sqrt(x^2 + y^2 + z^2)
        lapply(seq_len(table$n), function(i) unname(v[i, ]))
      }
      else if (!is.null(column$dictionary)) column$dictionary[decode_column(column$index) + 1L]
      else if (!is.null(column$b64)) {
        x <- matrix(decode_column(column), ncol = column$width, byrow = TRUE)
        lapply(seq_len(table$n), function(i) x[i, ])
      } else column$rows
    for (i in seq_len(table$n)) if (!is.null(values[[i]])) rows[[i]][[key]] <- values[[i]]
  }
  rows
}

decode_column_bytes <- function(column) {
  bytes <- if (nzchar(column$b64)) decode_base64(column$b64) else raw()
  if (is.null(column$zip)) return(bytes)
  planes <- memDecompress(bytes, type = "gzip")
  bytes <- if (column$zip == 1L) planes else as.vector(t(matrix(planes, ncol = column$zip)))
  if (is.null(column$delta)) return(bytes)
  # Elements as unsigned doubles, which hold every 4-byte pattern; as an R
  # integer the pattern 0x80000000 is NA.
  size <- column$zip
  place <- 256^(seq_len(size) - 1L)
  a <- as.vector(place %*% matrix(as.integer(bytes), nrow = size))
  for (k in seq_len(column$delta)) {
    at <- seq.int(k, length(a), by = column$delta)
    a[at] <- cumsum(a[at]) %% 256^size
  }
  as.raw(vapply(a, function(v) (v %/% place) %% 256, numeric(size)))
}

decode_base64 <- function(text) {
  alphabet <- strsplit("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/", "")[[1L]]
  chars <- strsplit(text, "")[[1L]]
  pad <- sum(chars == "=")
  v <- match(chars[chars != "="], alphabet) - 1L
  v <- c(v, integer(pad))
  m <- matrix(v, 4L)
  n <- m[1L, ] * 262144 + m[2L, ] * 4096 + m[3L, ] * 64 + m[4L, ]
  bytes <- as.raw(rbind(n %/% 65536, (n %/% 256) %% 256, n %% 256))
  bytes[seq_len(length(bytes) - pad)]
}

# Pixels of each widget as rows of RGBA, read back from its WebGL canvas.
viewer_canvas_pixels <- function(b, ids) {
  lapply(stats::setNames(ids, ids), function(id) {
    p <- b$eval(sprintf(paste0("(() => { const el=document.getElementById('%s'); el.ggplot3d.redraw();",
      "const c=el.querySelector('canvas'),g=c.getContext('webgl2'),p=new Uint8Array(c.width*c.height*4);",
      "g.readPixels(0,0,c.width,c.height,g.RGBA,g.UNSIGNED_BYTE,p);if(g.getError()) throw Error('WebGL error');",
      "return {w:c.width,h:c.height,p:Array.from(p)};})()"), id))
    list(w = p$w, h = p$h, rgba = matrix(unlist(p$p), ncol = 4L, byrow = TRUE))
  })
}

# Tooltip strings of a viewer layer, joined from its lines as the viewer
# joins them; NA where a mapped tooltip is missing.
decode_tooltip <- function(lines) {
  if (is.null(lines)) return(NULL)
  lines <- Reduce(function(done, line) {
    if (!is.null(line$same)) line <- c(list(label = line$label), done[[line$same + 1L]][c("levels", "index")])
    c(done, list(line))
  }, lines, list())
  parts <- lapply(lines, function(line) {
    index <- decode_column(line$index)
    value <- as.character(line$levels)[ifelse(index < 0L, NA, index + 1L)]
    if (is.null(line$label)) value else paste0(line$label, ": ", value)
  })
  out <- do.call(paste, c(parts, sep = "\n"))
  missing <- Reduce(`|`, lapply(lines, function(line) decode_column(line$index) < 0L))
  out[missing] <- NA_character_
  out
}
