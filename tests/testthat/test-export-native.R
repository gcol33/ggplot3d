read_code_3d <- function(file) paste(readLines(file, warn = FALSE), collapse = "\n")

native_plot <- function() {
  d <- data.frame(x = 1:3, y = c(1, 3, 2), z = c(2, 1, 3), label = c("<one>&\"", "two", "three"))
  ggplot2::ggplot(d, ggplot2::aes(x, y, z = z, tooltip = label)) + geom_point_3d() +
    geom_path_3d() + coord_3d()
}

test_that("the shared base64 codec preserves binary geometry and embedded images", {
  bytes <- as.raw(0:255)
  expect_identical(base64_decode_3d(base64_3d(bytes)), bytes)
  expect_identical(base64_decode_3d("aGVsbG8="), charToRaw("hello"))
  expect_identical(base64_decode_3d(""), raw())
  expect_error(base64_decode_3d("a=b="), "padding")
})

test_that("native SVG preserves source identities tooltips and whole plot furniture", {
  skip_on_cran()
  skip_if_not_installed("xml2");skip_if_not_installed("svglite")
  file <- tempfile(fileext = ".svg");on.exit(unlink(file))
  p <- native_plot() + ggplot2::labs(title = "Plot <title>") + ggplot2::facet_wrap(~label)
  export_3d(p, file, width = 720, height = 360)
  doc <- xml2::read_xml(file)
  ids <- xml2::xml_attr(xml2::xml_find_all(doc, ".//*[@id]"), "id")
  expect_false(anyDuplicated(ids) > 0)
  expect_length(xml2::xml_find_all(doc, ".//*[@data-panel]"), 3L)
  primitives <- xml2::xml_find_all(doc, ".//*[@class='gg3d-primitive']")
  expect_gt(length(primitives), 0L)
  expect_true(all(!is.na(xml2::xml_attr(primitives, "data-layer"))))
  expect_true(all(!is.na(xml2::xml_attr(primitives, "data-row"))))
  titles <- xml2::xml_text(xml2::xml_find_all(doc, ".//*[local-name()='title']"))
  expect_true("<one>&\"" %in% titles)
  expect_true(any(grepl("Plot <title>", xml2::xml_text(doc), fixed = TRUE)))
  static <- xml2::read_xml(native_svg_3d(native_plot(), 400, 300, FALSE))
  expect_length(xml2::xml_find_all(static, ".//*[local-name()='script']"), 0L)
})

test_that("native SVG writes glyph masks and compound surface seam paths", {
  skip_on_cran()
  skip_if_not_installed("xml2");skip_if_not_installed("svglite")
  p <- ggplot2::ggplot(data.frame(x = .5, y = .5, z = 0), ggplot2::aes(x, y, z = z)) +
    geom_point_3d(size = 12) + annotate_3d("rect", xmin = .5, xmax = 1, ymin = 0, ymax = 1, z = .5, fill = "grey60") +
    coord_3d(azimuth = -90, elevation = 90, xlim = c(0, 1), ylim = c(0, 1), zlim = c(0, 1), expand = FALSE)
  doc <- xml2::read_xml(native_svg_3d(p, 400, 400, TRUE))
  expect_gt(length(xml2::xml_find_all(doc, ".//*[local-name()='clipPath']")), 1L)
  d <- expand.grid(x = 0:2, y = 0:2); d$z <- d$x * d$y / 4
  p <- ggplot2::ggplot(d, ggplot2::aes(x, y, z = z, fill = z)) + geom_surface_3d(alpha = .5) + coord_3d()
  doc <- xml2::read_xml(native_svg_3d(p, 400, 400, FALSE))
  expect_gt(length(xml2::xml_find_all(doc, ".//*[local-name()='mask']")), 0L)
  paths <- xml2::xml_attr(xml2::xml_find_all(doc, ".//*[local-name()='mask']/*[local-name()='path']"), "d")
  expect_gt(length(paths), 0L)
  expect_true(all(grepl("[Zz]", paths)))
  if (requireNamespace("png", quietly = TRUE)) {
    code <- read_code_3d(export_3d(p, format = "tex", standalone = FALSE, width = 400, height = 400))
    expect_match(code, "fill opacity=", fixed = TRUE)
    expect_false(grepl("NApt", code, fixed = TRUE))
  }
})

test_that("native SVG composites disconnected translucent sheets separately", {
  skip_on_cran()
  skip_if_not_installed("xml2");skip_if_not_installed("svglite")
  vertices <- expand.grid(x = 0:1, y = 0:1, z = c(.25, .75))
  faces <- rbind(c(1, 2, 4), c(1, 4, 3), c(5, 6, 8), c(5, 8, 7))
  p <- ggplot2::ggplot() + geom_mesh_3d(data = mesh_3d(vertices, faces),
    fill = "steelblue", alpha = .5, shade = FALSE, alpha_mode = "surface") + coord_3d()
  doc <- xml2::read_xml(native_svg_3d(p, 400, 400, FALSE))
  groups <- xml2::xml_find_all(doc, ".//*[@class='gg3d-layer' and @data-layer='1' and @opacity]")
  expect_length(groups, 2L)
  expect_equal(as.numeric(xml2::xml_attr(groups, "opacity")), c(.5, .5))
})

test_that("native SVG hover links actual browser primitives", {
  skip_on_cran();skip_if_not_installed("chromote");skip_if_not_installed("xml2");skip_if_not_installed("svglite")
  if (!nzchar(chromote::find_chrome() %or3d% "")) skip("Chrome is unavailable")
  file <- tempfile(fileext = ".svg");on.exit(unlink(file))
  export_3d(native_plot(), file, width = 400, height = 400)
  browser <- viewer_browser_session(width = 500, height = 500)
  on.exit(browser$close(), add = TRUE)
  browser$Page$navigate(paste0("file:///", normalizePath(file, winslash = "/")))
  ready <- browser$Runtime$evaluate("document.readyState", returnByValue = TRUE)$result$value
  for (i in seq_len(50L)) {
    count <- browser$Runtime$evaluate("document.querySelectorAll('.gg3d-primitive').length", returnByValue = TRUE)$result$value
    if (count > 0) break
    Sys.sleep(.05)
  }
  expect_gt(count, 0)
  out <- browser$Runtime$evaluate(paste0("(function(){var p=document.querySelector('.gg3d-primitive');",
    "p.dispatchEvent(new PointerEvent('pointerover',{bubbles:true}));",
    "return document.querySelectorAll('.gg3d-hover').length;})()"), returnByValue = TRUE)$result$value
  expect_gt(out, 0)
})

test_that("export_3d() rejects settings of other formats and resolves format paths", {
  skip_on_cran()
  p <- native_plot()
  expect_error(export_3d(p, format = "asy", standalone = FALSE), "standalone does not apply to ASY")
  expect_error(export_3d(p, format = "glb", interactive = FALSE), "interactive does not apply to GLB")
  expect_error(export_3d(p, tempfile(fileext = ".asy"), format = "svg"), "agree")
  expect_error(export_3d(p), "file or format")
  path <- export_3d(p, format = "asy")
  expect_identical(tools::file_ext(path), "asy")
  expect_true(file.exists(path))
})

test_that("code exports write editable 2D paths and a camera-bearing 3D scene", {
  skip_on_cran()
  skip_if_not_installed("xml2");skip_if_not_installed("svglite")
  p <- native_plot()
  tikz <- read_code_3d(export_3d(p, format = "tex", standalone = FALSE, width = 400, height = 300))
  expect_match(tikz, "\\begin{tikzpicture}", fixed = TRUE)
  expect_match(tikz, "\\draw[", fixed = TRUE)
  expect_match(tikz, "\\fill[", fixed = TRUE)
  expect_match(tikz, "\\clip", fixed = TRUE)
  asy <- read_code_3d(export_3d(p, format = "asy", prc = TRUE))
  expect_match(asy, "settings.prc=true;", fixed = TRUE)
  expect_match(asy, "currentprojection=orthographic", fixed = TRUE)
  expect_match(asy, "draw(ggplotModel,surfacepen=ggplotMaterials", fixed = TRUE)
  perspective <- suppressMessages(p + coord_3d(projection = "perspective"))
  expect_match(read_code_3d(export_3d(perspective, format = "asy")), "autoadjust=false,angle=", fixed = TRUE)
  expect_identical(tex_escape_3d("a_b & c%"), "a\\_b \\& c\\%")
})

test_that("generated TikZ compiles with pdfLaTeX", {
  skip_on_cran();skip_if_not_installed("xml2");skip_if_not_installed("svglite")
  compiler <- Sys.which("pdflatex")
  skip_if(!nzchar(compiler), "pdfLaTeX is unavailable")
  kpsewhich <- Sys.which("kpsewhich")
  classes <- if (nzchar(kpsewhich)) suppressWarnings(system2(kpsewhich, c("standalone.cls", "tikzlibrarysvg.path.code.tex"), stdout = TRUE)) else character()
  skip_if(length(classes) < 2L, "the standalone class or the TikZ svg.path library is not installed")
  dir <- tempfile("tikz-");dir.create(dir)
  old <- getwd();setwd(dir);on.exit({setwd(old);unlink(dir, recursive = TRUE)})
  export_3d(native_plot(), "plot.tex", width = 400, height = 300)
  status <- system2(compiler, c("-interaction=nonstopmode", "-halt-on-error", "plot.tex"), stdout = "compile.log", stderr = "compile.log")
  expect_equal(status, 0L, info = paste(tail(readLines("compile.log", warn = FALSE), 12L), collapse = "\n"))
  expect_true(file.exists("plot.pdf"))
})

test_that("generated Asymptote compiles with its renderer", {
  skip_on_cran()
  compiler <- Sys.getenv("GGPLOT3D_TEST_ASY", Sys.which("asy"))
  skip_if(!nzchar(compiler), "Asymptote is unavailable")
  dir <- tempfile("asy-");dir.create(dir)
  old <- getwd();setwd(dir);on.exit({setwd(old);unlink(dir, recursive = TRUE)})
  export_3d(native_plot(), "plot.asy", width = 400, height = 300)
  arguments <- c("-noV", "-f", "pdf", "-render=0")
  source <- Sys.getenv("GGPLOT3D_TEST_ASY_DIR")
  gs <- Sys.getenv("GGPLOT3D_TEST_GS")
  if (nzchar(source)) arguments <- c(arguments, "-dir", shQuote(source))
  if (nzchar(gs)) arguments <- c(arguments, "-gs", shQuote(gs))
  status <- system2(compiler, c(arguments, "plot.asy"), stdout = "compile.log", stderr = "compile.log")
  expect_equal(status, 0L, info = paste(tail(readLines("compile.log", warn = FALSE), 12L), collapse = "\n"))
  expect_true(file.exists("plot.pdf"))
})

test_that("native SVG draws a text halo as a stroke painted under the fill", {
  skip_if_not_installed("xml2");skip_if_not_installed("svglite")
  d <- data.frame(x = 1:2, y = 1:2, z = 1:2, label = c("a", "b"))
  p <- ggplot2::ggplot(d, ggplot2::aes(x, y, z = z, label = label)) +
    geom_text_3d(bg.colour = "white") + coord_3d(axes = character(), panes = character())
  text <- xml2::xml_find_all(xml2::read_xml(native_svg_3d(p, 400, 400, FALSE)), ".//*[local-name()='text']")
  haloed <- text[!is.na(xml2::xml_attr(text, "paint-order"))]
  expect_length(haloed, 2L)
  expect_equal(xml2::xml_attr(haloed, "stroke"), c("#FFFFFF", "#FFFFFF"))
  expect_true(all(as.numeric(xml2::xml_attr(haloed, "stroke-width")) > 0))
})
