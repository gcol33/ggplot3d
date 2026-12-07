# Interactive viewer timings: ggplot3d view_3d() against rgl rglwidget() on
# the same surface grid. Each page orbits the camera for a fixed time and
# records per-frame CPU time of the redraw call and frames per second.
# Usage: Rscript bench/viewer-bench.R <outdir> [cells ...]

args <- commandArgs(trailingOnly = TRUE)
out <- normalizePath(if (length(args)) args[[1L]] else tempdir(), winslash = "/", mustWork = FALSE)
dir.create(out, showWarnings = FALSE, recursive = TRUE)
cells <- if (length(args) > 1L) as.integer(args[-1L]) else c(100L, 316L, 1000L)
pkgload::load_all(".", quiet = TRUE)

grid_surface <- function(n) {
  s <- seq(-3, 3, length.out = n + 1L)
  g <- expand.grid(x = s, y = s)
  g$z <- sin(g$x * 1.3) * cos(g$y * 0.9) + 0.2 * g$x
  g
}

probe <- function(seconds) sprintf('
<script>
(function () {
  function done(result) { document.title = "RESULT " + JSON.stringify(result); }
  var ready = 0;
  function run(redraw, turn) {
    ready = performance.now() - t0;
    var cpu = [], frames = 0, start = performance.now(), i = 0;
    function tick(now) {
      var t0 = performance.now(); turn(i++); redraw(); cpu.push(performance.now() - t0); frames++;
      if (now - start < %d * 1000) requestAnimationFrame(tick);
      else {
        cpu.sort(function (a, b) { return a - b; });
        done({frames: frames, ready_ms: ready, fps: frames / ((performance.now() - start) / 1000),
          cpu_median_ms: cpu[Math.floor(cpu.length / 2)], cpu_p95_ms: cpu[Math.floor(cpu.length * 0.95)],
          renderer: (function () { var c = document.createElement("canvas").getContext("webgl2");
            var d = c && c.getExtension("WEBGL_debug_renderer_info");
            return d ? c.getParameter(d.UNMASKED_RENDERER_WEBGL) : "unknown"; })()});
      }
    }
    requestAnimationFrame(tick);
  }
  var t0 = performance.now();
  function wait() {
    var g = document.querySelector(".ggplot3d_view");
    if (g && g.ggplot3d && g.dataset.rendered === "true") {
      return run(g.ggplot3d.redraw, function (i) { g.ggplot3d.setCamera({azimuth: -60 + i}); });
    }
    var r = document.querySelector(".rglWebGL");
    if (r && r.rglinstance && r.rglinstance.drawScene) {
      var w = r.rglinstance, sub = w.getObj(w.scene.rootSubscene || 1), id = sub.id;
      return run(function () { w.drawScene(); }, function (i) {
        var m = new CanvasMatrix4(); m.rotate(i, 0, 0, 1); m.rotate(-60, 1, 0, 0);
        w.getObj(id).par3d.userMatrix.load(m);
      });
    }
    setTimeout(wait, 50);
  }
  if (document.readyState === "complete") setTimeout(wait, 0);
  else window.addEventListener("load", function () { setTimeout(wait, 0); });
})();
</script>', seconds)

inject <- function(file, seconds) {
  html <- readLines(file, warn = FALSE)
  at <- max(grep("</body>", html, fixed = TRUE))
  html <- append(html, probe(seconds), after = at - 1L)
  writeLines(html, file)
}

# Headless Chrome with the GPU allowed; the WebGL renderer string is recorded
# with every result, so a software fallback is visible in the table.
chrome <- chromote::Chrome$new(args = c("--headless=new", "--ignore-gpu-blocklist", "--enable-gpu",
  "--use-angle=d3d11", "--enable-unsafe-swiftshader", "--window-size=800,800"))
browser <- chromote::ChromoteSession$new(parent = chromote::Chromote$new(browser = chrome), width = 800, height = 800)
browse <- function(file) {
  t0 <- Sys.time()
  browser$Page$navigate(paste0("file:///", file), wait_ = TRUE)
  repeat {
    title <- browser$Runtime$evaluate("document.title")$result$value
    if (startsWith(title, "RESULT ")) break
    if (Sys.time() - t0 > 120) return(NULL)
    Sys.sleep(0.2)
  }
  r <- jsonlite::fromJSON(sub("^RESULT ", "", title))
  r$load_s <- r$ready_ms / 1000
  r
}

rows <- list()
for (n in cells) {
  g <- grid_surface(n)
  triangles <- 2 * n * n
  t_gg <- system.time({
    p <- ggplot2::ggplot(g, ggplot2::aes(x, y, z = z, fill = z)) +
      geom_surface_3d(colour = NA) + coord_3d()
    w <- view_3d(p, panel = 1, width = 700, height = 700, tooltip = FALSE)
  })[["elapsed"]]
  f_gg <- file.path(out, sprintf("gg-%d.html", n))
  htmlwidgets::saveWidget(w, f_gg, selfcontained = FALSE, libdir = "lib")
  inject(f_gg, 5)

  t_rgl <- system.time({
    rgl::open3d(useNULL = TRUE)
    s <- sort(unique(g$x)); zm <- matrix(g$z, length(s))
    col <- grDevices::hcl.colors(256)[cut(zm, 256)]
    rgl::surface3d(s, s, zm, color = col)
    w2 <- rgl::rglwidget(width = 700, height = 700)
    rgl::close3d()
  })[["elapsed"]]
  f_rgl <- file.path(out, sprintf("rgl-%d.html", n))
  htmlwidgets::saveWidget(w2, f_rgl, selfcontained = FALSE, libdir = "lib")
  inject(f_rgl, 5)

  for (pkg in c("ggplot3d", "rgl")) {
    f <- if (pkg == "ggplot3d") f_gg else f_rgl
    r <- browse(f)
    rows[[length(rows) + 1L]] <- data.frame(package = pkg, cells = n, triangles = triangles,
      build_s = if (pkg == "ggplot3d") t_gg else t_rgl,
      html_mb = file.size(f) / 2^20, load_s = if (is.null(r)) NA else r$load_s,
      fps = if (is.null(r)) NA else r$fps, cpu_median_ms = if (is.null(r)) NA else r$cpu_median_ms,
      cpu_p95_ms = if (is.null(r)) NA else r$cpu_p95_ms, renderer = if (is.null(r)) NA else r$renderer)
    print(rows[[length(rows)]])
  }
}
res <- do.call(rbind, rows)
utils::write.csv(res, file.path(out, "viewer-results.csv"), row.names = FALSE)
print(res)
