recording_session <- function(prefix = NULL) {
  sent <- list()
  list(ns = function(id) if (is.null(prefix)) id else paste0(prefix, "-", id),
    sendCustomMessage = function(type, message) sent[[length(sent) + 1L]] <<- list(type = type, message = message),
    sent = function() sent)
}

test_that("the proxy addresses the namespaced output and sends only the camera fields it is given", {
  session <- recording_session("module")
  proxy <- view3dProxy("scene", session)
  expect_s3_class(proxy, "ggplot3d_view_proxy")
  expect_invisible(view3d_camera(proxy, azimuth = 30, zoom = 1.5))
  message <- session$sent()[[1L]]
  expect_identical(message$type, "ggplot3d-proxy")
  expect_identical(message$message$id, "module-scene")
  expect_identical(message$message$method, "camera")
  expect_identical(message$message$args$values, list(azimuth = 30, zoom = 1.5))
  expect_null(message$message$args$panel)
  view3d_camera(proxy, camera_3d("cabinet"), panel = 2)
  args <- session$sent()[[2L]]$message$args
  expect_identical(args$panel, 2L)
  expect_identical(args$values$projection, "oblique")
  expect_equal(args$values$shear, unclass(resolve_camera_values_3d(camera_3d("cabinet"))[[1L]])$shear)
  view3d_camera(proxy, distance = Inf, target = c(0.5, 0.5, 0.2))
  values <- session$sent()[[3L]]$message$args$values
  expect_true("distance" %in% names(values))
  expect_null(values$distance)
  expect_equal(values$target, c(0.5, 0.5, 0.2))
})

test_that("proxy verbs check their arguments and chain", {
  session <- recording_session()
  proxy <- view3dProxy("scene", session)
  expect_error(view3d_camera(proxy, aspect = c(1, 1, 2)), "does not set aspect")
  expect_error(view3d_camera(proxy, 30), "named camera arguments")
  expect_error(view3d_camera(proxy, azimuth = 10, panel = 0), "panel")
  expect_error(view3d_frame(proxy, 0), "positive integer")
  expect_error(view3dProxy("scene", NULL), "Shiny session")
  proxy |> view3d_select(c("a", "b")) |> view3d_frame(3) |> view3d_play() |> view3d_pause()
  sent <- lapply(session$sent(), `[[`, "message")
  expect_identical(vapply(sent, `[[`, "", "method"), c("select", "frame", "play", "pause"))
  expect_identical(as.character(sent[[1L]]$args$keys), c("a", "b"))
  expect_identical(sent[[2L]]$args$frame, 2L)
  expect_output(print(proxy), "view3dProxy for output 'scene'")
})

test_that("the viewer applies proxy messages to its camera, selection and path", {
  skip_on_cran()
  skip_if_not_installed("htmlwidgets")
  cars <- cars_3d()
  p <- ggplot2::ggplot(cars, ggplot2::aes(wt, mpg, z = hp, data_id = model)) + geom_point_3d(size = 3) + coord_3d()
  w <- view_3d(p, panel = 1, width = 320, height = 320, elementId = "proxied", path = orbit_3d(degrees = 90, duration = 2))
  b <- viewer_browser(list(w), 360, 360)
  on.exit(b$close(), add = TRUE)
  apply <- function(json) b$eval(sprintf("(function() { var el = document.getElementById('proxied'); el.ggplot3d.apply(%s); return true; })()", json))
  camera <- function() b$eval("document.getElementById('proxied').ggplot3d.getCamera()")
  apply('{"method": "camera", "args": {"values": {"azimuth": 33, "zoom": 1.4}}}')
  expect_equal(camera()$azimuth, 33)
  expect_equal(camera()$zoom, 1.4)
  reported <- function() b$eval("document.getElementById('proxied').ggplot3dCamera.azimuth")
  start <- Sys.time()
  while (!isTRUE(all.equal(reported(), 33)) && Sys.time() - start < 5) Sys.sleep(0.05)
  expect_equal(reported(), 33)
  apply(sprintf('{"method": "select", "args": {"keys": ["%s"]}}', cars$model[1L]))
  expect_identical(unlist(b$eval("document.getElementById('proxied').ggplot3d.getSelection()")), cars$model[1L])
  path <- w$x$panels[[1L]]$path
  apply('{"method": "frame", "args": {"frame": 5}}')
  expect_equal(camera()$azimuth, path$azimuth[[6L]], tolerance = 1e-6)
  apply('{"method": "play", "args": {}}')
  expect_true(b$eval("document.getElementById('proxied').ggplot3d.playing()"))
  apply('{"method": "pause", "args": {}}')
  expect_false(b$eval("document.getElementById('proxied').ggplot3d.playing()"))
})
