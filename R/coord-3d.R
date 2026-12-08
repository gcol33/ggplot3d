#' Select a 3D rendering backend
#' @param type Backend: `"vector"`, `"raster"`, `"hybrid"`, `"pathtrace"`,
#'   `"raymarch"` (an intrinsic view in a Thurston geometry) or `"plotter"`.
#'   The plotter backend is the vector backend drawing strokes only: faces
#'   and analytic primitives still hide the strokes behind them but are not
#'   painted, and consecutive visible pieces of one stroke are drawn as one
#'   path, so an SVG device (`ggplot2::ggsave(device = "svg")`) writes a
#'   drawing for a pen plotter. Feature lines ([outline_3d()]) and model-space
#'   hatching ([hatch_3d()]) make line-only figures of surfaces. Stroke
#'   centrelines are clipped to visible intervals, joined within each source
#'   polyline, and ordered within each layer and colour by the nearest endpoint,
#'   reversing paths to shorten pen travel (as in vpype's `linesort`). Consecutive
#'   points within 0.01 mm or one tenth of a device pixel are combined. Text
#'   and labels are drawn last. A hybrid panel
#'   rasterises the layers created with `raster = TRUE` (an argument of every
#'   `geom_*_3d()` layer and of [layer_3d()]) into one image at `dpi` and draws
#'   the other layers, axes, panes and text as vector graphics. Vector
#'   geometry behind the image's opaque coverage is clipped at its pixels, so
#'   lines on or behind a rasterised surface stay exact where they are seen.
#' @param dpi Physical raster resolution.
#' @param rasterise Layers a hybrid panel draws into its image: `"marked"`,
#'   the layers created with `raster = TRUE`; `"surfaces"`, which adds every
#'   depth-tested layer that draws faces or analytic quadrics; or `"all"`,
#'   which adds every depth-tested layer with faces, paths or points. Text
#'   stays vector graphics, placed by the image's visibility.
#' @param antialias Positive integer supersampling factor.
#' @param samples Maximum path-tracing samples per pixel added by each render.
#' @param bounces Maximum surface or medium scattering interactions per path.
#' @param seed Nonnegative integer seed for pixel and sample indexed randomness.
#' @param aperture Thin-lens radius in aspect-scaled model units; zero is a pinhole.
#' @param focus Focal-plane distance along the camera forward axis, in model
#'   units. NULL focuses on the camera target.
#' @param light_radius Angular radius of each directional or head light in degrees.
#' @param clamp Largest luminance of the light a path sample gathers after its
#'   first bounce, in units of the brightest light of the scene (a directional
#'   or point light, the ambient term or the brightest environment pixel).
#'   Rare paths, such as light focused through glass onto a matte floor,
#'   otherwise bring single bright pixels ("fireflies") that only very many
#'   samples average out; clamping trades a little of that light for a clean
#'   image, as production renderers' indirect clamps do. `Inf` keeps the
#'   estimate unbiased.
#' @param progressive Accumulate samples across redraws of the same scene.
#'   Changes to geometry, camera, lighting or image dimensions reset accumulation.
#' @param batch_size Samples per native batch; accumulation is independent of
#'   batch size and worker count. R can interrupt between batches.
#' @param noise_threshold Nonnegative relative standard-error target. Zero
#'   disables adaptive sampling; positive values stop converged pixels after
#'   `min_samples`. Coverage is tested with absolute standard error. Dark
#'   channels use a linear-radiance floor of 0.001. Adaptive stopping is an
#'   estimate and can introduce stopping bias.
#' @param min_samples Positive minimum sample count before adaptive stopping.
#'   At least two samples per independent half buffer are required.
#' @param denoise Apply native nonlinearly weighted first-order regression
#'   using independent colour, albedo, normal and depth half buffers.
#' @param exposure Exposure adjustment in stops, applied in linear light.
#' @param tone `"clip"`, `"aces"` (Narkowicz fit), or `"agx"` (the
#'   Rec.2020 AgX transform with a polynomial contrast approximation).
#' @param geometry Intrinsic geometry for the raymarch backend; see [geodesic_3d()].
#' @param observer Observer coordinates in that geometry's chart.
#' @param facing Orthonormal 3 by 3 matrix whose columns are the camera's right,
#'   up and forward tangent vectors in the observer's orthonormal frame.
#' @param fov Vertical intrinsic field of view in degrees.
#' @param max_distance Maximum intrinsic ray arc length.
#' @param tolerance Surface residual and quotient-boundary tolerance.
#' @param max_steps Maximum steps per intrinsic ray.
#' @param quotient List of paired [thurston_portal_3d()] domain faces.
#' @param light_size Positive point-light softening radius for intrinsic views.
#' @param blend Colour space in which the raster backend composites
#'   translucent paint and averages antialiasing samples: `"linear"` light,
#'   encoded to sRGB after averaging, or `"srgb"`, which matches the
#'   compositing of vector graphics devices.
#' @details The raster and hybrid backends clip faces and render 16-pixel
#'   tiles in parallel. The number of worker threads is the option
#'   `ggplot3d.threads`, which the path tracer and the raymarch backend also
#'   use; the default `0` uses
#'   one thread per hardware thread, at most two when `_R_CHECK_LIMIT_CORES_`
#'   is set. The image does not depend on the thread count.
#'
#' The native path tracer uses [material_3d()] BSDFs, a bounding-volume hierarchy,
#' Owen-scrambled Sobol samples, next-event light sampling with power-heuristic
#' multiple importance sampling and Russian roulette. Ambient light is a
#' uniform environment; directional lights are sampled distant disks. Point,
#' head, hemisphere, image environments and emissive triangles contribute.
#' Directional and point intensities retain the Lambert convention of the
#' other backends (incident irradiance is pi times intensity).
#' Absorption volumes use delta tracking for scattering and ratio tracking
#' for shadow transmittance, with conservative per-cell extinction majorants.
#' Isovolumes intersect the trilinear field as a surface. MIP is unavailable.
#' Points and paths use the solid conversion of [export_3d()], and SDF layers
#' use the shared sphere tracer. Furniture and text remain vector graphics.
#'
#' The raymarch backend traces geodesics from an observer inside the geometry.
#' Use [annotation_thurston_3d()] for balls, cylinders and half-spaces, or traced SDF
#' layers for chart-defined CSG. It draws a full-panel perspective image;
#' Euclidean plot axes and exterior-camera settings have no intrinsic meaning.
#' Lighting is an isotropic point light at the observer, with the ambient and
#' diffuse strengths from [light_3d()]. Irradiance divides by the area density
#' of geodesic spheres plus `light_size^2`. Each visible geodesic supplies its
#' own light path, including paths through quotient faces. Intrinsic surfaces
#' are opaque. See [geodesic_3d()] for charts and numerical accuracy details.
#' @references Pharr, Jakob and Humphreys (2023). Physically Based Rendering,
#'   fourth edition. <https://pbr-book.org/4ed/Light_Transport_I_Surface_Reflection/Path_Tracing>
#'
#'   Veach (1997). Robust Monte Carlo methods for light transport simulation.
#'   Chapter 9. \url{https://graphics.stanford.edu/papers/veach_thesis/}
#'   Veach and Guibas (1995). Optimally combining sampling techniques for
#'   Monte Carlo rendering. \doi{10.1145/218380.218498}
#'
#'   Burley (2020). Practical hash-based Owen scrambling. JCGT 9(4).
#'   \url{https://jcgt.org/published/0009/04/01/}
#'
#'   Bitterli et al. (2016). Nonlinearly weighted first-order regression for
#'   denoising Monte Carlo renderings. \doi{10.1111/cgf.12954}
#'
#'   Novak et al. (2014). Residual ratio tracking for estimating attenuation
#'   in participating media. \doi{10.1145/2661229.2661292}
#'
#'   Narkowicz (2016). ACES filmic tone mapping curve.
#'   \url{https://knarkowicz.wordpress.com/2016/01/06/aces-filmic-tone-mapping-curve/}
#'
#'   Three.js AgX tone-mapping implementation, adapted from Filament.
#'   \url{https://github.com/mrdoob/three.js/blob/dev/src/renderers/shaders/ShaderChunk/tonemapping_pars_fragment.glsl.js}
#' @return A `ggplot3d_backend` configuration for [coord_3d()] and
#'   [animate_3d()], validated at construction and use.
#' @examples
#' backend_3d("vector")
#' backend_3d("raster", dpi = 144, antialias = 2)
#' backend_3d("raster", blend = "srgb")
#' backend_3d("pathtrace", samples = 8, seed = 1)
#' backend_3d("pathtrace", samples = 16, noise_threshold = 0.05, denoise = TRUE, tone = "agx")
#' \donttest{
#' d <- expand.grid(x = seq(-1, 1, length.out = 40), y = seq(-1, 1, length.out = 40))
#' d$z <- sin(pi * d$x) * cos(pi * d$y)
#' ggplot2::ggplot(d, ggplot2::aes(x, y, z = z)) +
#'   geom_surface_3d(fill = "grey80", colour = NA, raster = TRUE) +
#'   geom_contour_3d(colour = "black") +
#'   coord_3d(backend = backend_3d("hybrid", dpi = 150))
#' ggplot2::ggplot(d, ggplot2::aes(x, y, z = z)) +
#'   geom_surface_3d(fill = "grey80", colour = NA) +
#'   coord_3d(backend = backend_3d("hybrid", dpi = 150, rasterise = "surfaces"))
#' }
#' @export
backend_3d <- function(type = "vector", dpi = 144, antialias = 2L, blend = "linear",
                       samples = 64L, bounces = 8L, seed = 1L, aperture = 0,
                       focus = NULL, light_radius = 5, clamp = 1, progressive = FALSE, batch_size = 8L,
                       geometry = "e3", observer = c(0, 0, 0), facing = diag(3), fov = 70,
                       max_distance = 10, tolerance = 1e-5, max_steps = 2048L,
                       quotient = NULL, light_size = 0.1, rasterise = "marked", noise_threshold = 0,
                       min_samples = 16L, denoise = FALSE, exposure = 0, tone = "clip") {
  result <- list(type = type, dpi = dpi, antialias = antialias, blend = blend)
  if (identical(type, "hybrid")) result$rasterise <- rasterise
  if (identical(result$type, "pathtrace")) result <- c(result,
    pathtrace_settings_3d(samples, bounces, seed, aperture, focus, light_radius, progressive, batch_size,
      noise_threshold, min_samples, denoise, exposure, tone, clamp))
  if (identical(result$type, "raymarch")) result <- c(result,
    thurston_settings_3d(geometry, observer, facing, fov, max_distance, tolerance, max_steps, quotient, light_size))
  validate_backend_3d(structure(result, class = "ggplot3d_backend"))
}

validate_backend_3d <- function(backend) {
  if (!inherits(backend, "ggplot3d_backend") || !is.list(backend)) {
    stop("backend must be a configuration created by backend_3d().", call. = FALSE)
  }
  backend$type <- check_choice_3d(backend$type, c("vector", "raster", "hybrid", "pathtrace", "raymarch", "plotter"), "backend type")
  backend$dpi <- check_positive_3d(backend$dpi, "dpi")
  backend$antialias <- check_integer_3d(backend$antialias, "antialias", min = 1)
  backend$blend <- check_choice_3d(backend$blend, c("linear", "srgb"), "blend")
  if (backend$type == "hybrid") backend$rasterise <- check_choice_3d(backend$rasterise, c("marked", "surfaces", "all"), "rasterise")
  if (backend$type %in% c("pathtrace", "raymarch")) {
    validate <- if (backend$type == "pathtrace") pathtrace_settings_3d else thurston_settings_3d
    fields <- names(formals(validate))
    settings <- do.call(validate, backend[fields])
    for (name in setdiff(names(settings), "state")) backend[name] <- settings[name]
    if (backend$type == "pathtrace" && !is.environment(backend$state)) {
      stop("backend state must be an environment created by backend_3d().", call. = FALSE)
    }
  }
  backend
}

# A copy of a plot whose coord_3d() draws with another backend.
plot_backend_3d <- function(plot, backend) {
  coord <- plot@coordinates
  plot@coordinates <- ggplot2::ggproto(NULL, coord)
  plot@coordinates$config$backend <- backend
  plot
}

#' Exact three-dimensional panel coordinates
#'
#' Set `z_scales = "free"` here to train a separate z range per facet.
#' ggplot2 facets control x and y scales and have no z scale.
#' @param projection `"orthographic"`, `"perspective"` or `"oblique"`. An
#'   oblique projection is parallel with a sight ray that is not perpendicular
#'   to the image: depth recedes on the page along `oblique`.
#' @param oblique Receding direction of an oblique projection: `angle` in
#'   degrees counterclockwise from the page's right, and `ratio`, the drawn
#'   length of one unit of depth.
#' @param up Vertical axis, `"x"`, `"y"` or `"z"`. Azimuth turns about it and
#'   elevation rises toward it.
#' @param azimuth,elevation,roll Camera angles in degrees.
#' @param distance,fov,zoom Camera distance, field of view and magnification.
#'   Each camera argument from `azimuth` to `zoom` takes one value, shared by
#'   all panels, or one value per panel in layout order, so facets can show
#'   the scene from different views.
#' @param target Target fractions within the expanded box.
#' @param near,far Camera clipping distances.
#' @param aspect Three positive model side lengths, or "data".
#' @param frame `"view"` (default) fits the current view, `"azimuth"` every
#'   azimuth at this elevation and `"sphere"` every viewing direction.
#' @param xlim,ylim,zlim Coordinate zoom limits in original units.
#' @param expand Logical scalar or named x, y, z logical vector.
#' @param clip Rectangular viewport clipping, on or off.
#' @param clip_data Whether to clip to the data box.
#' @param clip_planes A list of [clip_plane_3d()] planes that cut every layer
#'   of the panel. A layer's own `clip_planes` argument replaces this list for
#'   that layer.
#' @param axes Axes to draw.
#' @param panes Cube faces to draw: `"back"` (the rear pane of each pair of
#'   walls), `"floor"`, `"front"` (the panes facing the viewer that are not
#'   drawn otherwise, styled by the theme element `panel.pane.front` and drawn
#'   over the data without grid lines), or pane names `"xmin"` to `"zmax"`.
#' @param box Box edges, back, all or none.
#' @param axis_lines Where axis lines and their ticks and labels sit:
#'   `"box"` on an edge of the box, `"origin"` through the point `origin`, or
#'   `"none"`, which keeps ticks and labels on the box edges and draws no axis
#'   lines. A guide with an explicit position (see [guide_axis_3d()]) keeps
#'   it. Origin axes, their ticks, tick labels and titles are part of the
#'   scene, so data in front of them hide them; the label at the point where
#'   origin axes cross is left out. Origin axis lines use the theme elements
#'   `axis.line.origin.x`, `.y` and `.z`, which inherit from
#'   `axis.line.origin`.
#' @param origin Named numeric vector with entries `x`, `y` and `z` in data
#'   units, the point through which origin axes pass. Missing entries are 0. A
#'   value outside the panel range is moved to the nearest end of the range.
#' @param z_scales Fixed or free z scales across panels.
#' @param crs Target spatial coordinate reference system.
#' @param light Lighting from [light_3d()], one light such as
#'   [light_point_3d()], or NULL for none.
#' @param shadow Planar cast shadows from [shadow_3d()], NULL for none, or
#'   `"auto"`: the shadows of points and lines cast straight down onto the
#'   drawn floor, in panels of points and lines alone whose box frame
#'   supports them.
#' @param depth_cue Fog, depth-thinned strokes and eye-dome lighting from
#'   [depth_cue_3d()], or NULL for none.
#' @param edges,outline Mesh lines from [edges_3d()] and feature lines from
#'   [outline_3d()] for every surface and mesh layer whose own `edges` or
#'   `outline` is NULL; a layer that sets `FALSE` draws none. NULL for none.
#' @param backend A configuration created by [backend_3d()].
#' @param stereo Stereo output from [stereo_3d()], or NULL for one view.
#' @param transform Optional coordinate transformations applied after
#'   statistics, as a named list with entries `x`, `y` or `z`, each a
#'   transformation name such as `"log10"` or a scales transformation. Lines
#'   and faces are subdivided so their images bend with the transformation.
#' @param default Whether this is the default coordinate system.
#' @param geometry Geometry of paths and faces: `"euclidean"` or a public
#'   [Space3D] extension. Spaces define canonical points, chart conversions,
#'   distance, geodesics and isometries. See Details.
#' @param model Display model supplied by the space; NULL uses its default.
#' @param input Input chart supplied by the space; NULL uses `model`.
#' @param isometry Optional space-specific action on canonical points.
#' @param munch_tolerance Positive chord-error tolerance in projected panel
#'   fractions, used for geodesic subdivision. The default is 0.001.
#' @param munch_max_depth Maximum binary subdivision depth, from 0 to 12.
#'   A space reports an error when this budget cannot meet the tolerance.
#' @details
#' Space extensions inherit from [Space3D]. They declare `charts`,
#' `models` and `default_model`, and implement `to_canonical(data, chart)`,
#' `from_canonical(X, model)`, `distance(X, Y)`, `geodesic(X, Y, s)` and
#' `act(g, X)`. Canonical points are finite numeric row matrices of any
#' dimension. Geodesic endpoints are paired rows and `s` is a scalar or one
#' parameter per row, from zero to one. Input positions are scale-transformed
#' chart coordinates. Model output has three columns in model axis units;
#' `model_ranges(model, panel_params)` supplies named x, y, z bounds.
#' Four-column homogeneous output (x, y, z, w) is also accepted and travels
#' unchanged into the scene packet; w = 0 is a point at infinity, and w < 0 a
#' point of the far half of oriented projective space (Stolfi 1991), drawn
#' only where the camera `pre` map brings it to w >= 0.
#' Projective models such as the Klein ball return (X, X0), so clipping to the
#' panel box happens in homogeneous coordinates before division (Blinn and
#' Newell 1978) and isometries stay linear. An edge whose image passes through
#' infinity carries its ideal point as an explicit corner.
#'
#' `chart_is_projective(model)` declares straight geodesic images and planar
#' faces, allowing subdivision to be omitted. Other models share the frame
#' subdivision machinery, sampling geodesics before projection. Faces use
#' nested geodesic interpolation on a triangular lattice; shared edges use
#' identical canonical samples. Continuous paint attributes interpolate by
#' geodesic parameter, with piecewise constant paint on emitted primitives.
#' Discrete attributes and source identities follow the starting corner.
#' Polygon topology is triangulated in a planar input chart; curved models
#' receive those triangles and closed boundary strokes. Panel furniture is
#' supplied by the frame. Visibility is exact for the resulting tessellation.
#' @section Theme elements:
#' Besides the ggplot2 elements, panels read these theme elements:
#' Registered elements use the following classes, parents and defaults.
#' An inherited default uses its parent's resolved value.
#' \tabular{llll}{
#' Element \tab Class \tab Parent \tab Default\cr
#' `axis.text.z` \tab element_text \tab `axis.text` \tab inherited; margin 2.2 pt\cr
#' `axis.title.z` \tab element_text \tab `axis.title` \tab inherited; margin 2.75 pt\cr
#' `axis.ticks.z` \tab element_line \tab `axis.ticks` \tab inherited\cr
#' `axis.line.z` \tab element_line \tab `axis.line` \tab inherited\cr
#' `axis.ticks.length.z` \tab unit \tab `axis.ticks.length` \tab inherited\cr
#' `axis.minor.ticks.z` \tab element_line \tab `axis.ticks.z` \tab inherited\cr
#' `axis.minor.ticks.length.z` \tab unit \tab `axis.ticks.length.z` \tab 1 pt\cr
#' `panel.grid.major.z` \tab element_line \tab `panel.grid.major` \tab inherited\cr
#' `panel.grid.minor.z` \tab element_line \tab `panel.grid.minor` \tab inherited\cr
#' `panel.grid.<level>.<axis>.<plane>` \tab element_line \tab `panel.grid.<level>.<axis>` \tab inherited\cr
#' `panel.pane` \tab element_rect \tab `panel.background` \tab inherited\cr
#' `panel.pane.x`, `.y`, `.z` \tab element_rect \tab `panel.pane` \tab inherited\cr
#' `panel.pane.front` \tab element_rect \tab `panel.pane` \tab fill #7F7F7F1A; colour NA\cr
#' `panel.zero` \tab element_rect \tab `rect` \tab fill #7F7F7F40; colour NA; linewidth 0.3\cr
#' `panel.zero.x`, `.y`, `.z` \tab element_rect \tab `panel.zero` \tab element_blank\cr
#' `panel.zero.line` \tab element_line \tab `line` \tab element_blank\cr
#' `panel.zero.line.x`, `.y`, `.z` \tab element_line \tab `panel.zero.line` \tab inherited\cr
#' `axis.line.origin` \tab element_line \tab `line` \tab inherited\cr
#' `axis.line.origin.x`, `.y`, `.z` \tab element_line \tab `axis.line.origin` \tab inherited\cr
#' `panel.box` \tab element_line \tab `line` \tab grey50; linewidth 0.3\cr
#' `panel.box.back`, `.front` \tab element_line \tab `panel.box` \tab inherited\cr
#' `panel.margin.3d` \tab margin \tab none \tab 8 pt on each side
#' }
#' The grid pattern registers every combination of `level` = `major`,
#' `minor`; `axis` = `x`, `y`, `z`; and `plane` = `xy`, `xz`, `yz`.
#' Line, text and rectangle elements also accept [ggplot2::element_blank()].
#' \itemize{
#'   \item `panel.pane`, `panel.pane.x`, `panel.pane.y`, `panel.pane.z`: pane
#'     fills, by the axis normal to the pane; `panel.pane.front` styles the
#'     panes selected with `panes = "front"`.
#'   \item `panel.grid.major.x.xy`, `panel.grid.minor.z.yz` and so on: the grid
#'     lines of one axis on the panes of one plane. Each inherits from the
#'     grid element of its axis (`panel.grid.major.x.xy` from
#'     `panel.grid.major.x`), so `element_blank()` removes those lines from
#'     that plane only. In the default view the floor is the `xy` plane.
#'   \item `panel.zero.x`, `panel.zero.y`, `panel.zero.z`: a plane through the
#'     panel at transformed value 0 of that axis, when 0 lies inside the range.
#'     They are blank by default; setting one to an [ggplot2::element_rect()]
#'     draws it, filled from `panel.zero`. Zero planes are part of the scene,
#'     so they hide data behind them.
#'   \item `panel.zero.line.x`, `.y`, `.z`, inheriting from `panel.zero.line`
#'     (blank by default): the line at transformed value 0 on each drawn pane.
#'   \item `panel.box.back`, `panel.box.front`: box edges.
#'   \item `axis.line.origin.x`, `.y`, `.z`: origin axis lines.
#'   \item `panel.margin.3d`: the margin around the projected box.
#' }
#' @return A Coord3D ggproto object.
#' @examples
#' d <- data.frame(x = 1:3, y = c(1, 3, 2), z = c(2, 1, 3))
#' ggplot2::ggplot(d, ggplot2::aes(x, y, z = z)) +
#'   geom_point_3d(size = 3) + coord_3d(azimuth = -45, elevation = 25)
#' d$site <- c("a", "a", "b")
#' ggplot2::ggplot(d, ggplot2::aes(x, y, z = z)) + geom_point_3d() +
#'   ggplot2::facet_wrap(~site) + coord_3d(z_scales = "free")
#' \donttest{
#' views <- rbind(transform(d, view = "front"), transform(d, view = "side"))
#' ggplot2::ggplot(views, ggplot2::aes(x, y, z = z)) + geom_point_3d() +
#'   ggplot2::facet_wrap(~view) + coord_3d(azimuth = c(-60, 30))
#' centred <- data.frame(x = c(-2, 1, 2), y = c(1, -2, 2), z = c(-1, 2, 1))
#' ggplot2::ggplot(centred, ggplot2::aes(x, y, z = z)) + geom_point_3d(size = 3) +
#'   coord_3d(axis_lines = "origin", panes = "floor") +
#'   ggplot2::theme(panel.zero.z = ggplot2::element_rect(),
#'     panel.zero.line = ggplot2::element_line(colour = "grey30"))
#' ggplot2::ggplot(centred, ggplot2::aes(x, y, z = z)) + geom_point_3d(size = 3) +
#'   coord_3d(panes = c("back", "floor", "front")) +
#'   ggplot2::theme(panel.grid.major.z.xz = ggplot2::element_blank(),
#'     panel.pane.front = ggplot2::element_rect(fill = "#4682B41A"))
#' rotation <- diag(4)
#' rotation[1:2, 1:2] <- matrix(c(0, 1, -1, 0), 2)
#' ggplot2::ggplot(d, ggplot2::aes(x, y, z = z)) + geom_path_3d() +
#'   coord_3d(isometry = rotation, xlim = c(-4, 4), ylim = c(-4, 4))
#' ggplot2::ggplot(d, ggplot2::aes(x, y, z = z)) + geom_point_3d(size = 4) +
#'   coord_3d(shadow = shadow_3d(), depth_cue = depth_cue_3d())
#' }
#' @export
coord_3d <- function(projection = "orthographic", azimuth = -60, elevation = 30, roll = 0,
                     oblique = c(angle = 45, ratio = 0.5), up = "z",
                     distance = NULL, fov = 35, zoom = 1, target = c(0.5, 0.5, 0.5), near = NULL, far = NULL,
                     aspect = c(1, 1, 1), xlim = NULL, ylim = NULL, zlim = NULL,
                     expand = TRUE, clip = "on", clip_data = TRUE, axes = c("x", "y", "z"),
                     panes = c("back", "floor"), box = "back", z_scales = "fixed", crs = NULL,
                     light = light_3d(), backend = backend_3d(), default = FALSE, frame = "view",
                     transform = NULL, axis_lines = "box", origin = c(x = 0, y = 0, z = 0),
                     clip_planes = list(), stereo = NULL, geometry = "euclidean", model = NULL,
                     input = NULL, isometry = NULL, munch_tolerance = 1e-3, munch_max_depth = 9L,
                     shadow = "auto", depth_cue = NULL, edges = NULL, outline = NULL) {
  space_spec <- space_spec_3d(geometry, model, input, isometry, munch_tolerance, munch_max_depth)
  backend <- validate_backend_3d(backend)
  clip <- check_choice_3d(clip, c("on", "off"), "clip")
  clip_planes <- check_clip_planes_3d(clip_planes)
  if (!is.logical(expand) || anyNA(expand) || !length(expand) ||
      !(length(expand) == 1L || (length(expand) == 3L && setequal(names(expand), c("x", "y", "z"))))) stop("expand must be logical scalar or named x/y/z vector.", call. = FALSE)
  expand_axes <- if (length(expand) == 1L) structure(rep(expand, 3L), names = c("x", "y", "z")) else expand[c("x", "y", "z")]
  axes <- check_choices_3d(axes, c("x", "y", "z"), "axes")
  panes <- check_choices_3d(panes, c("back", "floor", "front", "xmin", "xmax", "ymin", "ymax", "zmin", "zmax"), "panes")
  if (!is.null(stereo) && !inherits(stereo, "ggplot3d_stereo")) stop("stereo must be NULL or a stereo_3d() configuration.", call. = FALSE)
  if (identical(shadow, "auto")) shadow <- shadow_auto_3d()
  if (!is.null(shadow) && !inherits(shadow, "ggplot3d_shadow")) stop("shadow must be \"auto\", NULL or a shadow_3d() configuration.", call. = FALSE)
  if (!is.null(depth_cue) && !inherits(depth_cue, "ggplot3d_depth_cue")) stop("depth_cue must be NULL or a depth_cue_3d() configuration.", call. = FALSE)
  if (!is.null(edges) && !inherits(edges, "ggplot3d_edges")) stop("edges must be NULL or created by edges_3d().", call. = FALSE)
  if (!is.null(outline) && !inherits(outline, "ggplot3d_outline")) stop("outline must be NULL or created by outline_3d().", call. = FALSE)
  base <- list(projection = projection, azimuth = azimuth, elevation = elevation, roll = roll, distance = distance,
    fov = fov, zoom = zoom, target = target, oblique = oblique, up = up,
    aspect = if (identical(aspect, "data")) c(1, 1, 1) else aspect,
    near = near, far = far, clip_data = clip_data, clip = clip == "on")
  panel_args <- camera_panel_args_3d(base)
  cameras <- lapply(panel_args, camera_from_args_3d)
  ggplot2::ggproto(NULL, Coord3D, camera = cameras[[1L]], cameras = cameras, camera_args = panel_args[[1L]], model_aspect = aspect, frame = frame_box_3d(transform),
    space = space_spec$space, model = space_spec$model, input = space_spec$input,
    isometry = isometry, munch_tolerance = munch_tolerance, munch_max_depth = munch_max_depth,
    limits = list(x = xlim, y = ylim, z = zlim), expand_axes = expand_axes,
    clip = clip, default = check_flag_3d(default, "default"), z_scales = check_choice_3d(z_scales, c("fixed", "free"), "z_scales"),
    config = list(axes = axes, panes = panes, box = check_choice_3d(box, c("back", "all", "none"), "box"),
                  axis_lines = check_choice_3d(axis_lines, c("box", "origin", "none"), "axis_lines"), origin = check_origin_3d(origin),
                  light = as_lights_3d(light), shadow = shadow, depth_cue = depth_cue, edges = edges, outline = outline, backend = backend, crs = crs, clip_planes = clip_planes, stereo = stereo,
                  frame = check_choice_3d(frame, c("view", "azimuth", "sphere"), "frame"), frame_registry = new.env(parent = emptyenv())))
}

check_origin_3d <- function(origin) {
  if (!(is.numeric(origin) && length(origin) && all(is.finite(origin)) && !is.null(names(origin)) &&
      all(names(origin) %in% c("x", "y", "z")) && !anyDuplicated(names(origin)))) {
    stop("origin must be a named numeric vector with entries x, y or z.", call. = FALSE)
  }
  out <- c(x = 0, y = 0, z = 0)
  out[names(origin)] <- origin
  out
}

oblique_shear_3d <- function(projection, oblique) {
  if (projection != "oblique") return(c(0, 0))
  if (!(is.numeric(oblique) && length(oblique) == 2L && all(is.finite(oblique)))) stop("oblique must be c(angle = , ratio = ).", call. = FALSE)
  if (!is.null(names(oblique))) {
    if (!setequal(names(oblique), c("angle", "ratio"))) stop("oblique must be named angle and ratio.", call. = FALSE)
    oblique <- oblique[c("angle", "ratio")]
  }
  if (oblique[2L] <= 0) stop("The oblique ratio must be positive.", call. = FALSE)
  angle <- oblique[[1L]] * pi / 180
  unname(oblique[[2L]] * c(cos(angle), sin(angle)))
}

# Camera from coord_3d() camera arguments: the projection, angles, framing
# values, oblique receding direction and vertical axis by name.
camera_from_args_3d <- function(args) {
  projection <- check_choice_3d(args$projection, c("orthographic", "perspective", "oblique"), "projection")
  up <- match(check_choice_3d(args$up, c("x", "y", "z"), "up"), c("x", "y", "z"))
  new_camera_3d(projection, args$azimuth, args$elevation, args$roll, args$distance, args$fov, args$zoom,
    args$target, args$aspect, args$near, args$far, args$clip_data, args$clip, up = up,
    shear = oblique_shear_3d(projection, args$oblique))
}

camera_view_names_3d <- c("projection", "azimuth", "elevation", "roll", "distance", "fov", "zoom", "target", "oblique", "up")

camera_panel_args_3d <- function(base) {
  views <- base[c("azimuth", "elevation", "roll", "distance", "fov", "zoom")]
  sizes <- lengths(views)
  count <- max(1L, sizes)
  if (any(sizes > 1L & sizes != count)) stop("Camera arguments must have one value or the same number of values, one per panel.", call. = FALSE)
  lapply(seq_len(count), function(i) {
    view <- lapply(views, function(v) if (length(v) > 1L) v[[i]] else v)
    camera_args_update_3d(base, view)
  })
}

# Camera arguments with the entries of a view replacing their base values; a
# NULL entry, such as distance = NULL, is kept as an automatic value.
camera_args_update_3d <- function(args, view) {
  unknown <- setdiff(names(view), camera_view_names_3d)
  if (length(unknown) || (length(view) && is.null(names(view))))
    stop("A camera view takes the camera_3d() arguments ", paste(camera_view_names_3d, collapse = ", "), ".", call. = FALSE)
  for (name in names(view)) args[name] <- list(view[[name]])
  args
}

camera_presets_3d <- function() {
  # Dimetric with x foreshortened to half of y and z: sin(azimuth)^2 = 1/8,
  # cos(elevation)^2 = 8/9.
  list(
    default = list(projection = "orthographic", azimuth = -60, elevation = 30, roll = 0),
    isometric = list(projection = "orthographic", azimuth = -45, elevation = atan(1 / sqrt(2)) * 180 / pi, roll = 0),
    dimetric = list(projection = "orthographic", azimuth = -asin(sqrt(1 / 8)) * 180 / pi, elevation = acos(sqrt(8 / 9)) * 180 / pi, roll = 0),
    trimetric = list(projection = "orthographic", azimuth = -30, elevation = 20, roll = 0),
    top = list(projection = "orthographic", azimuth = -90, elevation = 90, roll = 0),
    bottom = list(projection = "orthographic", azimuth = -90, elevation = -90, roll = 0),
    front = list(projection = "orthographic", azimuth = -90, elevation = 0, roll = 0),
    rear = list(projection = "orthographic", azimuth = 90, elevation = 0, roll = 0),
    left = list(projection = "orthographic", azimuth = 180, elevation = 0, roll = 0),
    right = list(projection = "orthographic", azimuth = 0, elevation = 0, roll = 0),
    cabinet = list(projection = "oblique", azimuth = -90, elevation = 0, roll = 0, oblique = c(angle = 45, ratio = 0.5)),
    cavalier = list(projection = "oblique", azimuth = -90, elevation = 0, roll = 0, oblique = c(angle = 45, ratio = 1)),
    military = list(projection = "oblique", azimuth = -45, elevation = 90, roll = 0, oblique = c(angle = -90, ratio = 1))
  )
}

#' Named camera views
#'
#' Returns camera arguments for [coord_3d()], so a preset and further
#' arguments combine with `do.call()`. Explicit non-NULL arguments override
#' the preset.
#' @param preset One of `"default"`, `"isometric"`, `"dimetric"` (x drawn at
#'   half the length of y and z), `"trimetric"`, the six principal views
#'   `"top"`, `"bottom"`, `"front"`, `"rear"`, `"left"` and `"right"` (each
#'   looking along one axis, as placed by [facet_views_3d()]), and the oblique views `"cabinet"` (depth at 45 degrees, half length),
#'   `"cavalier"` (depth at 45 degrees, full length) and `"military"` (the
#'   floor plan turned 45 degrees, heights drawn straight up at full length).
#' @param projection,azimuth,elevation,roll,distance,fov,zoom,target,oblique,up
#'   Overrides of the preset values; see [coord_3d()].
#' @return A named list of [coord_3d()] arguments.
#' @examples
#' d <- data.frame(x = 1:3, y = c(1, 3, 2), z = c(2, 1, 3))
#' p <- ggplot2::ggplot(d, ggplot2::aes(x, y, z = z)) + geom_point_3d()
#' p + do.call(coord_3d, camera_3d("isometric"))
#' p + do.call(coord_3d, c(camera_3d("cabinet"), list(panes = "floor")))
#' @export
camera_3d <- function(preset = c("default", "isometric", "dimetric", "trimetric", "top", "bottom", "front",
                                 "rear", "left", "right", "cabinet", "cavalier", "military"),
                      projection = NULL, azimuth = NULL, elevation = NULL, roll = NULL,
                      distance = NULL, fov = NULL, zoom = NULL, target = NULL, oblique = NULL, up = NULL) {
  values <- camera_presets_3d()[[match.arg(preset)]]
  overrides <- list(projection = projection, azimuth = azimuth, elevation = elevation, roll = roll,
    distance = distance, fov = fov, zoom = zoom, target = target, oblique = oblique, up = up)
  for (name in names(overrides)) if (!is.null(overrides[[name]])) values[[name]] <- overrides[[name]]
  resolve_camera_values_3d(values)
  values
}

# The cameras that coord_3d() camera arguments `values` describe, with
# coord_3d()'s defaults for the rest; one per panel of facet_views_3d().
resolve_camera_values_3d <- function(values) {
  defaults <- formals(coord_3d)[c(camera_view_names_3d, "aspect", "near", "far", "clip_data")]
  defaults <- lapply(defaults, eval, envir = environment(coord_3d))
  defaults$clip <- TRUE
  lapply(camera_panel_args_3d(utils::modifyList(defaults, values)), camera_from_args_3d)
}

Coord3D <- ggplot2::ggproto("Coord3D", ggplot2::Coord,
  frame = NULL,
  space = NULL,
  model = NULL,
  input = NULL,
  isometry = NULL,
  munch_tolerance = 1e-3,
  munch_max_depth = 9L,
  bind_space = function(self, panel_params) {
    spec <- space_spec_3d(self$space %or3d% "euclidean", self$model, self$input,
      self$isometry, self$munch_tolerance, self$munch_max_depth)
    bind_space_3d(spec, panel_params)
  },
  munch = function(self, data, primitives, kinds, counts, panel_params) {
    context <- panel_params$space_context
    if (is.null(context)) return(list(data = data, primitives = primitives, kinds = kinds, counts = counts))
    munch_3d(data, primitives, kinds, counts, context)
  },
  cameras = NULL,
  # Camera of the panel in layout row `index` of `count` panels.
  panel_camera = function(self, index, count) {
    cameras <- self$cameras %or3d% list(self$camera)
    if (length(cameras) == 1L) return(self$camera)
    if (length(cameras) != count) stop("coord_3d() has ", length(cameras), " camera views but the plot has ", count, " panels.", call. = FALSE)
    cameras[[index]]
  },
  # Camera of a panel showing `view`, a list of camera_3d() arguments that
  # replace the coord's own.
  view_camera = function(self, view) {
    if (length(self$cameras) > 1L) stop("Give camera views either to facet_views_3d() or as camera argument vectors of coord_3d(), not both.", call. = FALSE)
    camera_from_args_3d(camera_args_update_3d(self$camera_args, view))
  },
  is_free = function() TRUE,
  is_linear = function() FALSE,
  # The panel takes the shape of the projected frame of its first panel, the
  # support the projection is fitted to at draw time, so the layout places
  # legends and neighbouring panels against the drawn box rather than against
  # empty panel space. A frame fitted per view ("sphere") or a curved space
  # takes the shape the layout gives it, and so do a view zoomed past the
  # frame (zoom > 1), whose scene fills the panel whatever its shape, and
  # panels seen by different cameras, which no one shape fits.
  # Side-by-side stereo puts two square views in one panel.
  aspect = function(self, ranges) {
    if (stereo_side_by_side_3d(self$config$stereo)) return(0.5)
    if (isTRUE(ranges$camera_varies)) return(NULL)
    panel_aspect_3d(ranges)
  },
  setup_params = function(self, data) list(),
  setup_layout = function(self, layout, params) {
    # Views of one scene (facet_views_3d()) share its z scale.
    free <- self$z_scales == "free" && is.null(layout$VIEW)
    layout$SCALE_Z <- if (free) seq_len(nrow(layout)) else rep.int(1L, nrow(layout))
    triples <- paste(layout$SCALE_X, layout$SCALE_Y, layout$SCALE_Z, sep = ":")
    layout$COORD <- match(triples, unique(triples))
    layout
  },
  setup_panel_params = function(self, scale_x, scale_y, params = list()) {
    c(self$axis_view(scale_x, "x"), self$axis_view(scale_y, "y"))
  },
  axis_view = function(self, scale, axis) {
    (self$frame %or3d% FrameBox)$axis_view(scale, self$limits[[axis]], self$expand_axes[[axis]], axis)
  },
  range = function(panel_params) panel_params$ranges,
  backtransform_range = function(panel_params) {
    structure(lapply(c("x", "y", "z"), function(a) panel_params[[a]]$get_transformation()$inverse(panel_params$ranges[[a]])), names = c("x", "y", "z"))
  },
  transform = function(data, panel_params) project_positions_3d(data, panel_params),
  distance = function(self, x, y, panel_params, z = NULL) {
    if (!is.null(panel_params$space_context)) {
      context <- panel_params$space_context
      X <- space_canonical_3d(data.frame(x = x, y = y, z = z %or3d% rep(0, length(x))), context)
      if (nrow(X) < 2L) return(numeric())
      d <- context$space$distance(X[-nrow(X), , drop = FALSE], X[-1L, , drop = FALSE])
      if (!is.numeric(d) || length(d) != nrow(X) - 1L || any(!is.finite(d) | d < 0)) stop("Space distance() must return finite nonnegative distances for paired rows.", call. = FALSE)
      return(d)
    }
    squared <- diff(x / diff(panel_params$ranges$x))^2 + diff(y / diff(panel_params$ranges$y))^2
    if (!is.null(z)) squared <- squared + diff(z / diff(panel_params$ranges$z))^2
    sqrt(squared)
  },
  render_bg = function(panel_params, theme) ggplot2::zeroGrob(),
  render_fg = function(panel_params, theme) ggplot2::zeroGrob(),
  render_axis_h = function(panel_params, theme) list(top = ggplot2::zeroGrob(), bottom = ggplot2::zeroGrob()),
  render_axis_v = function(panel_params, theme) list(left = ggplot2::zeroGrob(), right = ggplot2::zeroGrob()),
  labels = function(labels, panel_params) list(x = NULL, y = NULL),
  draw_panel = function(self, panel, params, theme) {
    collected <- collect_scene_layers(panel, params, theme)
    scene_panel_grob(collected$packets, params, theme, collected$underlay, collected$overlay, collected$frame_packets)
  }
)

normalise_positions_3d <- function(data, panel_params) {
  for (axis in c("x", "y", "z")) {
    family <- if (axis == "z") z_aesthetics else panel_params[[axis]]$aesthetics
    range <- panel_params$ranges[[axis]]
    normal <- paste0("n", axis)
    if (normal %in% names(data)) data[[normal]] <- data[[normal]] * diff(range)
    for (column in intersect(c(family, paste0(".cut_", axis)), names(data))) {
      value <- as.numeric(data[[column]])
      value[value == -Inf] <- range[1L]
      value[value == Inf] <- range[2L]
      data[[column]] <- (value - range[1L]) / diff(range)
    }
  }
  data
}

project_positions_3d <- function(data, panel_params) {
  check_3d_build(!is.null(panel_params$camera) && !is.null(panel_params$ranges$z))
  if (is.null(data$z)) data$z <- rep(0, nrow(data))
  normal <- normalise_positions_3d(data, panel_params)
  coordinates <- normal[c("x", "y", "z")]
  frame <- frame_of_3d(panel_params)
  if (is.null(panel_params$space_context) && !isTRUE(frame$identity)) {
    mapped <- frame$map(as.matrix(coordinates))
    coordinates[] <- lapply(seq_len(3L), function(k) mapped[, k])
  }
  has_end <- any(c("xend", "yend", "zend") %in% names(normal))
  if (has_end) {
    end <- coordinates
    for (axis in c("x", "y", "z")) if (!is.null(normal[[paste0(axis, "end")]])) end[[axis]] <- normal[[paste0(axis, "end")]]
    coordinates <- rbind(coordinates, end)
  }
  valid <- which(Reduce(`&`, lapply(coordinates, is.finite)))
  w <- rep(1, nrow(coordinates))
  if (length(valid) && !is.null(panel_params$space_context)) {
    context <- panel_params$space_context
    X <- space_canonical_3d(space_input_3d(coordinates[valid, , drop = FALSE], context), context)
    mapped <- space_subdivision_3d(context)$map(X)
    coordinates[valid, ] <- as.data.frame(mapped[, 1:3, drop = FALSE])
    w[valid] <- mapped[, 4L]
  }
  projected <- matrix(NA_real_, nrow(coordinates), 6L,
                      dimnames = list(NULL, c("x_npc", "y_npc", "x_camera", "y_camera", "depth", "clip_w")))
  if (length(valid)) {
    n <- length(valid)
    packet <- new_scene_packet(vertices = c(lapply(coordinates[valid, , drop = FALSE], as.double), list(w = w[valid])),
      corners = list(vertex = seq_len(n), source_row = as.integer(valid)),
      markers = list(offset = seq_len(n), footprint_id = rep.int(1L, n), source_row = as.integer(valid)),
      footprints = list(kind = 1L, offset = 1L, count = 0L, radius_x_mm = 0, radius_y_mm = 0, angle = 0),
      styles = data.frame(style_id = 1L), panel_id = panel_params$panel_id)
    viewport <- emit_viewport_3d(panel_params)
    compiled <- scene_compile(packet, panel_params$camera, viewport)
    f <- compiled$fragments
    if (length(f$offset)) {
      for (name in colnames(projected)) projected[f$source_row, name] <- compiled$vertices[[name]][f$offset]
    }
  }
  start <- seq_len(nrow(data))
  out <- data
  out$x <- projected[start, "x_npc"]; out$y <- projected[start, "y_npc"]
  for (axis in c("x", "y", "z")) out[[paste0(".", axis, "_model")]] <- if (is.null(panel_params$space_context)) normal[[axis]] else coordinates[[axis]][start] / w[start]
  for (name in c("x_camera", "y_camera", "depth", "clip_w")) out[[paste0(".", name)]] <- projected[start, name]
  out$.z_camera <- out$.depth
  out$.visible <- is.finite(out$x) & is.finite(out$y)
  if (has_end) {
    out$xend <- projected[start + nrow(data), "x_npc"]
    out$yend <- projected[start + nrow(data), "y_npc"]
  }
  out
}

minimal_scene_panel_3d <- function(packets, params, viewport = new_scene_viewport(100, 100)) {
  if (!identical(params$coord_params$backend$type, "vector")) stop("The minimal integration renderer requires the vector backend.", call. = FALSE)
  scene <- scene_compile(merge_scene_packets(packets, params$panel_id), params$camera, viewport)
  fragments <- scene$fragments
  grobs <- lapply(scene$draw_order, function(i) {
    indices <- seq.int(fragments$offset[i], length.out = fragments$count[i])
    style <- scene$styles[match(fragments$style_id[i], scene$styles$style_id), , drop = FALSE]
    x <- scene$vertices$x_npc[indices]; y <- scene$vertices$y_npc[indices]
    fill <- if (fragments$kind[i] == 1L) fragment_face_fill_3d(scene, i) else style$fill
    gp <- grid::gpar(col = style$colour, fill = fill, alpha = fragments$opacity[i])
    switch(fragments$kind[i], grid::polygonGrob(x, y, gp = gp), grid::linesGrob(x, y, gp = gp),
           grid::pointsGrob(x, y, pch = style$shape, size = grid::unit(style$size, "mm"), default.units = "npc", gp = gp),
           grid::textGrob(style$label, x, y, gp = gp))
  })
  grid::gTree(children = do.call(grid::gList, grobs), scene = scene)
}

# Height over width of the projected frame of one panel, the support its
# camera is fitted to, or NULL where the panel takes the shape the layout
# gives it: a frame fitted per view ("sphere"), a curved space, or a view
# zoomed past the frame.
panel_aspect_3d <- function(params) {
  mode <- params$coord_params$frame %or3d% "sphere"
  if (is.null(params$camera) || identical(mode, "sphere") || !is.null(params$space_context)) return(NULL)
  if (params$camera$zoom > 1) return(NULL)
  fit <- frame_support_3d(params$camera, new_scene_viewport(100, 100), mode, frame_of_3d(params)$bounds())
  if (!all(is.finite(fit$support)) || any(fit$support <= 0)) return(NULL)
  fit$support[2L] / fit$support[1L]
}
