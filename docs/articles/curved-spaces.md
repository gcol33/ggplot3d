# Plotting curved spaces and spacetime

Ordinary plots assume flat space, where straight lines are the shortest
paths and parallel lines never meet. Spherical and hyperbolic space
curve in opposite directions, and spacetime adds a time axis with its
own sign in the distance formula. This article draws data in each of
them with coordinate systems that keep their own geometry: geodesics
stay geodesics, and an isometry of the space moves the data without
distorting it. Installation is covered in [Get
started](https://gillescolling.com/ggplot3d/articles/ggplot3d.md).
[Viewing Thurston geometries from
inside](https://gillescolling.com/ggplot3d/articles/thurston-geometries.md)
renders the view from inside these spaces with the ray-marching backend.

``` r

library(ggplot2)
library(ggplot3d)
```

## Spherical geometry

The three-sphere is the set of points at unit distance from the origin
in four dimensions.
[`coord_spherical_geometry_3d()`](https://gillescolling.com/ggplot3d/reference/coord_spherical_geometry_3d.md)
draws it through the stereographic chart, which sends great circles to
circles or lines, or the gnomonic chart, which sends them to straight
lines. An `isometry` such as
[`rotate_4d()`](https://gillescolling.com/ggplot3d/reference/rotate_4d.md)
moves the whole sphere. A square grid of segments drawn after a rotation
that mixes x and w bends into arcs, because the rotation moves the
segments off the great circles that the chart draws as straight lines.

``` r

along <- seq(-0.8, 0.8, length.out = 9)
steps <- seq(-0.8, 0.8, by = 0.4)
grid_lines <- rbind(
  data.frame(x = rep(along, 5), y = rep(steps, each = 9), id = rep(1:5, each = 9)),
  data.frame(x = rep(steps, each = 9), y = rep(along, 5), id = rep(6:10, each = 9)))
grid_lines$z <- 0
ggplot(grid_lines, aes(x, y, z = z, group = id)) +
  geom_path_3d(colour = "#2E6F9E", linewidth = 0.8) +
  coord_spherical_geometry_3d(isometry = rotate_4d("xw", 0.6), extent = 2, zoom = 2,
                              target = c(0.62, 0.5, 0.5), elevation = 60)
```

![A square grid of segments in the stereographic chart of the
three-sphere, bent into arcs by a
rotation.](curved-spaces_files/figure-html/spherical-geometry-1.svg)

## The Hopf fibration

The Hopf map sends every point of the three-sphere to a point of the
ordinary two-sphere, and the points that land on the same place form a
great circle, called a fibre. Fibres over distinct points never meet but
link each other once (Johnson
[2011](https://nilesjohnson.net/hopf.html)).
[`stat_hopf_fibre_3d()`](https://gillescolling.com/ggplot3d/reference/stat_hopf_fibre_3d.md)
takes base points as `lon` and `lat` and draws their fibres as tubes in
the stereographic chart. Six points on the equator give six linked
circles.

``` r

base <- data.frame(lon = seq(0, 300, by = 60), lat = 0, id = factor(1:6))
ggplot(base, aes(lon = lon, lat = lat, fill = id)) +
  stat_hopf_fibre_3d(n = 48) +
  scale_fill_manual(values = c("#2E6F9E", "#B5342B", "#3F7A3D",
                               "#9E5E0F", "#7A4F9E", "#2A7A7A"), guide = "none") +
  coord_spherical_geometry_3d(zoom = 1.6)
```

![Six linked tubes in the stereographic chart, the Hopf fibres over six
points on the equator, each passing through all the
others.](curved-spaces_files/figure-html/hopf-1.svg)

`what = "base"` draws the base points on the two-sphere, and
`what = "torus"` draws the torus formed by all the fibres over one
circle of latitude.

## Hyperbolic space

Hyperbolic space has constant negative curvature: the circumference of a
circle grows exponentially with its radius.
[`coord_hyperbolic_3d()`](https://gillescolling.com/ggplot3d/reference/coord_hyperbolic_3d.md)
draws it in the Poincaré ball, where the whole space fits inside a unit
ball and geodesics are arcs that meet the boundary at right angles. The
six chords below join every second corner of a hexagon; drawn as
geodesics, they bow toward the centre of the ball.

``` r

angle <- seq(0, 2 * pi, length.out = 7)[-7]
ends <- c(angle, angle[c(3:6, 1:2)])
chords <- data.frame(x = 0.7 * cos(ends), y = 0.7 * sin(ends),
                     id = rep(1:6, 2), z = 0)
ggplot(chords, aes(x, y, z = z, group = id)) +
  geom_path_3d(colour = "#2E6F9E", linewidth = 1) +
  coord_hyperbolic_3d(model = "poincare", extent = 1,
                      distance_breaks = c(0.5, 1, 1.5), elevation = 60, zoom = 1.15)
```

![Six hyperbolic geodesics drawn as arcs inside the Poincare ball, with
circles of equal hyperbolic distance from the
centre.](curved-spaces_files/figure-html/hyperbolic-1.svg)

`distance_breaks` draws circles at the given hyperbolic distances from
the origin, so equal steps in distance appear ever closer together
toward the rim. `inside = TRUE` with an `observer` renders the view from
a point inside the space.

## Trees in hyperbolic space

The number of nodes in a balanced tree grows exponentially with depth,
as the volume of hyperbolic space does with radius, so trees embed in
hyperbolic space with little distortion (Munzner
[1997](https://graphics.stanford.edu/papers/h3/); Sarkar
[2011](https://homepages.inf.ed.ac.uk/rsarkar/papers/HyperbolicDelaunayFull.pdf)).
[`stat_tree_hyperbolic_3d()`](https://gillescolling.com/ggplot3d/reference/stat_tree_hyperbolic_3d.md)
lays out a tree from an edge list with `from` and `to`.

``` r

edges <- data.frame(from = c(1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6, 7, 7),
                    to = 2:15)
ggplot(edges) +
  stat_tree_hyperbolic_3d(colour = "grey50") +
  stat_tree_hyperbolic_3d(what = "nodes", size = 3, colour = "#B5342B") +
  coord_hyperbolic_3d(extent = 1)
```

![A tree of fifteen nodes laid out in the Poincare ball, the branches
spreading toward the
boundary.](curved-spaces_files/figure-html/tree-1.svg)

[`hyperbolic_focus_3d()`](https://gillescolling.com/ggplot3d/reference/hyperbolic_focus_3d.md)
returns the hyperbolic translations that bring a chosen point to the
centre, one per frame, for `animate_3d(isometry = )`, so a movie can
move the focus through the tree while every distance stays the same.

## Spacetime and light cones

In Minkowski spacetime the squared interval between the origin and an
event is $`s^2 = t^2 - x^2 - y^2`$ in units where the speed of light
is 1. Events with $`s^2 = 0`$ form the light cone of the origin.
[`coord_spacetime_3d()`](https://gillescolling.com/ggplot3d/reference/coord_spacetime_3d.md)
draws two space axes and time upward, and
[`stat_light_cone_3d()`](https://gillescolling.com/ggplot3d/reference/stat_light_cone_3d.md)
draws the cone or a surface of constant interval.

``` r

ggplot() +
  stat_light_cone_3d(extent = 2, n = 16, alpha = 0.4, fill = "#9E5E0F") +
  coord_spacetime_3d()
```

![The future and past light cones of the origin drawn as translucent
cones meeting at a
point.](curved-spaces_files/figure-html/light-cone-1.svg)

Each value of `interval` gives one surface of events at the same
interval from the origin. A positive value, such as `interval = 1`,
gives two bowls inside the cone, one in the future and one in the past:
the events reached after proper time 1 by clocks leaving the origin at
any speed. A negative value gives a single surface outside the cone, the
events at proper distance 1 from the origin that no signal from the
origin can reach. In a diagram with one space axis these surfaces are
the two families of hyperbolas on either side of the light cone.

``` r

ggplot() +
  stat_light_cone_3d(extent = 2, n = 24, alpha = 0.25, fill = "grey50") +
  stat_light_cone_3d(extent = 2, n = 24, interval = 1, alpha = 0.5, fill = "#B5342B") +
  stat_light_cone_3d(extent = 2, n = 24, interval = -1, alpha = 0.5, fill = "#2A7A7A") +
  coord_spacetime_3d()
```

![The light cone of the origin between two hyperboloids: a two-sheeted
one inside the cone at positive interval and a one-sheeted one around it
at negative
interval.](curved-spaces_files/figure-html/hyperboloids-1.svg)

`interval = 1` with `sheet = "future"` draws only the future bowl, which
is a model of hyperbolic space.
[`lorentz_boost_3d()`](https://gillescolling.com/ggplot3d/reference/lorentz_boost_3d.md)
takes rapidity, the inverse hyperbolic tangent of speed divided by the
speed of light. For a speed of 0.5 along x in these units, the event at
rest one unit after the origin moves to a time of
$`\gamma = 1/\sqrt{1 - 0.5^2} \approx 1.155`$.

``` r

speed <- 0.5
boost <- lorentz_boost_3d(rapidity = atanh(speed), direction = c(1, 0, 0))
event <- boost %*% c(0, 0, 0, 1)
event
#>           [,1]
#> [1,] 0.5773503
#> [2,] 0.0000000
#> [3,] 0.0000000
#> [4,] 1.1547005
```

## Black holes

The Schwarzschild solution describes spacetime around a mass $`M`$.
[`stat_embedding_3d()`](https://gillescolling.com/ggplot3d/reference/stat_embedding_3d.md)
draws Flamm’s paraboloid, the equatorial plane at one instant shaped so
that distances along it are true radial distances, outside the
Schwarzschild radius `rs` (Sadegh, Kiani and Nouri-Zonoz
[2024](https://arxiv.org/abs/2308.03104)).

``` r

ggplot() +
  stat_embedding_3d(rs = 1, n = c(24, 12), fill = "#2A7A7A") +
  coord_3d()
```

![Flamm's paraboloid, a funnel-shaped surface that narrows toward the
Schwarzschild radius.](curved-spaces_files/figure-html/embedding-1.svg)

The paraboloid shows one plane through the mass.
[`stat_gravity_lattice_3d()`](https://gillescolling.com/ggplot3d/reference/stat_gravity_lattice_3d.md)
shows the whole space around it as a cubic lattice. A ruler laid from
the corners of the cube toward the mass measures more length than the
flat lattice has room for, so each lattice point is drawn at its true
radial distance from the corners and moves toward the mass. Sideways
lengths cannot be drawn true as well, because no flat picture holds the
curved space without stretching it somewhere. Mapping `rs` and faceting
on it puts the flat lattice beside the curved one, and the computed
`lapse` colours each point by how fast a clock held there runs compared
with a clock far away.

``` r

spaces <- data.frame(rs = c(0, 0.3), space = c("Flat space", "Schwarzschild, rs = 0.3"))
ggplot(spaces, aes(rs = rs, colour = after_stat(lapse))) +
  stat_gravity_lattice_3d(breaks = 4, linewidth = 0.6) +
  stat_gravity_lattice_3d(breaks = 4, what = "nodes", size = 1.2) +
  annotate_3d("point", x = 0, y = 0, z = 0, colour = "#9E5E0F", size = 4) +
  scale_colour_gradient(low = "#B5342B", high = "#2E6F9E", limits = c(0, 1),
                        name = "Clock rate") +
  facet_wrap(~space) +
  coord_3d(axes = character(), panes = character(), box = "none")
```

![Two cubic lattices around a central mass: on the left flat space with
straight lines, on the right Schwarzschild space with lines pulled
toward the mass and coloured red where clocks run
slow.](curved-spaces_files/figure-html/gravity-lattice-1.svg)

Several masses are several rows of one group, their centres mapped to
`x`, `y` and `z` and their radii to `rs`. Each pulls the lattice toward
itself as a single mass does, and the pulls and the slowing of clocks
add up. Adding them is the weak-field approximation, close while each
mass is small against its distance from the other; no exact solution
holds two free masses still. Below, a moon circles an earth. Its `rs` is
a quarter of the earth’s instead of the true 1/81, so that its pull
shows; one row per body and frame, and `animate_3d(time = "frame")`,
move it around the orbit.

``` r

orbit <- do.call(rbind, lapply(0:23, function(i) {
  angle <- 2 * pi * i / 24
  data.frame(frame = i, body = c("earth", "moon"),
             x = c(0, 0.62 * cos(angle)), y = c(0, 0.62 * sin(angle)), z = 0,
             rs = c(0.24, 0.06), size = c(4, 2.5))
}))
pull <- ggplot(orbit, aes(x, y, z = z, rs = rs, group = frame)) +
  stat_gravity_lattice_3d(aes(colour = after_stat(lapse)), breaks = 5, n = 10,
                          linewidth = 0.5) +
  geom_point_3d(aes(size = size), colour = "#9E5E0F") +
  scale_size_identity() +
  scale_colour_gradient(low = "#B5342B", high = "#2E6F9E", limits = c(0.4, 1),
                        name = "Clock rate") +
  coord_3d(elevation = 35, axes = character(), panes = character(), box = "none")
animate_3d(pull, time = "frame", fps = 8, format = "gif",
           width = 600, height = 480, dpi = 100)
```

![A cubic lattice pulled toward an earth at its centre and toward a
smaller moon circling it, the lattice lines bending after the moon as it
moves and turning red near both bodies where clocks run
slow.](curved-spaces_files/figure-html/earth-moon-show-1.gif)

![A cubic lattice pulled toward an earth at its centre and toward a
smaller moon circling it, the lattice lines bending after the moon as it
moves and turning red near both bodies where clocks run
slow.](curved-spaces_files/figure-html/earth-moon-show-2.gif)

[`stat_geodesic_ode_3d()`](https://gillescolling.com/ggplot3d/reference/stat_geodesic_ode_3d.md)
integrates the orbit of a test particle in the equatorial plane for a
given mass `M`, angular momentum `L` and starting inverse radius `u0`.
The orbit below precesses: each pass closest to the mass occurs at a
later angle.

``` r

ggplot() +
  stat_geodesic_ode_3d(M = 1, L = 4, u0 = 0.1, n = 300, colour = "#7A4F9E") +
  coord_3d(elevation = 70)
```

![A precessing orbit around a central mass, tracing a rosette in the
equatorial plane.](curved-spaces_files/figure-html/orbit-1.svg)

## References

Johnson, N. (2011). A visualization of the Hopf fibration.
<https://nilesjohnson.net/hopf.html>

Munzner, T. (1997). H3: laying out large directed graphs in 3D
hyperbolic space. <https://graphics.stanford.edu/papers/h3/>

Sadegh, M., Kiani, M. and Nouri-Zonoz, M. (2024). Embedding diagrams in
stationary spacetimes. <https://arxiv.org/abs/2308.03104>

Sarkar, R. (2011). Low distortion Delaunay embedding of trees in
hyperbolic plane.
<https://homepages.inf.ed.ac.uk/rsarkar/papers/HyperbolicDelaunayFull.pdf>
