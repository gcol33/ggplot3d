# Referee and surface benchmarks

Run all commands from the repository root, using Windows R 4.6.1.

```powershell
& 'C:/Program Files/R/R-4.6.1/bin/Rscript.exe' bench/run-referee.R
& 'C:/Program Files/R/R-4.6.1/bin/Rscript.exe' bench/preview-referee.R
powershell.exe -NoProfile -ExecutionPolicy Bypass -File bench/run-benchmarks.ps1
powershell.exe -NoProfile -ExecutionPolicy Bypass -File bench/run-benchmarks.ps1 -Packages ggplot3d -CellSizes 100 -Mode profile
```

Raster pipeline timings and the pixel comparison of the rasteriser against a
saved reference run:

```powershell
& 'C:/Program Files/R/R-4.6.1/bin/Rscript.exe' bench/raster-bench.R bench/raster-results.csv "" 8 2 3
& 'C:/Program Files/R/R-4.6.1/bin/Rscript.exe' bench/raster-compare.R save reference.rds
& 'C:/Program Files/R/R-4.6.1/bin/Rscript.exe' bench/raster-compare.R compare reference.rds
```

`raster-cases.R` builds the scene packets directly: 1e5 and 1e6 triangle
surfaces, 1e6 markers, eight stacked translucent surfaces and 2000 text anchors
over a surface, on a 150 mm square panel at 150 dpi with antialias 2. The bench
arguments are output file, cases, threads, antialias and repetitions.
`raster-results-2026-11-13.csv` holds the timings of the per-pass renderer of
commit b7a6f5f and of the tiled renderer with one and eight threads.

`point-backends.R` times `ggsave()` of a 6 in, 150 dpi PNG of N normal points
per backend (`vector`, `raster`, `splat`); `point-backends-2026-11-13.csv`
holds the measurements behind the vector marker limit. The two raster rows at
1e5 points come from separate runs (0.54 s and 1.15 s).

`viewer-bench.R` compares the interactive viewer with rgl on the same surface
grid (100, 316 and 1000 cells, so 2e4, 2e5 and 2e6 triangles): the time to
build the widget, the size of the saved HTML (without its shared libraries),
the time until the first frame, and, while the camera turns by one degree per
animation frame for five seconds, the frame rate and the CPU time of one
redraw call. It runs headless Chrome through chromote with the GPU allowed and
records the WebGL renderer string with every row, so a software fallback shows
in the table. The display refresh rate caps the frame rate.

```powershell
& 'C:/Program Files/R/R-4.6.1/bin/Rscript.exe' bench/viewer-bench.R <outdir> 100 316 1000
```

The matrix runner scores every fixture diagnostically. Testthat additionally
gates acceptance on the returned `exact_visibility` and `footprint_clipping`
capabilities. `referee-matrix.csv` preserves both results. Each failure saves an
RDS reproduction with input packet, camera and incorrect pixel locations. The
preview script compares independent rays on the left with painted compiled
fragments on the right, including alpha compositing.

The PowerShell benchmark launcher starts one package/grid worker at a time.
Each worker runs an immutable copy of the script; R source checksums are retained.
Windows job objects constrain each worker and its descendants to less than
4 GiB of committed memory. R allocation failures are recorded, and a hard process
termination retains its exit code, stderr and the last complete timing stage.
Peak committed memory is queried from the job object. Each grid has exactly
50 x 50, 100 x 100, 200 x 200 or 316 x 316 cells, with one additional vertex on
each axis. ggplot3d triangulates each cell; ggcube 0.3.0 retains quads. Both receive
the same deterministic input coordinates and the same explicit transparent
panel border. See `visual-defect.md` for the border reproduction.

Three repetitions measure build, gtable, PNG/SVG `ggsave(gtable)` and PNG/SVG
`ggsave(plot)` separately. The latter two include the complete public plotting
pipeline. Surface compilation is deferred until device drawing. Medians require
three complete repetitions; partial runs retain their raw stage timings. SVG
bytes describe the gtable output. Profile mode uses a separate process for the
100 x 100 ggplot3d build/gtable and direct PNG save, with a 0.01 s sampling interval.
The profile is retained even if that attempt raises an R error.

Raw timings, profiles, device outputs, session information, engine DLL checksum,
hardware and memory logs live under `raw-<date>/`. `summarise.R` produces dated
CSV and Markdown summaries. `run-date.txt` fixes the experiment date across
overnight execution; set it before starting a new experiment. Background workloads belonging to other sessions are
left running. Benchmark numbers therefore describe the host's ambient load.

The test suite uses `testthat`; preview and benchmark scripts use `ragg` and
`svglite`, already in Suggests. `ggcube` 0.3.0 is a benchmark-only requirement.
`devtools` is required by the explicitly requested development runners. The
oracle itself uses base R and needs no additional package.
