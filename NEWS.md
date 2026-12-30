# SurfaceMesh 0.1.5 (2026-12-30)

 * Fix vignette build error on headless MacOS.
 * Fix build error on musl due to Boost libraries currently missing from package BH.
 * Avoid integer division by zero in valgrindExtra build by temporarily excluding alpha wrapping.
 * Avoid rand symbol in export_remesh_smooth.o by temporarily excluding smoothing.

# SurfaceMesh 0.1.2 (2026-10-30)

Initial release to CRAN.
