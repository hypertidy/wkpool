## pool_triangulate(engine = "laridae"): conforming mesh, features from the constraints

skip_if_no_laridae <- function() {
  skip_if_not_installed("laridae")
  skip_if_not_installed("decido")
  m <- laridae::lari_new(c(0, 1, 0), c(0, 0, 1), 1:3, c(2L, 3L, 1L))
  skip_if(is.null(laridae::lari_tables(m)$edge_sources), "laridae without edge_sources")
}

tri_area_by <- function(tri, by = ".feature") {
  tab <- pool_triangles(tri)
  vv <- pool_vertices(tri)
  ix <- match(c(tab$.vx0, tab$.vx1, tab$.vx2), vv$.vx)
  n <- nrow(tab)
  X <- matrix(vv$x[ix], n)
  Y <- matrix(vv$y[ix], n)
  a <- abs((X[, 2] - X[, 1]) * (Y[, 3] - Y[, 1]) - (X[, 3] - X[, 1]) * (Y[, 2] - Y[, 1])) / 2
  r <- tapply(a, tab[[by]], sum)
  structure(as.vector(r), names = names(r))
}

test_that("adjacent squares: a conforming mesh, each triangle in its feature", {
  skip_if_no_laridae()
  x <- wk::as_wkb(c("POLYGON ((0 0, 1 0, 1 1, 0 1, 0 0))",
                    "POLYGON ((1 0, 2 0, 2 1, 1 1, 1 0))"))
  tri <- pool_triangulate(establish_topology(x), engine = "laridae")
  expect_s3_class(tri, "wkpool_tri")
  tab <- pool_triangles(tri)
  expect_false(anyNA(tab$.feature))
  expect_setequal(tab$.feature, 1:2)
  expect_equal(unname(tri_area_by(tri)), c(1, 1))
  ## no new vertices without a refinement argument, so 6 vertices, 4 triangles
  expect_equal(nrow(pool_vertices(tri)), 6L)
  expect_equal(nrow(tab), 4L)
})

test_that("holes are not part of the feature", {
  skip_if_no_laridae()
  x <- wk::as_wkb("POLYGON ((0 0, 4 0, 4 4, 0 4, 0 0), (1 1, 1 3, 3 3, 3 1, 1 1))")
  tri <- pool_triangulate(establish_topology(x), engine = "laridae")
  expect_equal(unname(tri_area_by(tri)), 16 - 4)
  expect_true(all(pool_triangles(tri)$.feature == 1L))
})

test_that("a hole filled by another feature is that feature's", {
  skip_if_no_laridae()
  x <- wk::as_wkb(c("POLYGON ((0 0, 4 0, 4 4, 0 4, 0 0), (1 1, 1 3, 3 3, 3 1, 1 1))",
                    "POLYGON ((1 1, 3 1, 3 3, 1 3, 1 1))"))
  tri <- pool_triangulate(establish_topology(x), engine = "laridae")
  expect_equal(unname(tri_area_by(tri)), c(12, 4))
})

test_that("overlapping polygons give a triangle once for each polygon that holds it", {
  skip_if_no_laridae()
  x <- wk::as_wkb(c("POLYGON ((0 0, 2 0, 2 2, 0 2, 0 0))",
                    "POLYGON ((1 1, 3 1, 3 3, 1 3, 1 1))"))
  tri <- pool_triangulate(establish_topology(x), engine = "laridae")
  expect_equal(unname(tri_area_by(tri)), c(4, 4))
})

test_that("multipolygon parts keep their part", {
  skip_if_no_laridae()
  x <- wk::as_wkb("MULTIPOLYGON (((0 0, 1 0, 1 1, 0 1, 0 0)), ((3 0, 4 0, 4 1, 3 1, 3 0)))")
  tri <- pool_triangulate(establish_topology(x), engine = "laridae")
  tab <- pool_triangles(tri)
  expect_length(unique(tab$.part), 2L)
  ## the same part numbers as the ear-cut engine gives
  expect_setequal(tab$.part, pool_triangles(pool_triangulate(establish_topology(x)))$.part)
  expect_equal(unname(tri_area_by(tri, ".part")), c(1, 1))
})

test_that("refinement arguments pass through and add vertices", {
  skip_if_no_laridae()
  x <- wk::as_wkb(c("POLYGON ((0 0, 1 0, 1 1, 0 1, 0 0))",
                    "POLYGON ((1 0, 2 0, 2 1, 1 1, 1 0))"))
  pool <- establish_topology(x)
  tri <- pool_triangulate(pool, engine = "laridae", max_area = 0.02, min_angle = 25)
  expect_gt(nrow(pool_vertices(tri)), 6L)
  expect_equal(unname(tri_area_by(tri)), c(1, 1))
  ## input vertices keep their ids
  merged <- merge_coincident(pool)
  vin <- pool_vertices(merged)
  vout <- pool_vertices(tri)
  expect_equal(vout$x[match(vin$.vx, vout$.vx)], vin$x)
  expect_error(pool_triangulate(pool, engine = "laridae", bogus = 1), "named, from")
})

test_that("triangles are counter-clockwise", {
  skip_if_no_laridae()
  x <- wk::as_wkb("POLYGON ((0 0, 0 1, 1 1, 1 0, 0 0))")   # clockwise ring
  tri <- pool_triangulate(establish_topology(x), engine = "laridae", max_area = 0.1)
  tab <- pool_triangles(tri)
  vv <- pool_vertices(tri)
  ix <- match(c(tab$.vx0, tab$.vx1, tab$.vx2), vv$.vx)
  X <- matrix(vv$x[ix], nrow(tab)); Y <- matrix(vv$y[ix], nrow(tab))
  expect_true(all((X[, 2] - X[, 1]) * (Y[, 3] - Y[, 1]) - (X[, 3] - X[, 1]) * (Y[, 2] - Y[, 1]) > 0))
})

test_that("a real coverage (terra's lux): areas, containment and a conforming boundary", {
  skip_if_no_laridae()
  skip_if_not_installed("terra")
  skip_if_not_installed("geos")
  g <- geos::as_geos_geometry(terra::vect(system.file("ex/lux.shp", package = "terra")))
  pool <- establish_topology(g)
  for (args in list(list(), list(min_angle = 25, max_area = 5e-5))) {
    tri <- do.call(pool_triangulate, c(list(pool, engine = "laridae"), args))
    tab <- pool_triangles(tri)
    expect_false(anyNA(tab$.feature))
    a <- tri_area_by(tri)
    expect_setequal(as.integer(names(a)), seq_along(g))
    expect_equal(unname(a), geos::geos_area(g)[as.integer(names(a))], tolerance = 1e-9)
    ## every triangle lies in its own feature
    vv <- pool_vertices(tri)
    ix <- match(c(tab$.vx0, tab$.vx1, tab$.vx2), vv$.vx)
    X <- matrix(vv$x[ix], nrow(tab)); Y <- matrix(vv$y[ix], nrow(tab))
    cen <- geos::as_geos_geometry(wk::xy(rowMeans(X), rowMeans(Y), crs = wk::wk_crs(g)))
    expect_true(all(geos::geos_intersects(cen, g[tab$.feature])))
    ## conforming: the edges used once are the outer boundary and nothing else
    e <- rbind(cbind(tab$.vx0, tab$.vx1), cbind(tab$.vx1, tab$.vx2), cbind(tab$.vx2, tab$.vx0))
    k <- paste(pmin(e[, 1], e[, 2]), pmax(e[, 1], e[, 2]))
    eu <- e[k %in% names(which(table(k) == 1)), , drop = FALSE]
    ia <- match(eu[, 1], vv$.vx); ib <- match(eu[, 2], vv$.vx)
    blen <- sum(sqrt((vv$x[ia] - vv$x[ib])^2 + (vv$y[ia] - vv$y[ib])^2))
    outer <- geos::geos_length(geos::geos_boundary(geos::geos_unary_union(geos::geos_make_collection(g))))
    expect_equal(blen, outer, tolerance = 1e-9)
  }
})
