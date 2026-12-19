seg_pairs <- function(p) {
  data.frame(vx0 = vctrs::field(p, ".vx0"), vx1 = vctrs::field(p, ".vx1"))
}
seg_coords <- function(p) {
  v <- pool_vertices(p)
  i0 <- match(vctrs::field(p, ".vx0"), v$.vx)
  i1 <- match(vctrs::field(p, ".vx1"), v$.vx)
  cbind(v$x[i0], v$y[i0], v$x[i1], v$y[i1])
}

test_that("a corner on a neighbour's edge becomes a shared edge", {
  x <- wk::wkt(c(
    "POLYGON ((0 0, 2 0, 2 2, 0 2, 0 0))",
    "POLYGON ((2 0, 3 0, 3 1, 2 1, 2 0))"
  ))
  pool <- merge_coincident(establish_topology(x))
  expect_equal(nrow(find_shared_edges(pool)), 0L)
  s <- split_at_vertices(pool)
  expect_s3_class(s, "wkpool")
  expect_equal(length(s), length(pool) + 1L)
  expect_identical(pool_vertices(s), pool_vertices(pool))
  sh <- find_shared_edges(s)
  expect_equal(length(unique(sh$edge_key)), 1L)
  e <- seg_coords(s)[sh$segment_idx[1], ]
  expect_setequal(list(e[1:2], e[3:4]), list(c(2, 0), c(2, 1)))
})

test_that("pieces keep provenance and run in order", {
  x <- wk::wkt(c(
    "POLYGON ((0 0, 4 0, 4 4, 0 4, 0 0))",
    "POLYGON ((4 1, 5 1, 5 2, 4 2, 4 1))"
  ))
  pool <- merge_coincident(establish_topology(x))
  s <- split_at_vertices(pool)
  # a's right edge (4 0 -> 4 4) now runs 4 0 -> 4 1 -> 4 2 -> 4 4
  cs <- seg_coords(s)[vctrs::field(s, ".feature") == 1L, ]
  expect_equal(nrow(cs), 6L)
  expect_equal(cs[-1, 1:2], cs[-nrow(cs), 3:4])
  expect_equal(cs[2:4, 1:2], rbind(c(4, 0), c(4, 1), c(4, 2)))
  expect_equal(vctrs::field(s, ".path")[vctrs::field(s, ".feature") == 1L],
               rep(vctrs::field(pool, ".path")[1], 6L))
  # rings rebuild with the same area
  ar <- function(p) sum(abs(vapply(find_cycles(p), cycle_signed_area, 0, pool = pool_vertices(p))))
  a0 <- ar(pool)
  a1 <- ar(s)
  expect_equal(a1, a0)
})

test_that("a Sutherland-Hodgman bridge becomes edges run once each way", {
  # a comb clipped at x = 4096: the clip line is run up once and down
  # twice, with different breaks
  r <- rbind(c(500, 300), c(4096, 300), c(4096, 3800), c(500, 3800),
             c(500, 3100), c(4096, 3100), c(4096, 2400), c(500, 2400),
             c(500, 1700), c(4096, 1700), c(4096, 1000), c(500, 1000))
  wkt <- sprintf("POLYGON ((%s))",
                 paste(apply(rbind(r, r[1, ]), 1, paste, collapse = " "), collapse = ", "))
  pool <- merge_coincident(establish_topology(wk::wkt(wkt)))
  s <- split_at_vertices(pool)
  expect_equal(length(s), 16L)
  p <- seg_pairs(s)
  key <- paste(pmin(p$vx0, p$vx1), pmax(p$vx0, p$vx1))
  dup <- key[duplicated(key)]
  expect_equal(length(dup), 2L)
  for (k in dup) {
    hit <- p[key == k, ]
    expect_equal(nrow(hit), 2L)
    expect_equal(hit$vx0[1], hit$vx1[2])
  }
})

test_that("a hole touching its shell at a vertex splits the shell edge", {
  x <- wk::wkt("POLYGON ((0 0, 4 0, 4 4, 0 4, 0 0), (2 0, 3 1, 1 1, 2 0))")
  pool <- merge_coincident(establish_topology(x))
  s <- split_at_vertices(pool)
  expect_equal(length(s), length(pool) + 1L)
  expect_true(any(apply(seg_coords(s), 1, function(e) all(e == c(0, 0, 2, 0)))))
})

test_that("the test is exact", {
  # (1, 0.5) is exactly on 0 0 -> 4 2; (1, 1/3) is not exactly on 0 0 -> 3 1
  x <- wk::wkt(c("LINESTRING (0 0, 4 2)", "POINT (1 0.5)"))
  expect_equal(length(split_at_vertices(establish_topology(x))), 2L)
  y <- wk::wkt(c("LINESTRING (0 0, 3 1)", sprintf("LINESTRING (1 %.17g, 1 2)", 1/3)))
  expect_equal(length(split_at_vertices(establish_topology(y))), 2L)
  # ends and points beyond the ends do not split
  z <- wk::wkt(c("LINESTRING (0 0, 2 0)", "LINESTRING (2 0, 3 0)", "LINESTRING (-1 0, -1 1)"))
  expect_equal(length(split_at_vertices(establish_topology(z))), 3L)
})

test_that("no touches is a no-op, and reversed segments order pieces backwards", {
  x <- wk::wkt(c("POLYGON ((0 0, 1 0, 1 1, 0 1, 0 0))", "POLYGON ((2 0, 3 0, 3 1, 2 0))"))
  pool <- merge_coincident(establish_topology(x))
  expect_identical(split_at_vertices(pool), pool)
  y <- wk::wkt(c("LINESTRING (5 0, 0 0)", "LINESTRING (1 0, 1 1)", "LINESTRING (3 0, 3 1)"))
  s <- split_at_vertices(establish_topology(y))
  cs <- seg_coords(s)[vctrs::field(s, ".feature") == 1L, ]
  expect_equal(cs[, 1], c(5, 3, 1))
  expect_equal(cs[, 3], c(3, 1, 0))
})

test_that("split_at_vertices needs a wkpool", {
  expect_error(split_at_vertices(1), "wkpool")
})
