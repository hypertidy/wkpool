# pool_triangulate(engine = "laridae"): a conforming, refinable constrained
# Delaunay triangulation of all the polygons in a pool at once. Experimental.
#
# The polygon rings of the pool are the constraint segments, so features that
# share a boundary share its vertices and edges, and the refinement adds
# vertices (never moves one). Which feature a triangle belongs to is then
# worked out from the constraints alone: a seed point inside each polygon
# is located in the mesh, and the polygon is the set of triangles reached from
# it without crossing one of that polygon's own boundary edges.

pool_triangulate_laridae <- function(x, ...) {
  if (!requireNamespace("laridae", quietly = TRUE)) {
    stop("pool_triangulate(engine = \"laridae\") requires the 'laridae' package")
  }
  if (!requireNamespace("decido", quietly = TRUE)) {
    stop("pool_triangulate(engine = \"laridae\") requires the 'decido' package (for a point inside each polygon)")
  }
  dots <- list(...)
  refine_args <- c("min_angle", "max_area", "size", "max_steiner", "min_edge_length")
  unknown <- setdiff(names(dots), refine_args)
  if (length(unknown) || (length(dots) && is.null(names(dots)))) {
    stop("arguments for engine = \"laridae\" must be named, from: ",
         paste(refine_args, collapse = ", "), call. = FALSE)
  }

  x <- merge_coincident(x)
  crs <- attr(x, "crs", exact = TRUE)
  geodesic <- attr(x, "geodesic", exact = TRUE)
  path <- pool_path(x)
  paths <- pool_paths(x)
  if (is.null(path) || is.null(paths)) {
    stop("pool_triangulate() needs path provenance: build the pool with establish_topology()")
  }
  v <- pool_vertices(x)
  segs <- pool_segments(x)

  # constraints: the segments of the closed rings, in pool order
  by_path <- split(seq_along(path), factor(path, levels = paths$.path))
  is_ring <- vapply(by_path, function(i) !is.null(ring_chain(segs$.vx0[i], segs$.vx1[i], v)),
                    logical(1))
  empty <- function() new_wkpool_tri(v, integer(), integer(), integer(), feature = integer(),
                                     part = integer(), paths = paths, crs = crs, geodesic = geodesic)
  if (!any(is_ring)) return(empty())
  keep <- path %in% paths$.path[is_ring]
  S <- segs[keep, , drop = FALSE]
  spath <- path[keep]

  # a polygon is a (feature, part); every ring path belongs to one
  rp <- paths[is_ring, , drop = FALSE]
  poly_key <- paste(rp$.feature, rp$.part, sep = "/")
  poly_levels <- unique(poly_key)
  poly_of_path <- match(poly_key, poly_levels)[match(spath, rp$.path)]   # per constraint segment
  first <- match(poly_levels, poly_key)
  poly_feature <- rp$.feature[first]
  poly_part <- rp$.part[first]
  npoly <- length(poly_levels)

  # the mesh
  m <- laridae::lari_new(v$x, v$y, s0 = vx_match(S$.vx0, v$.vx), s1 = vx_match(S$.vx1, v$.vx))
  if (length(dots)) do.call(laridae::lari_refine, c(list(m), dots, list(erase = "outer")))
  tb <- laridae::lari_tables(m, erase = "outer")
  if (is.null(tb$edge_sources)) {
    stop("pool_triangulate(engine = \"laridae\") needs a laridae that returns 'edge_sources' ",
         "from lari_tables() (laridae > 0.1.1)", call. = FALSE)
  }
  V <- tb$vertices
  Tr <- tb$triangles
  nt <- nrow(Tr)
  if (nt == 0L) return(empty())

  # vertex ids: input vertices keep their pool id, new vertices get new ones
  nin <- nrow(v)
  vx <- ifelse(V$id <= nin, v$.vx[pmin(V$id, nin)], max(v$.vx) + (V$id - nin))
  vx <- as.integer(vx)

  # triangle sides, and the triangle across each side
  a <- cbind(Tr$v0, Tr$v1, Tr$v2)
  b <- cbind(Tr$v1, Tr$v2, Tr$v0)
  key <- function(p, q) pmin(p, q) * (nrow(V) + 1) + pmax(p, q)
  sk <- key(a, b)
  ord <- order(sk)
  nb <- matrix(NA_integer_, nt, 3L)
  s_sorted <- sk[ord]
  dup <- which(s_sorted[-length(s_sorted)] == s_sorted[-1L])
  i <- ord[dup]; j <- ord[dup + 1L]                       # linear positions of the two sides
  nb[i] <- (j - 1L) %% nt + 1L
  nb[j] <- (i - 1L) %% nt + 1L

  # the polygons that each constraint edge bounds
  es <- tb$edge_sources
  seg_edge_key <- key(tb$segments$v0, tb$segments$v1)
  es_poly <- poly_of_path[es$segment]
  es_key <- seg_edge_key[es$edge]
  blocked_by <- split(es_key, factor(es_poly, levels = seq_len(npoly)))

  # a point inside each polygon: the centroid of its first ear-cut triangle
  ear <- pool_triangulate(x, engine = "decido")
  et <- pool_triangles(ear)
  vi <- vx_match(c(et$.vx0, et$.vx1, et$.vx2), v$.vx)
  nn <- nrow(et)
  seed_xy <- cbind(rowMeans(matrix(v$x[vi], nn)), rowMeans(matrix(v$y[vi], nn)))
  et_poly <- match(paste(et$.feature, et$.part, sep = "/"), poly_levels)
  pick <- match(seq_len(npoly), et_poly)
  if (anyNA(pick)) stop("a polygon has no triangle to seed from")
  vtmp <- data.frame(.vx = vx, x = V$x, y = V$y)
  loc <- tri_locate(new_wkpool_tri(vtmp, vx[Tr$v0], vx[Tr$v1], vx[Tr$v2]), seed_xy[pick, , drop = FALSE])
  if (anyNA(loc)) stop("a polygon's seed point is not in the mesh")

  # flood fill each polygon from its seed, never across its own boundary
  members <- vector("list", npoly)
  for (p in seq_len(npoly)) {
    blocked <- matrix(sk %in% blocked_by[[p]], nt, 3L)
    visited <- logical(nt)
    frontier <- loc[p]; visited[frontier] <- TRUE
    repeat {
      cand <- nb[frontier, , drop = FALSE]
      cand <- unique(cand[!blocked[frontier, , drop = FALSE] & !is.na(cand)])
      cand <- cand[!visited[cand]]
      if (!length(cand)) break
      visited[cand] <- TRUE
      frontier <- cand
    }
    members[[p]] <- which(visited)
  }
  tri_poly <- rep(seq_len(npoly), lengths(members))
  tri_row <- unlist(members, use.names = FALSE)

  # counter-clockwise
  t0 <- Tr$v0[tri_row]; t1 <- Tr$v1[tri_row]; t2 <- Tr$v2[tri_row]
  area2 <- (V$x[t1] - V$x[t0]) * (V$y[t2] - V$y[t0]) - (V$x[t2] - V$x[t0]) * (V$y[t1] - V$y[t0])
  flip <- area2 < 0
  tmp <- t1[flip]; t1[flip] <- t2[flip]; t2[flip] <- tmp

  new_wkpool_tri(data.frame(.vx = vx, x = V$x, y = V$y),
                 vx[t0], vx[t1], vx[t2],
                 feature = poly_feature[tri_poly], part = poly_part[tri_poly],
                 paths = paths, crs = crs, geodesic = geodesic)
}
