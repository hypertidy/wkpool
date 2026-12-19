# split_at_vertices: the noded rung of vertex identity

#' Split segments at the vertices lying inside them
#'
#' Where a vertex of the pool lies exactly on another segment, strictly
#' between its ends (a T-junction, or a touch), the segment is split there,
#' so the vertex becomes a shared vertex and the pieces of edge on either
#' side can be shared edges. No vertex is added or moved: only segments are
#' split, into pieces that run between existing vertices.
#'
#' @param x A wkpool. It is passed through [merge_coincident()] first
#'   (exact), so that each position is one vertex.
#' @return A wkpool on the same vertices, with each split segment replaced
#'   in place by its pieces, in order from its start to its end. Each piece
#'   keeps the fields of the segment it came from (`.feature`, `.path` and
#'   any others), so feature and ring provenance survive.
#'
#' @details
#' Exact coincidence ([merge_coincident()] with `tolerance = 0`) finds a
#' shared boundary only when both sides have a vertex at every place
#' either side does. Two polygons can share part of an edge without that:
#' a neighbour's corner on the middle of an edge, a hole touching its
#' shell at a vertex, or a polygon clipped Sutherland-Hodgman style, whose
#' clip line is run several times with different breaks (a zero-width
#' "bridge"). After `split_at_vertices()`, [find_shared_edges()] and the
#' other verbs see these as ordinary shared vertices and edges. On the
#' vertex identity ladder this is the noded rung for vertices that already
#' exist: crossings of two segments, which need a new vertex, are not
#' found.
#'
#' The test is exact. A vertex splits a segment only when it is exactly
#' collinear with the segment's ends, by an exact orientation sign
#' (Shewchuk 1997, with an expansion fallback), and strictly between them.
#' That suits coordinates that are exactly representable, such as the
#' integers of a vector tile or a raster grid. A vertex that misses a
#' segment by rounding error does not split it; snap coordinates to a grid
#' first (for example with [merge_coincident()] and a tolerance, or with a
#' snap rounding tool) where that is wanted.
#'
#' Only x and y are used. Among vertices with equal x and y (which differ
#' in z) the segment is split once, at the first of them.
#'
#' Candidate vertices for each segment come from the vertices sorted on
#' the axis along which the segment's bounding box is narrower, so cost
#' grows with the number of vertices in that slab.
#'
#' @seealso [merge_coincident()] for exact and snapped vertex identity,
#'   [find_shared_edges()] to see the shared edges this exposes.
#' @export
#' @examples
#' # a corner of b lies on the middle of a's right edge
#' x <- wk::wkt(c(
#'   "POLYGON ((0 0, 2 0, 2 2, 0 2, 0 0))",
#'   "POLYGON ((2 0, 3 0, 3 1, 2 1, 2 0))"
#' ))
#' pool <- merge_coincident(establish_topology(x))
#' nrow(find_shared_edges(pool))
#' split <- split_at_vertices(pool)
#' find_shared_edges(split)
split_at_vertices <- function(x) {
  check_wkpool(x)
  x <- merge_coincident(x)
  pool <- pool_vertices(x)
  if (length(x) == 0L) return(x)
  i0 <- vx_match(vctrs::field(x, ".vx0"), pool$.vx)
  i1 <- vx_match(vctrs::field(x, ".vx1"), pool$.vx)
  res <- split_at_vertices_cpp(as.double(pool$x), as.double(pool$y), i0, i1)
  if (length(res$segment) == length(x)) return(x)
  out <- vctrs::vec_slice(x, res$segment)
  vctrs::field(out, ".vx0") <- pool$.vx[res$vx0]
  vctrs::field(out, ".vx1") <- pool$.vx[res$vx1]
  out
}
