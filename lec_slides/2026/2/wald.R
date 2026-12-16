#### wald.R -- helpers that draw the Wald-estimator (LATE) diagram as inline SVG.
#### CLAUDE spl: 2026-12-01 replaces hand-typed <line x1=..> coordinates and
####   hand-tuned label positions (left:80.8%; top:13.6%) with named points.
####
#### Canvas: svg units, viewBox "0 0 W H", y grows DOWNWARD.
#### Four quadrants share the origin O:
####   upper right  (D, y)   lower right  (D, A)
####   upper left   (A, y)   lower left   45-degree line turning A by 90 degrees

W <- 120                    # canvas width  (svg units)
H <- 110                    # canvas height (svg units)
O <- c(x = 60, y = 60)      # origin of all four quadrants
u <- 35                     # svg length of "1" on every axis

pt <- function(x, y) c(x = unname(x), y = unname(y))
nudge <- function(p, dx = 0, dy = 0) pt(p[["x"]] + dx, p[["y"]] + dy)
mid <- function(p, q) pt((p[["x"]] + q[["x"]]) / 2, (p[["y"]] + q[["y"]]) / 2)

## model units -> svg point, one function per quadrant
in_Dy  <- function(d, y) pt(O[["x"]] + d * u, O[["y"]] - y * u)   # upper right
in_DA  <- function(d, a) pt(O[["x"]] + d * u, O[["y"]] + a * u)   # lower right
in_Ay  <- function(a, y) pt(O[["x"]] - a * u, O[["y"]] - y * u)   # upper left
in_A45 <- function(a)    pt(O[["x"]] - a * u, O[["y"]] + a * u)   # lower left

## ---- svg shapes -----------------------------------------------------------
## extra attributes: stroke_width = 0.6  ->  ' stroke-width="0.6"'
svg_attrs <- function(...) {
  a <- list(...)
  if (length(a) == 0) return("")
  keys <- gsub("_", "-", names(a))
  paste0(" ", keys, '="', unlist(a), '"', collapse = "")
}

seg <- function(p, q, ...)
  sprintf('<line x1="%g" y1="%g" x2="%g" y2="%g"%s/>',
          p[["x"]], p[["y"]], q[["x"]], q[["y"]], svg_attrs(...))

arrow <- function(p, q, head = "wald-ah", ...)
  seg(p, q, marker_end = sprintf("url(#%s)", head), ...)

## double-headed arrow between p and q, drawn from their midpoint
span_arrow <- function(p, q, ...) {
  m <- mid(p, q)
  c(arrow(m, p, ...), arrow(m, q, ...))
}

dot <- function(p)
  sprintf('<circle cx="%g" cy="%g" r="1" fill="#222" stroke="none"/>',
          p[["x"]], p[["y"]])

triangle <- function(p, q, r, ...)
  sprintf('<polygon points="%g,%g %g,%g %g,%g"%s/>',
          p[["x"]], p[["y"]], q[["x"]], q[["y"]], r[["x"]], r[["y"]], svg_attrs(...))

## arc of radius r marking the angle at vertex V between the horizontal and the
## line V -> Q (works for Q to the right or to the left of V)
angle_arc <- function(V, Q, r, ...) {
  dx <- Q[["x"]] - V[["x"]]
  dy <- Q[["y"]] - V[["y"]]
  len <- sqrt(dx^2 + dy^2)
  side <- sign(dx)
  start <- nudge(V, side * r, 0)
  end <- nudge(V, r * dx / len, r * dy / len)
  sweep <- if (side > 0) 0 else 1
  sprintf('<path d="M %g %g A %g %g 0 0 %d %g %g" fill="none"%s/>',
          start[["x"]], start[["y"]], r, r, sweep, end[["x"]], end[["y"]],
          svg_attrs(...))
}

## ---- click steps ------------------------------------------------------------
## line looks shared by a whole step
look <- c(
  axis   = 'stroke="#222" stroke-width="0.3" fill="none"',
  dash   = 'stroke="#222" stroke-width="0.25" stroke-dasharray="1 1" fill="none"',
  thin   = 'stroke="#222" stroke-width="0.25"',
  orange = 'stroke="orange" stroke-width="0.8"',
  none   = '')

## shapes shown from click k on (k = 0: visible on entry)
step <- function(k, style, ...) {
  cls <- if (k == 0) "" else sprintf(' class="fragment" data-fragment-index="%d"', k)
  paste0("<g", cls, " ", look[[style]], ">\n  ",
         paste(c(...), collapse = "\n  "), "\n</g>")
}

## MathJax label placed at svg point p (+ nudge), shown from click k on
lab <- function(tex, p, dx = 0, dy = 0, k = 0, tiny = FALSE, color = NULL) {
  q <- nudge(p, dx, dy)
  cls <- c(".lab", if (tiny) ".tiny",
           if (k > 0) c(".fragment", sprintf("fragment-index=%d", k)))
  css <- sprintf("left:%.1f%%; top:%.1f%%;", 100 * q[["x"]] / W, 100 * q[["y"]] / H)
  if (!is.null(color)) css <- paste0(css, " color:", color, ";")
  sprintf('[%s]{%s style="%s"}', tex, paste(cls, collapse = " "), css)
}

## write the figure: svg block, then the labels (one markdown paragraph)
draw_wald <- function(shapes, labels) {
  markers <- c(
    '<defs>',
    '  <marker id="wald-ah" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="5" markerHeight="5" orient="auto-start-reverse">',
    '    <path d="M0,0 L10,5 L0,10 z" fill="#222"/></marker>',
    '  <marker id="wald-aho" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="4" markerHeight="4" orient="auto-start-reverse">',
    '    <path d="M0,0 L10,5 L0,10 z" fill="orange"/></marker>',
    '</defs>')
  cat("```{=html}",
      sprintf('<svg viewBox="0 0 %g %g" xmlns="http://www.w3.org/2000/svg">', W, H),
      markers, shapes, "</svg>", "```", "", labels, "", sep = "\n")
}

## two horizontal bars: base of the ITT triangle (1) vs LATE triangle (alpha - beta)
draw_bases <- function(base_late) {
  len <- 100
  cat("```{=html}",
      '<svg viewBox="0 0 120 16" style="width:70%; display:block; margin-left:1.5em;">',
      sprintf('  <line x1="2" y1="4" x2="%g" y2="4" stroke="#3b7dd8" stroke-width="3"/>', 2 + len),
      sprintf('  <text x="%g" y="6" font-size="6" fill="#3b7dd8">1</text>', 4 + len),
      sprintf('  <line x1="2" y1="12" x2="%g" y2="12" stroke="orange" stroke-width="3"/>', 2 + len * base_late),
      sprintf('  <text x="%g" y="14" font-size="6" fill="#d98200">&#945; &#8722; &#946;</text>', 5 + len * base_late),
      "</svg>", "```", sep = "\n")
}
