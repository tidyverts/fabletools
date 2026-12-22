# Builds the animated hex sticker, hex/fabletools.html, from hex/src.R and
# hex/animation.js. Run from the package root; needs rsvg-convert and Lexend.

# The sticker's drawing code, without its last step of writing the logo
src <- parse("hex/src.R")
for (e in src[-length(src)]) eval(e, globalenv())

# ---- Moving parts --------------------------------------------------------------

group <- function(id, svg) sprintf('<g id="%s">%s</g>', id, paste(svg, collapse = ""))
arbors <- list()

# Sand and springs are redrawn each frame, so only their styling is kept
sand <- c(
  sprintf('<g clip-path="url(#tb)"><path id="top" fill="%s"/><path id="surf" fill="none" stroke="%s" stroke-width="3.5" stroke-linejoin="round" stroke-linecap="round"/></g>', pal$brass, pal$sand_line),
  sprintf('<path id="stream" fill="none" stroke="%s" stroke-width="3" stroke-linecap="round"/>', pal$brass),
  sprintf('<path id="grains" fill="none" stroke="%s" stroke-width="1.6" stroke-dasharray="3 9 2 6 4 11"/>', pal$brass_hi),
  sprintf('<g clip-path="url(#bb)"><path id="pile" fill="%s"/><path id="tails" fill="%s"/><path id="mid" fill="%s"/></g>', pal$brass, pal$brass_hi, pal$brass_mid)
)
part <- function(id, svg, arbor = NULL) {
  arbors[[id]] <<- arbor
  switch(id,
    sand = sand,
    spring = , hair = sub('<path d="[^"]*"', sprintf('<path id="%s"', id), svg[1]),
    group(id, svg)
  )
}
clockwork <- train()
glass_parts <- c(frame_behind(), glass(), frame_front())

# ---- Clock face ----------------------------------------------------------------

hand <- function(id, length, w, tail) {
  y <- fmt(300 + c(-length, 2.4 * w - length, 0, tail))
  x <- fmt(CX + w * c(.55, .8, .45)); xl <- fmt(CX - w * c(.55, .8, .45))
  right <- sprintf("M%s,%s L%s,%s L%s,%s L%s,%s", CX, y[1], x[1], y[2], x[2], y[3], x[3], y[4])
  group(id, c(
    sprintf('<path d="%s L%s,%s L%s,%s L%s,%s Z" fill="%s"/>', right, xl[3], y[4], xl[2], y[3], xl[1], y[2], pal$brass),
    sprintf('<path d="%s L%s,%s Z" fill="%s"/>', right, CX, y[4], pal$brass_mid)
  ))
}
hub <- function(c0, r, col) circle(c0, r, sprintf('fill="%s"', col))
hands <- c(hand("hour", 142, 11, 26), hand("minute", 232, 8, 40), hub(c(CX, CY), c(12, 8, 2.6), c(pal$brass_mid, pal$brass, pal$bg)))

# A pointer date: 31 days around the date wheel, with the hand on its arbor
date <- arbors$c2
arbors$date <- date
day <- function(k) deg(-90 + (k - 1) * 360 / 31)
label <- c(1, 11, 21)
day_marks <- vapply(1:31, function(k) {
  major <- k %in% label
  line(pol(date, if (major) 39 else 41.5, day(k)), pol(date, 46, day(k)), if (major) pal$brass else pal$ink, if (major) 2.6 else 1.5)
}, "")
at <- pol(date, 32, day(label))
day_labels <- sprintf('<text x="%.1f" y="%.1f" text-anchor="middle" font-family="Lexend" font-weight="600" font-size="10.5" fill="%s">%d</text>',
                      at[, 1], at[, 2] + 3.8, pal$ink, label)
date_hand <- c(
  sprintf('<path d="M%s,%s l2.2,17 l-1,17 h-2.4 l-1,-17 Z" fill="%s"/>', fmt(date[1]), fmt(date[2] - 25), pal$brass),
  hub(date, c(3.6, 1.2), c(pal$brass_mid, pal$bg))
)

# ---- Page ----------------------------------------------------------------------

# Outlines text, so the page needs no font
outline <- function(text) {
  f <- tempfile(fileext = ".svg")
  writeLines(sprintf('<svg xmlns="http://www.w3.org/2000/svg" width="%s" height="%s">%s</svg>', W, H, paste(text, collapse = "")), f)
  out <- grep("<path", system2("rsvg-convert", c("-f", "svg", f), stdout = TRUE), value = TRUE)
  d <- sub('.* d="([^"]*)".*', "\\1", out)
  n <- gregexpr("-?[0-9]+\\.[0-9]+", d)
  regmatches(d, n) <- lapply(regmatches(d, n), function(v) format(round(as.numeric(v), 2), trim = TRUE, drop0trailing = TRUE))
  sprintf('<path d="%s" fill="%s"/>', d, pal$ink)
}

animated <- paste(c(
  sprintf('<svg id="logo" xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %s %s" role="img" aria-label="fabletools hex sticker, animated">', W, H),
  sprintf('<defs><clipPath id="hex"><polygon points="%s"/></clipPath></defs><polygon points="%s" fill="%s"/>', hx, hx, pal$bg),
  '<g clip-path="url(#hex)">',
  group("works", clockwork),
  group("dial", c(day_marks, outline(day_labels), group("date", date_hand))),
  group("glass", c('<g transform="translate(260 260) scale(0.86) translate(-260 -245)">', glass_parts, "</g>")),
  outline(wordmark), group("hands", hands), "</g>", border(), "</svg>"
), collapse = "")
arbors_js <- sprintf("const ARBORS={%s};", paste(sprintf("%s:[%.3f,%.3f]", names(arbors), vapply(arbors, `[`, 0, 1), vapply(arbors, `[`, 0, 2)), collapse = ","))

writeLines(c(
  '<!DOCTYPE html>',
  '<html lang="en"><head><meta charset="utf-8"><title>fabletools</title>',
  '<meta name="viewport" content="width=device-width,initial-scale=1">',
  '<style>',
  'html,body{height:100%;margin:0}',
  'button{display:block;width:100%;height:100%;padding:0;border:0;background:none;cursor:pointer}',
  'button:focus-visible{outline:3px solid #c98f2e;outline-offset:-3px}',
  'svg{display:block;width:100%;height:100%}',
  '</style></head><body>',
  '<button aria-label="Replay the fabletools animation">', animated, '</button>',
  '<script>{', arbors_js, readLines("hex/animation.js"),
  '',
  '// Plays once on load, and again on click. Shows only the logo if reduced motion is preferred',
  'let start;',
  'function play(now){start??=now;const t=Math.min(T.end,(now-start)/1000);frame(t);if(t<T.end)requestAnimationFrame(play);else start=undefined}',
  "document.querySelector('button').onclick=()=>{if(start===undefined)requestAnimationFrame(play)};",
  "if(matchMedia('(prefers-reduced-motion:reduce)').matches)frame(T.end);else{frame(0);requestAnimationFrame(play)}",
  '}</script></body></html>'
), "hex/fabletools.html")
