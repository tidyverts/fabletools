# Draws the fabletools hex sticker. Run from the package root.
#
# An hourglass in a brass frame, over the connected train of a clock movement.
# The sand in the top bulb is a seasonal time series, and the pile in the
# bottom bulb is a forecast distribution, shaded by its 50% and 80% intervals.
# The border is a clock's minute track, with brass indices at the hours.

out_file <- "hex/fabletools.svg"

# ---- Canvas and palette ------------------------------------------------------

W <- 520; H <- 600
CX <- 260; CY <- 300; R <- 300     # the outer hexagon's centre and circumradius

pal <- list(
  bg = "#1c2a3d",                     # navy ground
  gear = "#24354c", gear2 = "#2b3f5a", # clockwork, and its lighter parts (pinions, stones)
  brass = "#e7ae47", brass_mid = "#c98f2e", brass_hi = "#f8d995", brass_dk = "#9c6d1f",
  sand_line = "#8a5f14", glass = "#2c405b", glass_edge = "#a9bfd4",
  ink = "#f2ead9"                     # border and wordmark
)

# ---- SVG helpers -------------------------------------------------------------

fmt <- function(v) sub("\\.0$", "", sprintf("%.1f", v))
deg <- function(a) a * pi / 180
pol <- function(c, r, t) cbind(c[1] + r * cos(t), c[2] + r * sin(t))
path <- function(p, close = TRUE) {
  paste0("M", paste0(fmt(p[, 1]), ",", fmt(p[, 2]), collapse = " L"), if (close) " Z" else "")
}
circle <- function(c, r, attrs) {
  sprintf('<circle cx="%s" cy="%s" r="%s" %s/>', fmt(c[1]), fmt(c[2]), fmt(r), attrs)
}
line <- function(p, q, col, width, extra = "") {
  sprintf('<path d="M%s,%s L%s,%s" stroke="%s" stroke-width="%s"%s/>',
          fmt(p[1]), fmt(p[2]), fmt(q[1]), fmt(q[2]), col, width, extra)
}
hexagon <- function(r) {
  a <- deg(seq(0, 300, by = 60))
  cbind(CX + r * sin(a), CY - r * cos(a))
}
# A hexagon inset d from the outer edge, measured square to the sides
inset <- function(d) hexagon(R - d / cos(deg(30)))

# ---- Hourglass: glass, sand and highlights -------------------------------------

# Drawn with the glass's centre at (260, 245): x 186-334, y 92-398, neck at y 246.
bez <- function(p, t) {
  m <- 1 - t
  cbind(m^3 * p[1, 1] + 3 * m^2 * t * p[2, 1] + 3 * m * t^2 * p[3, 1] + t^3 * p[4, 1],
        m^3 * p[1, 2] + 3 * m^2 * t * p[2, 2] + 3 * m * t^2 * p[3, 2] + t^3 * p[4, 2])
}

glass <- function() {
  top_wall <- rbind(c(186, 92), c(186, 170), c(252, 204), c(256, 246))
  bot_wall <- rbind(c(256, 246), c(252, 288), c(186, 320), c(186, 398))
  top_bulb <- "M186,92 C186,170 252,204 256,246 L264,246 C268,204 334,170 334,92 Z"
  bot_bulb <- "M256,246 C252,288 186,320 186,398 L334,398 C334,320 268,288 264,246 Z"

  # The sand's surface is the observed series: five seasons, with noise, on a
  # level that sinks to its lowest point in the middle, as sand drains from the
  # centre. It spans the glass where the sand meets the wall.
  noise <- c(0.3, -0.5, 0.8, -0.2, 0.1, -0.7, 0.6, 0.2, -0.4, 0.5, -0.1, 0.4, -0.6, 0.3, 0.0, -0.3)
  y_wall <- 147
  t <- (0:2000) / 2000
  x_w <- bez(top_wall, t[which.min(abs(bez(top_wall, t)[, 2] - y_wall))])[1]
  i <- 0:40; u <- i / 40
  level <- 30 * (1 - (2 * u - 1)^2)
  season <- -6 * cos(2 * pi * 5 * u) + 2 * noise[(i + 4) %% 16 + 1] * (i > 0 & i < 40)
  surf <- cbind(x_w + (2 * CX - 2 * x_w) * u, y_wall - 6 + level - season)
  top_sand <- rbind(c(181, y_wall), surf, c(339, y_wall), c(334, 250), c(186, 250))

  # The pile is the forecast distribution
  base <- 398; ht <- 68; sd <- 26
  xs <- 180 + (0:320) * .5
  pile <- function(lo, hi) {
    x <- xs[xs >= lo & xs <= hi]
    path(rbind(c(lo, base), cbind(x, base - ht * exp(-.5 * ((x - CX) / sd)^2)), c(hi, base)))
  }
  q80 <- CX + c(-1, 1) * qnorm(.9) * sd
  q50 <- CX + c(-1, 1) * qnorm(.75) * sd

  # A highlight following the inside of the glass wall
  tint <- function(p, t0, t1, by = 11) {
    t <- t0 + (t1 - t0) * (0:20) / 20
    d <- bez(p, t + .005) - bez(p, t - .005)
    n <- cbind(d[, 2], -d[, 1]) / sqrt(rowSums(d^2))
    n <- n * sign(n[, 1])
    path(bez(p, t) + by * n, close = FALSE)
  }
  highlight <- '" fill="none" stroke="#ffffff" stroke-width="5" stroke-linecap="round" opacity=".35"/>'

  c(
    sprintf('<clipPath id="tb"><path d="%s"/></clipPath><clipPath id="bb"><path d="%s"/></clipPath>', top_bulb, bot_bulb),
    sprintf('<path d="%s" fill="%s"/><path d="%s" fill="%s"/>', top_bulb, pal$glass, bot_bulb, pal$glass),
    sprintf('<g clip-path="url(#tb)"><path d="%s" fill="%s"/>', path(top_sand), pal$brass),
    sprintf('<path d="%s" fill="none" stroke="%s" stroke-width="3.5" stroke-linejoin="round" stroke-linecap="round"/></g>',
            path(surf, close = FALSE), pal$sand_line),
    sprintf('<path d="M%s,244 L%s,%s" fill="none" stroke="%s" stroke-width="3" stroke-linecap="round"/>',
            CX, CX, fmt(base - ht + 2), pal$brass),
    sprintf('<g clip-path="url(#bb)"><path d="%s" fill="%s"/><path d="%s" fill="%s"/><path d="%s" fill="%s"/></g>',
            pile(180, 340), pal$brass_hi, pile(q80[1], q80[2]), pal$brass, pile(q50[1], q50[2]), pal$brass_mid),
    sprintf('<path d="%s" fill="none" stroke="%s" stroke-width="2.5" opacity=".75"/>', c(top_bulb, bot_bulb), pal$glass_edge),
    paste0('<path d="', tint(top_wall, .06, .62), highlight),
    paste0('<path d="', tint(bot_wall, .38, .72), highlight)
  )
}

# ---- Hourglass: frame ---------------------------------------------------------

# Viewed slightly from above: brass caps are cylinders whose top face is an
# ellipse, and the glass stands on the bottom cap.
cap <- function(y, h, rx, ry) {
  c(
    sprintf('<path d="M%s,%s L%s,%s A%s,%s 0 0 0 %s,%s L%s,%s Z" fill="%s"/>',
            CX - rx, y, CX - rx, y + h, rx, ry, CX + rx, y + h, CX + rx, y, pal$brass_mid),
    sprintf('<path d="M%s,%s L%s,%s" stroke="%s" stroke-width="4" opacity=".7"/>',
            CX - rx + 6, y + 2, CX - rx + 6, fmt(y + h + ry * .5), pal$brass),
    sprintf('<ellipse cx="%s" cy="%s" rx="%s" ry="%s" fill="%s"/>', CX, y, rx, ry, pal$brass),
    sprintf('<ellipse cx="%s" cy="%s" rx="%s" ry="%s" fill="%s" opacity=".3"/>',
            CX - 12, y - 1, fmt(rx * .7), fmt(ry * .45), pal$brass_hi)
  )
}
# A round brass rod, with cylindrical shading
rod <- function(x, y0, y1, w) {
  r <- function(x, w, col, extra = "") {
    sprintf('<rect x="%s" y="%s" width="%s" height="%s" fill="%s"%s/>', fmt(x), y0, fmt(w), y1 - y0, col, extra)
  }
  c(r(x - w / 2, w, pal$brass_mid), r(x - w / 2 + w * .15, w * .35, pal$brass),
    r(x - w / 2 + w * .22, max(1.2, w * .1), pal$brass_hi, ' opacity=".7"'))
}
frame_behind <- function() {
  c(cap(400, 16, 108, 9),
    sprintf('<ellipse cx="%s" cy="399" rx="80" ry="5.5" fill="%s"/>', CX, pal$brass_dk),   # the glass's seat
    # back rods, off-centre so they show either side of the neck
    sprintf('<rect x="%s" y="78" width="6" height="318" fill="%s"/>', c(203, 311), pal$brass_dk))
}
frame_front <- function() c(rod(162, 88, 402, 11), rod(358, 88, 402, 11), cap(70, 16, 108, 9))

# ---- Clockwork: meshing gears ---------------------------------------------------

MOD <- 3   # module: pitch radius = MOD * teeth / 2, shared by every gear so they mesh

gear <- function(c, n, col = pal$gear, rot = 0) list(c = c, n = n, R = MOD * n / 2, rot = rot, col = col)
# Centre for a gear of pitch radius r meshing with d at angle ang (SVG degrees)
place <- function(d, r, ang) d$c + (d$R + r) * c(cos(deg(ang)), sin(deg(ang)))
# Phase g's teeth into d's gaps at their contact point
mesh <- function(d, g) {
  th <- atan2(g$c[2] - d$c[2], g$c[1] - d$c[1])
  sd <- 2 * pi / d$n; sg <- 2 * pi / g$n
  dl <- ((d$rot - th + sd / 2) %% sd) - sd / 2
  g$rot <- th + pi - dl * d$R / g$R + sg / 2
  g
}
# The point at distance ra from a and rb from b, on the left of the line a -> b
bridge <- function(a, ra, b, rb) {
  v <- b - a; d <- sqrt(sum(v^2)); u <- v / d
  x <- (ra^2 - rb^2 + d^2) / (2 * d)
  h <- sqrt(max(0, ra^2 - x^2))
  a + u * x + c(u[2], -u[1]) * h
}

draw <- function(g, spokes = NULL) {
  c0 <- g$c; s <- 2 * pi / g$n
  ro <- g$R + MOD; ri <- g$R - 1.25 * MOD
  t <- g$rot + rep((0:(g$n - 1)) * s, each = 5) + rep(c(-.5, -.3, -.17, .17, .3) * s, g$n)
  r <- rep(c(ri, ri, ro, ro, ri), g$n)
  d <- path(pol(c0, r, t))
  big <- g$R > 22
  if (big) {   # open rim: spokes, hub, and true holes between them
    hr <- g$R - MOD * 1.25 - max(5, g$R * .12)
    d <- sprintf("%s M%s,%s A%s,%s 0 1 0 %s,%s A%s,%s 0 1 0 %s,%s Z", d, fmt(c0[1] + hr), fmt(c0[2]),
                 fmt(hr), fmt(hr), fmt(c0[1] - hr), fmt(c0[2]), fmt(hr), fmt(hr), fmt(c0[1] + hr), fmt(c0[2]))
  }
  out <- sprintf('<path d="%s" fill="%s" fill-rule="evenodd" stroke="%s" stroke-width="1.5"/>', d, g$col, pal$bg)
  if (big) {
    n <- if (is.null(spokes)) if (g$R < 50) 4 else 5 else spokes
    k <- seq_len(n) - 1
    ends <- pol(c0, hr + 1, g$rot + .2 + k * 2 * pi / n)
    out <- c(out,
             vapply(k + 1, function(j) line(c0, ends[j, ], g$col, fmt(max(4, g$R * .09))), ""),
             circle(c0, max(6, g$R * .16), sprintf('fill="%s"', g$col)))
  }
  c(out, circle(c0, max(2.2, min(5, g$R * .06)), sprintf('fill="%s"', pal$bg)))
}

# ---- Clockwork: lever escapement ------------------------------------------------

# Drawn in its own coordinates (escape wheel centre at 290,220; line of centres
# horizontal, to the right), then rotated and scaled onto the escape arbor.
ESC <- c(290, 220)
dp <- function(r, a) pol(ESC, r, deg(a))
vec <- function(a, k = 1) k * c(cos(deg(a)), sin(deg(a)))

escape_wheel <- function(col) {
  # One club tooth, as (radius, degrees past the tooth's base); 15 teeth, 24 degrees apart
  r <- c(156, 168, 180, 192, 199, 206, 197, 192, 182, 170, 156)
  a <- c(-1, 2, 4.5, 7, 8, 14.5, 14, 11.5, 8.5, 7, 9)
  teeth <- dp(rep(r, 15), -48 + rep(24 * 0:14, each = 11) + rep(a, 15))
  c(
    sprintf('<path d="%s M436,220 A146,146 0 1 0 144,220 A146,146 0 1 0 436,220 Z" fill="%s" fill-rule="evenodd" stroke="%s" stroke-width="4" stroke-linejoin="round"/>',
            path(teeth), col, col),
    circle(ESC, 153, sprintf('fill="none" stroke="%s" stroke-width="14"', col)),
    sprintf('<path d="M290,72 L290,368 M142,220 L438,220" stroke="%s" stroke-width="16"/>', col),
    circle(ESC, 34, sprintf('fill="%s"', col))
  )
}

# Pallet stones: each stone's long axis is close to the wheel radius where it
# works, its locking corner at (r, th), tilted off the radius by `tilt`.
STONE_L <- 80; STONE_W <- 21; STONE_H <- 7; SET_IN <- 34
stone <- function(r, th, tilt) {
  A <- dp(r, th)[1, ]
  u <- vec(th + tilt); w <- vec(th + tilt + 90)
  list(q = rbind(A, A + STONE_W * w + STONE_H * u, A + STONE_W * w + STONE_L * u, A + STONE_L * u),
       A = A, u = u, w = w)
}
# The rounded end of a pallet arm
arm_tip <- function(s, side) {
  c0 <- s$A + s$u * (STONE_L - 4) + s$w * (STONE_W / 2 + side * 14)
  a0 <- atan2(-side * s$w[2], -side * s$w[1])
  pol(c0, STONE_W / 2 + 18, a0 + side * pi * (0:16) / 16)
}

pallet_and_fork <- function() {
  en <- stone(196, -33.6, 12)   # entry: locked
  ex <- stone(211, 28, -6)      # exit: lifted clear of the tips
  slot <- pol(c(816, 220), 13, deg(seq(-90, -270, by = -15)))
  fork <- rbind(c(790, 204), c(798, 196), c(846, 196), c(852, 202), c(852, 207), slot,
                c(852, 233), c(852, 238), c(846, 244), c(798, 244), c(790, 236))
  body <- rbind(
    en$A + SET_IN * en$u, arm_tip(en, 1),
    c(548, 150), c(550, 172), c(562, 190), fork, c(580, 247), c(562, 252), c(550, 270), c(548, 292),
    arm_tip(ex, -1)[17:1, ],
    ex$q[2, ] + (SET_IN - STONE_H) * ex$u, ex$A + SET_IN * ex$u,
    dp(218, 22 - 46 * (0:24) / 24),   # the crescent's inner edge, clear of the tips
    en$q[2, ] + (SET_IN - STONE_H) * en$u
  )
  roller <- c(962, 220)
  c(
    sprintf('<path d="%s" fill="%s" stroke="%s" stroke-width="5" stroke-linejoin="round"/>', path(body), pal$gear, pal$bg),
    sprintf('<path d="%s" fill="%s" stroke="%s" stroke-width="4" stroke-linejoin="round"/>',
            c(path(en$q), path(ex$q)), pal$gear2, pal$bg),
    circle(c(530, 220), 15, sprintf('fill="%s" stroke="%s" stroke-width="4"', pal$gear, pal$bg)),
    circle(c(530, 220), 5, sprintf('fill="%s"', pal$bg)),
    circle(c(742, 184), 10, sprintf('fill="%s"', pal$gear2)),   # banking pins
    circle(c(742, 256), 10, sprintf('fill="%s"', pal$gear2)),
    sprintf('<path d="M940,212 L826,212 A8,8 0 0 0 826,228 L940,228 Z" fill="%s"/>', pal$gear2),   # jewel pin, in the fork slot
    circle(roller, 100, sprintf('fill="%s" stroke="%s" stroke-width="5"', pal$gear, pal$bg)),
    circle(roller, 16, sprintf('fill="%s"', pal$bg))
  )
}

# ---- Clockwork: going barrel ------------------------------------------------------

# The mainspring run down: coils packed against the wall, a free coil to the arbor hook
barrel <- function(br) {
  bc <- br$c
  wall <- br$R - 1.25 * MOD - max(5, br$R * .12)
  r_out <- wall - 2; coils <- 5; r_in <- r_out - coils * 3.1
  i <- 0:(coils * 50)
  coil <- pol(bc, r_out + (r_in - r_out) * i / (coils * 50), .4 + coils * 2 * pi * i / (coils * 50))
  end <- .4 + coils * 2 * pi
  j <- (0:40) / 40
  lead <- pol(bc, r_in + (12 - r_in) * j^.8, end + j * 1.6 * pi)
  hk <- end + 1.6 * pi
  stroke <- function(p, w) {
    sprintf('<path d="%s" fill="none" stroke="%s" stroke-width="%s" stroke-linecap="round"/>', path(p, FALSE), pal$gear2, w)
  }
  c(
    draw(br, spokes = 0),
    circle(bc, wall + .5, sprintf('fill="none" stroke="%s" stroke-width="1.5"', pal$gear2)),
    stroke(coil, 2.2), stroke(lead, 2.6),
    circle(bc, 11, sprintf('fill="%s" stroke="%s" stroke-width="1.2"', pal$gear, pal$bg)),
    sprintf('<path d="%s" fill="%s"/>', path(pol(bc, c(11, 14, 11), hk + c(-.25, 0, .2))), pal$gear),   # arbor hook
    sprintf('<rect x="%s" y="%s" width="8" height="8" fill="%s" transform="rotate(20 %s %s)"/>',
            fmt(bc[1] - 4), fmt(bc[2] - 4), pal$bg, fmt(bc[1]), fmt(bc[2])),   # winding square
    line(pol(bc, r_out, .4), pol(bc, wall, .4 - .18), pal$gear2, 3, ' stroke-linecap="round"')   # outer hook
  )
}

# ---- Clockwork: the train ------------------------------------------------------------

# As in an eight-day clock: barrel -> intermediate pinion, intermediate wheel ->
# centre pinion, centre wheel -> third -> fourth -> escape. The centre arbor is
# behind the hourglass's neck.
train <- function() {
  cw <- gear(c(CX, 268), 100)                       # centre wheel
  # Angles from the centre arbor that keep the third wheel and motion work where
  # they sat when the arbor was at (260, 292), with a 94-tooth centre wheel
  toward <- function(r, ang) {
    p <- pol(c(CX, 292), MOD * 94 / 2 + r, deg(ang))
    atan2(p[2] - cw$c[2], p[1] - CX) * 180 / pi
  }
  p3 <- mesh(cw, gear(place(cw, 12, toward(12, 18)), 8, pal$gear2))   # third pinion ...
  w3 <- gear(p3$c, 36, rot = .1)                                       # ... and wheel
  p4 <- mesh(w3, gear(place(w3, 12, -55), 8, pal$gear2))
  w4 <- gear(p4$c, 28, rot = .3)                                       # fourth wheel
  pe <- mesh(w4, gear(place(w4, 10.5, -85), 7, pal$gear2))             # escape pinion
  cp <- gear(cw$c, 18, pal$gear2)                                      # centre pinion
  bc <- pol(c(CX, 292), 180, deg(150))[1, ]                            # the barrel, lower left
  iw <- mesh(cp, gear(bridge(cw$c, cp$R + MOD * 66 / 2, bc, 12 + 51), 66))   # intermediate wheel ...
  ip <- gear(iw$c, 8, pal$gear2)                                       # ... and pinion
  br <- mesh(ip, gear(bc, 34))                                         # going barrel
  m1 <- mesh(cw, gear(place(cw, 36, toward(36, 210)), 24))             # motion work, upper left
  m2 <- mesh(m1, gear(place(m1, 21, 305), 14, pal$gear2))

  esc <- sprintf('<g transform="translate(%s %s) rotate(-120) scale(0.2) translate(-290 -220)">%%s</g>',
                 fmt(pe$c[1]), fmt(pe$c[2]))
  # Back to front: the escape wheel behind the fourth wheel, each wheel's teeth
  # over the pinion it drives, and the pinions, pallet and fork on top
  c(
    sprintf(esc, paste(escape_wheel(pal$gear), collapse = "")),
    draw(w4), draw(w3), draw(cw, spokes = 6),
    sprintf(esc, paste(pallet_and_fork(), collapse = "")),
    draw(cp), draw(iw), draw(ip), barrel(br), draw(m1), draw(m2),
    draw(p3), draw(p4), draw(pe)
  )
}

# ---- Border: a minute track with brass hour indices --------------------------------

BAND <- 23.9 * cos(deg(30))   # the band's width, square to the sides

border <- function() {
  out <- sprintf('<path d="%s %s" fill="%s" fill-rule="evenodd"/>', path(hexagon(R)), path(inset(BAND)), pal$ink)
  P <- inset(BAND)
  # 60 marks, 10 a side, clockwise from the top corner (12 o'clock). A mark at
  # depth d from the outer edge is measured square to the side, or along the
  # bisector at a corner.
  for (side in 1:6) {
    a <- P[side, ]; b <- P[side %% 6 + 1, ]
    tn <- (b - a) / sqrt(sum((b - a)^2))
    for (i in 0:9) {
      p <- a + (b - a) * i / 10
      if (i == 0) {
        u <- (p - c(CX, CY)) / sqrt(sum((p - c(CX, CY))^2)); sc <- 1 / cos(deg(30)); tan <- c(-u[2], u[1])
      } else {
        u <- c(tn[2], -tn[1]); sc <- 1; tan <- tn
      }
      at <- function(d) p + u * (BAND - d) * sc
      if (i %% 5 == 0) {   # an hour: a brass wedge pointing inward
        base <- at(3)
        out <- c(out, sprintf('<path d="%s" fill="%s"/>',
                              path(rbind(base - tan * 5.5, base + tan * 5.5, at(BAND + .5))), pal$brass_mid))
      } else {
        out <- c(out, line(at(BAND + .5), at(BAND - 6), pal$bg, 2))
      }
    }
  }
  out
}

# ---- Sticker ------------------------------------------------------------------------

wordmark <- sprintf(paste0(
  '<text x="%s" y="476" text-anchor="middle" font-family="Lexend, \'Helvetica Neue\', Arial, sans-serif" ',
  'font-weight="600" font-size="57" textLength="282" lengthAdjust="spacingAndGlyphs" fill="%s">fabletools</text>'),
  CX, pal$ink)

# The glass is centred on the centre arbor (y 268), and the whole graphic is
# then raised 8 so it sits nearer the sticker's centre, leaving room below for
# the wordmark.
hourglass <- c(frame_behind(), glass(), frame_front())
body <- c(
  '<g transform="translate(0 -8)">', train(),
  '<g transform="translate(260 268) scale(0.86) translate(-260 -245)">', hourglass, '</g></g>',
  wordmark
)
hx <- paste0(fmt(inset(BAND)[, 1]), ",", fmt(inset(BAND)[, 2]), collapse = " ")
svg <- paste0(
  sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %s %s" role="img" aria-label="fabletools hex sticker">', W, H),
  sprintf('<defs><clipPath id="hex"><polygon points="%s"/></clipPath></defs>', hx),
  sprintf('<polygon points="%s" fill="%s"/>', hx, pal$bg),
  sprintf('<g clip-path="url(#hex)">%s</g>', paste(body, collapse = "")),
  paste(border(), collapse = ""),
  "</svg>"
)
writeLines(svg, out_file)
