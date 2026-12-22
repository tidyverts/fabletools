# Draws the fabletools hex sticker. Run from the package root.
#
# An hourglass in a brass frame, over the connected train of a clock movement,
# from the mainspring at the lower left to the balance at the upper right.
# The sand in the top bulb is a seasonal time series, and the pile in the
# bottom bulb is a forecast distribution, shaded by its 50% and 80% intervals.
# The border is a clock's minute track, with brass indices at the hours.

out_file <- "hex/fabletools.svg"

# ---- Canvas and palette ------------------------------------------------------

W <- 520; H <- 600
CX <- 260; CY <- 300; R <- 300     # the outer hexagon's centre and circumradius

pal <- list(
  bg = "#1c2a3d",                     # navy ground
  gear = "#24354c", pinion = "#2f4563", coil = "#38506f", calendar = "#2a3d57", # clockwork
  escape = "#2b3f5a", stone = "#3d587a", balance = "#34496a", hairspring = "#4a6588",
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
# Marks a moving part and its arbor. hex/animation.R replaces this to animate them.
part <- function(id, svg, arbor = NULL) svg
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
    part("sand", c(
      sprintf('<g clip-path="url(#tb)"><path d="%s" fill="%s"/>', path(top_sand), pal$brass),
      sprintf('<path d="%s" fill="none" stroke="%s" stroke-width="3.5" stroke-linejoin="round" stroke-linecap="round"/></g>',
              path(surf, close = FALSE), pal$sand_line),
      sprintf('<path d="M%s,244 L%s,%s" fill="none" stroke="%s" stroke-width="3" stroke-linecap="round"/>',
              CX, CX, fmt(base - ht + 2), pal$brass),
      sprintf('<g clip-path="url(#bb)"><path d="%s" fill="%s"/><path d="%s" fill="%s"/><path d="%s" fill="%s"/></g>',
              pile(180, 340), pal$brass_hi, pile(q80[1], q80[2]), pal$brass, pile(q50[1], q50[2]), pal$brass_mid)
    )),
    sprintf('<path d="%s" fill="none" stroke="%s" stroke-width="2.5" opacity=".75"/>', c(top_bulb, bot_bulb), pal$glass_edge),
    paste0('<path d="', tint(top_wall, .06, .62), highlight),
    paste0('<path d="', tint(bot_wall, .38, .72), highlight)
  )
}

# ---- Hourglass: frame ---------------------------------------------------------

# Viewed slightly from above: brass caps are cylinders whose top face is an
# ellipse, and the glass stands on the bottom cap.
cap <- function(y, h, rx, ry) {
  x <- c(4, 8); y_edge <- y + h + ry * sqrt(1 - ((rx - x) / rx)^2)   # the highlight, ending on the curved lower edge
  c(
    sprintf('<path d="M%s,%s L%s,%s A%s,%s 0 0 0 %s,%s L%s,%s Z" fill="%s"/>',
            CX - rx, y, CX - rx, y + h, rx, ry, CX + rx, y + h, CX + rx, y, pal$brass_mid),
    sprintf('<path d="M%s,%s L%s,%s A%s,%s 0 0 0 %s,%s L%s,%s Z" fill="%s" opacity=".7"/>',
            CX - rx + x[1], y + 2, CX - rx + x[1], fmt(y_edge[1]), rx, ry,
            CX - rx + x[2], fmt(y_edge[2]), CX - rx + x[2], y + 2, pal$brass),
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

# Pitch radius = module * teeth / 2; gears that mesh share a module m
gear <- function(c, n, m, col = pal$gear, rot = .1) list(c = c, n = n, m = m, R = m * n / 2, rot = rot, col = col)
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
  ro <- g$R + g$m; ri <- g$R - 1.25 * g$m
  t <- g$rot + rep((0:(g$n - 1)) * s, each = 5) + rep(c(-.5, -.3, -.17, .17, .3) * s, g$n)
  r <- rep(c(ri, ri, ro, ro, ri), g$n)
  d <- path(pol(c0, r, t))
  big <- g$R > 22
  if (big) {   # open rim: spokes, hub, and true holes between them
    hr <- g$R - g$m * 1.25 - max(5, g$R * .12)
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
# horizontal, to the right), then rotated and scaled onto the escape and balance arbors.
ESC <- c(290, 220)
ROLLER <- c(884, 220)   # the balance arbor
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
  fork <- rbind(c(790, 204), c(798, 196), c(830, 196), c(836, 202), c(836, 207), slot,
                c(836, 233), c(836, 238), c(830, 244), c(798, 244), c(790, 236))
  body <- rbind(
    en$A + SET_IN * en$u, arm_tip(en, 1),
    c(548, 150), c(550, 172), c(562, 190), fork, c(580, 247), c(562, 252), c(550, 270), c(548, 292),
    arm_tip(ex, -1)[17:1, ],
    ex$q[2, ] + (SET_IN - STONE_H) * ex$u, ex$A + SET_IN * ex$u,
    dp(218, 22 - 46 * (0:24) / 24),   # the crescent's inner edge, clear of the tips
    en$q[2, ] + (SET_IN - STONE_H) * en$u
  )
  c(
    part("roller", circle(ROLLER, 88, sprintf('fill="%s" stroke="%s" stroke-width="5"', pal$balance, pal$bg)), ROLLER),
    part("fork", c(
      sprintf('<path d="%s" fill="%s" stroke="%s" stroke-width="5" stroke-linejoin="round"/>', path(body), pal$escape, pal$bg),
      sprintf('<path d="%s" fill="%s" stroke="%s" stroke-width="4" stroke-linejoin="round"/>',
              c(path(en$q), path(ex$q)), pal$stone, pal$bg),
      circle(c(530, 220), 15, sprintf('fill="%s" stroke="%s" stroke-width="4"', pal$escape, pal$bg)),
      circle(c(530, 220), 5, sprintf('fill="%s"', pal$bg))
    ), c(530, 220)),
    circle(c(742, 176), 10, sprintf('fill="%s"', pal$stone)),   # banking pins
    circle(c(742, 264), 10, sprintf('fill="%s"', pal$stone)),
    part("pin", circle(c(836, 220), 9, sprintf('fill="%s"', pal$hairspring)), ROLLER)   # impulse pin, in the fork slot
  )
}

# ---- Clockwork: mainspring and balance --------------------------------------------

# A spiral about c0 from radius r0 at angle a0 to radius r1, clockwise as drawn
spiral <- function(c0, r0, r1, a0, turns, col, width) {
  t <- seq(0, 1, length.out = ceiling(turns * 40))
  sprintf('<path d="%s" fill="none" stroke="%s" stroke-width="%s" stroke-linecap="round" stroke-linejoin="round"/>',
          path(pol(c0, r0 + (r1 - r0) * t, a0 + turns * 2 * pi * t), FALSE), col, width)
}

# The going barrel, with its mainspring run down: coils packed against the wall,
# and a free length in to the arbor
barrel <- function(br) {
  wall <- br$R - 1.25 * br$m - 5; r_out <- wall - 3; r_in <- r_out - 4 * 4.4
  c(
    part("br", draw(br, spokes = 0), br$c),
    circle(br$c, wall, sprintf('fill="%s" stroke="%s" stroke-width="1.5"', pal$bg, pal$coil)),
    part("spring", c(
      spiral(br$c, r_out, r_in, .4, 4, pal$coil, 2.3),
      spiral(br$c, r_in, 11, .4, 1.5, pal$coil, 2.3)
    )),
    circle(br$c, 11, sprintf('fill="%s"', pal$coil)),
    sprintf('<rect x="%s" y="%s" width="8" height="8" fill="%s" transform="rotate(20 %s %s)"/>',
            fmt(br$c[1] - 4), fmt(br$c[2] - 4), pal$bg, fmt(br$c[1]), fmt(br$c[2]))   # winding square
  )
}

# The balance: a rim with 12 timing screws and three arms
balance_wheel <- function(c0, R) {
  arms <- deg(20 + c(0, 120, 240)); screws <- deg(20 + 30 * (1:12 - .5))
  c(
    vapply(screws, function(a) line(pol(c0, R, a), pol(c0, R + 6.3, a), pal$hairspring, 4.5), ""),
    circle(c0, R, sprintf('fill="none" stroke="%s" stroke-width="6"', pal$balance)),
    vapply(arms, function(a) line(c0, pol(c0, R - 1, a), pal$balance, 4.8), "")
  )
}
# Its spring, from the collet on the arbor out to a fixed stud
hairspring <- function(c0) {
  c(
    part("hair", spiral(c0, 6, 30, deg(80), 4.25, pal$hairspring, 1.7)),
    line(pol(c0, 30, deg(170)), pol(c0, 36.6, deg(170)), pal$hairspring, 3.4, ' stroke-linecap="round"'),
    circle(c0, 6, sprintf('fill="%s"', pal$hairspring)),
    circle(c0, 2.1, sprintf('fill="%s"', pal$bg))
  )
}

# ---- Clockwork: calendar ----------------------------------------------------------

# A finger on the drive wheel d pushes the 31-tooth date wheel, centred at c0,
# on by a tooth a day. A sprung jumper rests between two teeth to hold it. The
# finger is drawn phi degrees past the line of centres, having just moved a tooth.
calendar <- function(d, c0, phi) {
  v <- c0 - d$c; gap <- sqrt(sum(v^2)); ang <- atan2(v[2], v[1]) * 180 / pi
  reach <- 25; s <- 360 / 31
  wh <- gear(c0, 31, 2.5, pal$calendar)
  # The pushed tooth, 18 degrees past the line of centres, then snapped on 5.2 degrees
  push <- atan2(reach * sin(deg(18)), gap - reach * cos(deg(18))) * 180 / pi
  wh$rot <- deg(ang + 180 + push + 3.2 + 5.2)
  a <- deg(ang - phi); n <- c(-sin(a), cos(a)); u <- c(cos(a), sin(a))
  finger <- rbind(d$c + 5 * u + 3 * n, d$c + reach * u + .9 * n, d$c + reach * u - .9 * n, d$c + 5 * u - 3 * n)
  # The gap between teeth nearest 150 degrees
  b <- wh$rot + deg(s) * (round((150 - wh$rot * 180 / pi) / s - .5) + .5)
  tip <- pol(wh$c, wh$R - 1.5, b)[1, ]; v <- c(cos(b), sin(b)); w <- c(-sin(b), cos(b))
  stud <- tip + 9 * v - 34 * w
  beak <- rbind(tip, tip + 8 * v + 3 * w, tip + 8 * v - 3 * w)
  list(
    wheel = wh, stud = stud,
    finger = c(circle(d$c, 6, sprintf('fill="%s"', pal$hairspring)),
               sprintf('<path d="%s" fill="%s"/>', path(finger), pal$hairspring), circle(d$c, 2.2, sprintf('fill="%s"', pal$bg))),
    jumper = c(line(stud, tip + 8 * v, pal$hairspring, 2.4, ' stroke-linecap="round"'),
               sprintf('<path d="%s" fill="%s" stroke="%s" stroke-width="1" stroke-linejoin="round"/>', path(beak), pal$hairspring, pal$hairspring),
               circle(stud, 4, sprintf('fill="%s"', pal$hairspring)), circle(stud, 1.4, sprintf('fill="%s"', pal$bg)))
  )
}

# ---- Clockwork: the train ------------------------------------------------------------

# Barrel -> intermediate pinion, intermediate wheel -> centre pinion, centre
# wheel -> third pinion, third wheel -> escape pinion. The centre wheel also
# drives a calendar at the upper left.
train <- function() {
  bal <- c(428, 207); esc <- c(428, 320)                                # balance and escape arbors
  cw <- gear(c(CX, 284), 96, 2.5)                                       # centre wheel
  br <- gear(c(99, 364), 40, 3)                                         # going barrel
  iw <- gear(bridge(br$c, br$R + 12, cw$c, 39 + 72), 48, 3)             # intermediate wheel ...
  ip <- mesh(br, gear(iw$c, 8, 3, pal$pinion))                          # ... and pinion
  cp <- mesh(iw, gear(cw$c, 26, 3, pal$pinion))                         # centre pinion
  w3 <- gear(bridge(esc, 8.75 + 66.25, cw$c, cw$R + 10), 53, 2.5)       # third wheel ...
  p3 <- mesh(cw, gear(w3$c, 8, 2.5, pal$pinion))                        # ... and pinion
  pe <- mesh(w3, gear(esc, 7, 2.5, pal$pinion))                         # escape pinion
  date <- c(86, 200)                                                    # date arbor, evenly inset
  c1 <- mesh(cw, gear(bridge(date, 63.25, cw$c, cw$R + 17.5), 14, 2.5, pal$calendar))   # calendar drive wheel
  cal <- calendar(c1, date, 40)                                         # date wheel, finger and jumper

  escapement <- sprintf('<g transform="translate(%s %s) rotate(-90) scale(%.4f) translate(-290 -220)">%%s</g>',
                        esc[1], esc[2], (esc[2] - bal[2]) / (ROLLER[1] - ESC[1]))
  # Back to front
  c(
    part("cw", draw(cw, spokes = 6), cw$c), part("iw", draw(iw, spokes = 5), iw$c), part("w3", draw(w3, spokes = 5), w3$c),
    sprintf(escapement, paste(part("ew", escape_wheel(pal$escape), ESC), collapse = "")),
    part("cp", draw(cp), cp$c), part("c2", draw(cal$wheel, spokes = 3), date), part("c1", c(draw(c1), cal$finger), c1$c),
    part("jump", cal$jumper, cal$stud), barrel(br),
    part("ip", draw(ip), ip$c), part("p3", draw(p3), p3$c), part("pe", draw(pe), pe$c),
    sprintf(escapement, paste(pallet_and_fork(), collapse = "")),
    part("bal", balance_wheel(bal, 50), bal), hairspring(bal)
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
      if (i %% 5 == 0) {   # an hour: a brass wedge from the outer edge, pointed to fill the corners
        base <- at(if (i == 0) 2.75 else 0)
        out <- c(out, sprintf('<path d="%s" fill="%s"/>',
                              path(rbind(base - tan * 5.5, at(0), base + tan * 5.5, at(BAND + .5))), pal$brass_mid))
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

# The glass's neck is just above the centre arbor, leaving room below for the wordmark
hourglass <- c(frame_behind(), glass(), frame_front())
body <- c(
  train(),
  '<g transform="translate(260 260) scale(0.86) translate(-260 -245)">', hourglass, '</g>',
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
