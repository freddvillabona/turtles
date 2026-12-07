library(TurtleGraphics)
set.seed(2026)

## ---------- Herramientas básicas ----------
linea <- function(x1, y1, x2, y2, col, lwd = 2) {
  turtle_up(); turtle_goto(x1, y1)
  turtle_col(col); turtle_lwd(lwd)
  turtle_down(); turtle_goto(x2, y2)
}

punto <- function(x, y, r, col) {
  for (rr in c(r, r / 2)) {
    turtle_up(); turtle_goto(x + rr, y)
    turtle_col(col); turtle_lwd(3)
    turtle_down()
    for (t in seq(0, 2 * pi, length.out = 16))
      turtle_goto(x + rr * cos(t), y + rr * sin(t))
  }
}

estrella <- function(cx, cy, R) {
  ang <- seq(90, 450, by = 36) * pi / 180
  for (k in c(0.15, 0.3, 0.45, 0.6, 0.75, 0.9, 1)) {
    rad <- rep(c(R, R * 0.42), length.out = 11) * k
    turtle_up(); turtle_goto(cx + rad[1] * cos(ang[1]), cy + rad[1] * sin(ang[1]))
    turtle_col(if (k == 1) "orange" else "gold"); turtle_lwd(3)
    turtle_down()
    for (i in 2:11) turtle_goto(cx + rad[i] * cos(ang[i]), cy + rad[i] * sin(ang[i]))
  }
}

## ---------- Datos del árbol ----------
pisos <- list(
  list(ytop = 92, ybase = 66, w = 34, col = "forestgreen"),
  list(ytop = 80, ybase = 48, w = 48, col = "green4"),
  list(ytop = 66, ybase = 28, w = 64, col = "darkgreen")
)
semiancho <- function(y, p) p$w / 2 * (p$ytop - y) / (p$ytop - p$ybase)

## ---------- Dibujo completo ----------
arbol_navidad <- function() {
  # Cielo nocturno
  for (y in seq(0, 110, by = 0.4)) linea(0, y, 100, y, "midnightblue", 4)
  # Suelo nevado
  for (y in seq(0, 13, by = 0.4)) linea(0, y, 100, y, "white", 4)
  # Nieve cayendo
  for (i in 1:70) punto(runif(1, 0, 100), runif(1, 14, 110), 0.3, "white")
  # Tronco
  for (x in seq(45, 55, by = 0.3)) linea(x, 13, x, 30, "saddlebrown", 3)
  # Pisos
  for (p in rev(pisos))
    for (y in seq(p$ybase, p$ytop, by = 0.3))
      linea(50 - semiancho(y, p), y, 50 + semiancho(y, p), y, p$col, 2)
  # Guirnaldas doradas con luces
  luces <- c("red", "yellow", "cyan", "magenta")
  for (p in pisos) {
    y0 <- p$ybase + 9
    hw <- semiancho(y0, p)
    xs <- seq(50 - hw, 50 + hw, length.out = 40)
    ys <- y0 - 3 * sin(pi * (xs - (50 - hw)) / (2 * hw))
    turtle_up(); turtle_goto(xs[1], ys[1])
    turtle_col("gold"); turtle_lwd(2); turtle_down()
    for (i in 2:40) turtle_goto(xs[i], ys[i])
    for (i in seq(3, 38, by = 7)) punto(xs[i], ys[i], 0.9, luces[(i %/% 7) %% 4 + 1])
  }
  # Bolas de colores al azar
  colores <- c("red", "gold", "royalblue", "orange", "magenta", "white")
  for (i in 1:22) {
    p <- pisos[[sample(1:3, 1)]]
    y <- runif(1, p$ybase + 3, p$ytop - 6)
    x <- 50 + runif(1, -1, 1) * max(semiancho(y, p) - 3, 0)
    punto(x, y, 1.3, sample(colores, 1))
  }
  # Estrella en la punta
  estrella(50, 96, 6)
}

turtle_init(width = 100, height = 110, mode = "clip")

turtle_do(arbol_navidad())
