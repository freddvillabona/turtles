library(TurtleGraphics)

library(TurtleGraphics)
set.seed(2026)

## ---------- Herramientas básicas ----------
linea <- function(x1, y1, x2, y2, col, lwd = 2) {
  turtle_up(); turtle_goto(x1, y1)
  turtle_col(col); turtle_lwd(lwd)
  turtle_down(); turtle_goto(x2, y2)
}

# Bolita (dos círculos concéntricos para que parezca rellena)
punto <- function(x, y, r, col) {
  for (rr in c(r, r / 2)) {
    turtle_up(); turtle_goto(x + rr, y)
    turtle_col(col); turtle_lwd(3)
    turtle_down()
    for (t in seq(0, 2 * pi, length.out = 16))
      turtle_goto(x + rr * cos(t), y + rr * sin(t))
  }
}

# Estrella de 5 puntas, rellena con copias cada vez más pequeñas
estrella <- function(cx, cy, R) {
  ang <- seq(90, 450, by = 36) * pi / 180          # 11 puntos (cierra la figura)
  for (k in c(0.15, 0.3, 0.45, 0.6, 0.75, 0.9, 1)) {
    rad <- rep(c(R, R * 0.42), length.out = 11) * k
    turtle_up(); turtle_goto(cx + rad[1] * cos(ang[1]), cy + rad[1] * sin(ang[1]))
    turtle_col(if (k == 1) "orange" else "gold"); turtle_lwd(3)
    turtle_down()
    for (i in 2:11) turtle_goto(cx + rad[i] * cos(ang[i]), cy + rad[i] * sin(ang[i]))
  }
}

## ---------- Datos del árbol ----------
pisos <- list(                                   # de arriba hacia abajo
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
  # Pisos (de abajo hacia arriba, para que el de arriba tape al de abajo)
  for (p in rev(pisos))
    for (y in seq(p$ybase, p$ytop, by = 0.3))
      linea(50 - semiancho(y, p), y, 50 + semiancho(y, p), y, p$col, 2)
  # Guirnaldas doradas con luces
  luces <- c("red", "yellow", "cyan", "magenta")
  for (p in pisos) {
    y0 <- p$ybase + 9
    hw <-


## ---------- 1. Árbol fractal ----------
Arbol <- function(n, long, N = n, ang = 25, razon = 0.75) {
  if (n == 0) return(invisible())
  cols <- colorRampPalette(c("saddlebrown", "darkgreen", "limegreen"))(N)
  turtle_col(cols[N - n + 1])      # tronco marrón, hojas verdes
  turtle_lwd(n)                    # ramas más gruesas abajo
  pos0 <- turtle_getpos()
  ang0 <- turtle_getangle()
  turtle_forward(long)
  pos1 <- turtle_getpos()
  ang1 <- turtle_getangle()
  
  turtle_left(ang)                 # rama izquierda
  Arbol(n - 1, long * razon, N, ang, razon)
  turtle_setpos(pos1[1], pos1[2]); turtle_setangle(ang1)
  
  turtle_right(ang)                # rama derecha
  Arbol(n - 1, long * razon, N, ang, razon)
  turtle_setpos(pos0[1], pos0[2]); turtle_setangle(ang0)
}

turtle_init(width = 100, height = 100, mode = "clip")
turtle_up(); turtle_setpos(50, 5); turtle_setangle(0); turtle_down()
turtle_do(Arbol(9, 18))


## ---------- 2. Estrella de Koch con 12 brazos ----------
VK <- function(n, T) {
  if (n == 0) turtle_forward(T)
  else {
    VK(n - 1, T / 3); turtle_left(60)
    VK(n - 1, T / 3); turtle_right(120)
    VK(n - 1, T / 3); turtle_left(60)
    VK(n - 1, T / 3)
  }
}

Estrella <- function(brazos, n, T) {
  cols <- rainbow(brazos)
  for (i in seq(brazos)) {
    turtle_up(); turtle_setpos(50, 50)
    turtle_setangle(i * 360 / brazos)
    turtle_col(cols[i]); turtle_down()
    VK(n, T)
  }
}

turtle_init(width = 100, height = 100, mode = "clip")
turtle_do(Estrella(12, 3, 40))



## 0. Instalar el paquete (solo la primera vez)
# install.packages("polynom")

## 1. Funciones
make_poly <- function(vec) vec

mult <- function(p1, p2) {
  res <- numeric(length(p1) + length(p2) - 1)
  for (i in seq_along(p1)) {
    for (j in seq_along(p2)) {
      res[i + j - 1] <- res[i + j - 1] + p1[i] * p2[j]
    }
  }
  res
}

polyval <- function(x, p) {
  s <- 0
  for (k in seq_along(p)) s <- s + p[k] * x^(k - 1)
  s
}

polyhorn <- function(x, p) {
  s <- 0
  for (k in length(p):1) s <- s * x + p[k]
  s
}

## 2. Tu código
x <- seq(2 - 0.02, 2.02, length.out = 1001)
vec <- c(-2, 0, 1)

p1 <- make_poly(vec)
for (i in 1:4) p1 <- mult(p1, p1)

vn <- sapply(x, polyval, p = p1)
vh <- sapply(x, polyhorn, p = p1)

library("polynom")
pr <- as.polynomial(c(-2, 0, 1))
pr <- pr ** 16
vr <- predict(pr, x)

cols <- c("red", "gold")
matplot(x, cbind(vn - vr, vh - vr), t = "l", lwd = 2, lty = 1, col = cols,
        xlab = "x", ylab = "P(x)-P^R(x)")
legend("topleft", inset = .05, legend = c("Naive", "Horner"),
       horiz = TRUE, lwd = 2, lty = 1, col = cols)




######
x <- seq(2-0.02,2.02,length.out=1001)
vec <- c(-2,0,1)
## p(x) = (x^2-2)^16
p1 <- make_poly(vec)
for(i in 1:4) {
  p1 <- mult(p1,p1)
}
## Evaluate p using our methods (observed)
vn <- sapply(x, polyval, p=p1)
vh <- sapply(x, polyhorn, p=p1)


library("polynom")
## Evaluate p using R package (expected)
pr <-as.polynomial(c(-2,0,1))
## p is an R object ! I directly used the power operator.
pr <- pr ** 16
## I also use a generic function
vr <- predict(pr,x)

## Last, visualize the results
cols <- c("red", "gold")
matplot(x, cbind(vn-vr,vh-vr),t="l", lwd=2, lty=1,col=cols, xlab="x",ylab="P(x)-P^R(x)")
legend("topleft", inset=.05, legend=c("Naive", "Horner"), horiz=TRUE, lwd=2, lty=1, col=cols)

dessiner <- function(p, x) {
  y <- sapply(x, polyhorn, p = p)
  plot(x, y, type = "l", lwd = 2, col = "red",
       xlab = "x", ylab = "P(x)")
}

x <- seq(-2,4,length.out=1000)
p1 <- make_poly(c(-1,-1,1))
dessiner(p1,x)
