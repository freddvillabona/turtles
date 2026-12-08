

library("TurtleGraphics")
library("TurtleGraphics")

Cercle <- function (r , n) {
  turtle_up()
  turtle_goto(2*r,r)
  turtle_down()
  for(x in seq (0,2*pi,length.out =n)) {
    turtle_goto(r+r*cos(x),r+r*sin (x))
  }
}

Cercle

Carre <- function(c) Polygone(4,c)

Polygone <- function(n,c) {
  a <- 360 / n
  while(n > 0) {
    turtle_forward (c)
    turtle_left ( a)
    n <- n - 1
  }
}


Fleur <-function(n,c){
  a <- 360 / n
  for(i in seq( n)) {
    Carre (c)
    turtle_left (a)
  }
}

turtle_init()

turtle_do(Fleur(180,30))


Fleur <- function(n , c) {
  Carre <- function() Polygone (4 ,c)
  a <- 360 / n
  cols <- rep_len( colors () , n )
  for( col in cols ) {
    turtle_col ( col )
    Carre ()
    turtle_left (a )
  }
}

#turtle
turtle_init()
#turtle colors

turtle_do(Fleur(150,35))

Fleur <- function(n,m,c) {
a <- 360 / n
cols <- rep_len( colors () , n )
for(col in cols ) {
turtle_col ( col )
Polygone (m , c)
turtle_left (a )
}
}

#turtle
turtle_init()

#interior turtle
turtle_do(Fleur(150,5,25))

#turtle
turtle_init ()

#turtle outdoor logo_exterior
turtle_do(Fleur(150,6,20) )
