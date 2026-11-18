# homework 6
# richard takacs
# matr.nr 12313036
# Exercises 129, 132, 136-140, 143, 149-150, 152, 154, 156, 158-159, 163 

# hw 129
fp129 <- function(start) {
  x <- start
  for(i in 1:1000) { #let 1000 be the max iteration we allow
    x_n <- cos(x)
    if(abs(x_n-x)<0.00001) return(c(x_n, as.integer(i))) #let 0.00001 be our tolerance
    x <- x_n
  }
  c(x)
}
fp129(0.5)
fp129(0.7)
fp129(0.0)

x <- 0.5
root <- uniroot(function(x) cos(x) - x, c(0, 1))$root
for (i in 1:1000) {
  x <- cos(x)
  if (abs(x - root) < 0.01 && abs(x - root) >= 0.001) print(c("2 digits", i))
  if (abs(x - root) < 0.001 && abs(x - root) >= 0.0001) print(c("3 digits", i))
  if (abs(x - root) < 0.0001) {
    print(c("4 digits", i))
    break
  }
}

# hw 132

f132 <- function(x) x^7+10000*x^6+1.06*x^5+10600*x^4+0.0605*x^3+605*x^2+0.0005*x+5
f132d <- function(x) 7*x^6+60000*x^5+5.3*x^4+42400*x^3+0.1815*x^2+1210*x+0.0005
x <- 0
for (i in 1:1000) {
  x_n <- x-f132(x)/f132d(x)
  if (abs(x_n-x) < 1e-10) break
  x <- x_n
}
print(c(x_n, i))

rm(list = ls())

# hw 137
hw137 <- function(y) {
  x <- 0.001
  for(i in 1:1000) {
    x_n <- x*(2-y*x)
    if(abs(x_n-x)<1e-6) return(x_n)
    x <- x_n
  }
  xnew
}
hw137(7)
1/7

# hw 138
# x(k+1) = x(k) - f(x(k))*(x(k)-x(k-1))/(f(x(k))-f(x(k-1)))
# =[x(k)*(f(x(k))-f(x(k-1))) - f(x(k))*(x(k)-x(k-1))]/[f(x(k))-f(x(k-1))]
# =[x(k)*f(x(k))-x(k)*f(x(k-1))-x(k)*f(x(k))+x(k-1)*f(x(k))]/[f(x(k))-f(x(k-1))]
# =[x(k-1)*f(x(k))-x(k)*f(x(k-1))]/[f(x(k))-f(x(k-1))]

# hw 139
# j=jacobi=[1 0;x2,x1]
# det(j)=x1
# j has to be invertible
# therefore, x1 can't be 0

# hw 140
# f(x)=sin(10x)-x, inspect graph over a wide range first
curve(sin(10*x)-x, from=-1, to=1)
abline(h=0)
hw140 <- function(x) sin(10*x) - x
x <- seq(-1, 1, by=0.01)
roots <- c()
for (i in 1:(length(x)-1)) {
  if (hw140(x[i])*hw140(x[i+1])<= 0) { #sign change
    roots <- c(roots, uniroot(hw140, c(x[i], x[i+1]))$root)
  }
}
roots <- unique(roots)
round(roots, 6)
length(roots)


# hw 143
f143 <- function(x) (x-3)^4+7*(x-2)^2+x
optimize(f143, interval=c(-100,100))

# hw 152
# minimizer of sum|x-xi| is the sample median, for odd n
f152 <- function(x, data) sum(abs(x-data))
aa <- c(3,7,9,12,15)
bb <- c(3,7,9,12,15,18,21)
optimize(f152, interval=range(aa), data=aa)$minimum
median(aa)
optimize(f152, interval=range(bb), data=bb)$minimum
median(bb)

# hw 154
hw154 <- function(x) {
  ifelse(x==0,0,abs(x)*log(abs(x)/2)*exp(-abs(x)))}

curve(hw154, from=-10, to=10)
abline(h=0,v=6)
#note: for optimize func must be unimodal, so we split
#       into the parts where a minima is plausible
#note2: optimize uses "a combination of golden section search
#         and successive parabolic interpolation"
#         technically it is not "pure" golden section
optimize(hw154, c(0, 6))
optimize(hw154, c(-6, 0))

# hw 156
# optim and nlm expect params as single vector
# a and b assumed to be valid and positive
# we need positivity for gamma and log in real numbers
f156 <- function(x){
  a <-x[1]
  b <- x[2]
  (a-1)+3.2/b+3*lgamma(a)+3*a*log(b)
}
nlm(f156, c(1, 1))
optim(c(1, 1), f156)

rm(list=ls())
# hw 158
# rosenbrock function, single global min at (1,1)
hw158 <- function(x, y) (1-x)^2 + 100*(y-x^2)^2
contour(
  x = seq(-2, 2, length.out=100),
  y = seq(-2, 5, length.out=100),
  # outer product ?outer
  z = outer(seq(-2, 2, length.out=100),seq(-2, 5, length.out=100), hw158)
)

optim(c(0, 3), function(x) hw158(x[1], x[2]))

# hw 163
hw163 <- function(p) {
  x <- p[1]
  y <- p[2]
  2*x^3-3*x^2-6*x*y*(x-y-1)
}
# c
x <- seq(-2, 2, length.out=100)
y <- seq(-2, 2, length.out=100)
z <- outer(x, y, Vectorize(function(a,b) hw163(c(a,b))))
contour(x, y, z)
# to illustrate
x <- seq(-200, 200, length.out=100)
y <- seq(-200, 200, length.out=100)
z <- outer(x, y, Vectorize(function(a,b) hw163(c(a,b))))
persp(x, y, z, theta=270, phi=25)

# d
optim(c(1, 0), hw163)                         # min (?)
optim(c(1, 0), hw163, control=list(fnscale=-1)) # max, goes to inf
# other
optim(c(0, 0), hw163)
optim(c(-1, 1), hw163)
optim(c(1, -1), hw163)
optim(c(0, 1), hw163)


