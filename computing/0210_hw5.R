# homework 5
# richard takacs
# matr.nr 12313036
# Exercises 99-105, 109, 112-126 

# hw 99
count_chars_in_table <- function(x, table) {
  # sapply for each character
  sapply(strsplit(x, ""), function(char) sum(char %in% table))
}
count_chars_in_table("Wien", letters[1:13])

# hw 100
hw100 <- function(x) {
  sapply(strsplit(x, ""), function(char) sum(char %in% LETTERS))
}
hw100("AbC")

# hw 101
strrev <- function(x) paste(rev(strsplit(x, "")[[1]]), collapse="")
strrev("ABC")

# hw 102
# regex \s
# by using lengths instead of length ?length
hw102 <- function(x) lengths(strsplit(x, "\\s+"))
hw102(c("aa bbbb c c asd"))

# hw 103
answer <- 0; for(j in 1:5) answer <- answer+j
answer
# sum(1:5)

answer <- NULL; for(j in 1:5) answer <- c(answer, j)
answer
# c(1,2,3,4,5)

answer <- 0; for(j in 1:5) answer <- c(answer, j)
answer
# c(0,1,2,3,4,5)

answer <- 1; for(j in 1:5) answer <- answer*j
answer
# prod(1:5)

answer <- 3
for(j in 1:15) answer <- c(answer, 7*answer[j] %% 31)
answer
# 7*prev mod 31

# hw 112
factorize <- function(n) {
  fac <- c()
  d <- 2 # divisor
  while(n>1) { #only if divisible by 2
    while(n%%d==0) {
      fac <- c(fac, d);
      n <- n/d
    }
    d <- d+1
  }
  fac
}
factorize(4)
factorize(7)

# hw 113
is_prime <- function(x) {
  if(x<2) return(FALSE)
  if(x==2) return(TRUE)
  if(x %% 2==0) return(FALSE)
  m <- floor(sqrt(x))
  if(m>=3) for(i in seq(3, m, by=2)) if(x %% i==0) return(FALSE)
  TRUE
}
hw113 <- function() {
  primes <- (2:999)[sapply(2:999, is_prime)]
  twins <- primes[(primes+2)%in%primes]
  cbind(twins, twins+2)
}
hw113()

# hw 114
hw114 <- function(n=30) {
  f <- numeric(n+1)
  f[1] <- 0; f[2] <- 1
  for(i in 3:(n+1)) f[i] <- f[i-1]+f[i-2]
  cat(f[3:(n+1)]/f[2:n], "\n")
}
hw114()

(1+sqrt(5))/2

# hw 115
hw115 <- function() {
  f <- c(0,1)
  while(tail(f,1)<1000000){f <- c(f, sum(tail(f,2)))}
  sum(f<1000000)
}
hw115()

# hw 116
# TODO

# hw 117
hw117 <- function(n) {
  # t transpose
  t(combn(1:n, 2))
}
hw117(4)

# hw 118
#TODO

# hw 119
# TODO

# hw 120
directpoly <- function(x, a) {
  sapply(x, function(xx) {
    expon <- (length(a) - 1):0
    sum(a * xx^expon)
  })
}
# 2x+3
directpoly(2, c(2, 3))
# 3*x^2-2x-1
directpoly(2, c(3, -2, -1))


# hw 121
#TODO

# hw 122
x <- seq(-10, 10, length.out=5000000)
a <- c(1,-2,2,3,4,6,7)
system.time(directpoly(x, a))
# TODO NOT DONE system.time(hornerpoly(x, a))

a2 <- c(2, 17, -3)
system.time(directpoly(x, a2))
# TODO NOT DONE system.time(hornerpoly(x, a2))

# hw 123
#TODO

# hw 124
count <- function(pat, str) {
  n <- 0
  while (regexpr(pat, str) > 0) {
    n <- n+1
    str <- substring(str, regexpr(pat, str)+1)
  }
  n
}
count("ab", "abab cd cdab")

# hw 125
#TODO

# hw 126
hw126 <- function(x) {
  if(x==0) return("0")
  dig <- c()
  while(x>0) {
    # using the standard %% %/% algorithm with base8
    dig <- c(x%%8, dig)
    x <- x%/%8
  }
  paste(dig, collapse="")
}
hw126(7)
hw126(8)
hw126(9)
