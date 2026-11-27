# richard takacs 12313036

#hw1
hilbert <- function(n) 1/(outer(1:n,1:n,"+")-1)
# b yes
# c todo

#hw2
x <- c(10,11,12,13,14,15)
px <- c(25,16,26,19,21,20)
mat1 <- outer(x,0:5,"^") # this is a vandermonde matrix (?)
mat1
hw2 <- solve(mat1,px) # this is to sovle the generalized form A * coef = b
hw2

# hw3
hw3 <- matrix(runif(15),5,3, byrow=TRUE)
hw3 # this is X
H <- hw3%*%solve(t(hw3)%*%hw3)%*%t(hw3)
H
he <- eigen(H)
he
sum(he$values)
sum(diag(H))
prod(he$values)
det(H)
#d
Hhw3 <- H%*%hw3
all.equal(Hhw3, hw3)
eigenvalues <- Hhw3/hw3
eigenvalues

# hw4
hilbert <- function(n) 1/(outer(1:n,1:n,"+")-1)
hw4 <- hilbert(6)
hw4e <- eigen(hw4)
hw4inv <- solve(hw4)
hw4einv <- eigen(hw4inv)
cat(sort(hw4einv$values),"\n",sort(1/hw4e$values))

# hw 5

hw5 <- matrix(c(0.1,0.2,0.3,0.4,
               0.4,0.1,0.2,0.3,
               0.3,0.4,0.1,0.2,
               0.2,0.3,0.4,0.1),4,4,byrow=TRUE)
rowSums(hw5)
hw5b <- function(P,n){
    dia <- diag(nrow(P))
    for(i in seq_len(n)) dia <- dia%*%P
    return(dia)
}
hw5b(hw5,2)
hw5b(hw5,3)
hw5b(hw5,5)
hw5b(hw5,10)
# c todo


# hw8
# L1*x = b
# B*x+L2*y = c
# first we solve the first one, then substitute the x into the second one
# then we can solve for y in the second equation

#hw10
hw10 <- function(){
  A <- matrix(c(0,1,1,0),2,2)
  try(chol(A))}
hw10()


#hw 11
n <- 3
u <- rnorm(n)
v <- rnorm(n)
outers <- outer(u,v)
qr(outers)$rank

n <- 3
u <- rnorm(n)
v <- c(0,0,0)
outers <- outer(u,v)
qr(outers)$rank


# hw 13
n <- 5
A <- matrix(rnorm(25),n,n)

u<-rnorm(n) # u=v is valid

lhs <- solve(A-outer(u,u))
rhs <- solve(A)+(solve(A)%*%u)%*%solve(1-sum(u*solve(A,u)))%*%(u%*%solve(A))
all.equal(lhs,rhs)


#hw 14
n <- 4
A <- matrix(rnorm(16),n,n) # U = A is valiV = U^t
lhs <- solve(A-A%*%t(A))
rhs <- solve(A)+solve(A)%*%A%*%solve(diag(n)-t(A)%*%solve(A)%*%A)%*%t(A)%*%solve(A)
all.equal(lhs,rhs)


#hw 24
lens = 5
u <- rnorm(lens)
v <- rnorm(lens)
all.equal(det(diag(lens)+outer(u,v)), 1+sum(u*v))



# hw 25
rands <- rnorm(4)
eigen(diag(length(rands))-2*outer(rands,rands)/sum(rands^2))

# hw27
companion <- function(gamma){
  len <- length(gamma)
  cm <- matrix(0,len,len)
  cm[cbind(2:len,1:(len-1))] <- 1
  cm[,len] <- -gamma
  return(cm)
  }
gamma <- c(24,-40,35,-13)
compgamma <- companion(gamma)
all.equal(sort(Re(eigen(compgamma,only.values=TRUE)$values)), sort(Re(polyroot(c(24,-40,35,-13,1)))))

# hw29 
vec <- function(A) as.vector(A)

# hw30
vech <- function(A) A[lower.tri(A,diag=TRUE)]
