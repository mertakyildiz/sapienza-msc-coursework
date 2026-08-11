rm(list=ls())

#### Few relevant functions for matrix algebra with R 

# Last update: 3 November 2025.

# matrix(...) -------------------------------------------------------------
x_column_vector <- matrix(1:4,nrow=4,ncol=1)
x_column_vector

# dim(...) ----------------------------------------------------------------
dim(x_column_vector)

# t(...) ------------------------------------------------------------------
t(x_column_vector)
dim(t(x_column_vector))

# the operator ... %*% ... for row-column multiplication ------------------
dim(t(x_column_vector))
dim(x_column_vector)
dim(t(x_column_vector)%*%x_column_vector)
t(x_column_vector)%*%x_column_vector
# 1^2+2^2+3^2+4^2 = 1 + 4 + 9 + 16 = ...

# what happens if we (matrix-)multiply one column by one row ?
x_column_vector%*%t(x_column_vector)
# we get a ?? x ?? matrix

S <- x_column_vector%*%t(x_column_vector)

# is this matrix S a symmetric matrix? 
S==t(S)
all(S==t(S))

dim(S)


# rankMatrix(...) ---------------------------------------------------------

# what is the rank of this matrix?
?Matrix::rankMatrix
Matrix::rankMatrix(S)

as.numeric(Matrix::rankMatrix(S))


# hence its determinant is .... 
# determinant: det(...) ---------------------------------------------------
det(S)

# Eigenvalues and eigenvectors with eigen(...) ---------------------------------------------------------

# eigendecomposition of a square symmetric matrix matrix S
eigen(S)

# eigenvalues
eigen(S)$values
Lambda <- diag(eigen(S)$values)
Lambda
round(Lambda,10)

# eigenvectors
Gamma <- eigen(S)$vectors
Gamma

Gamma%*%Lambda%*%t(Gamma)
S
Gamma%*%Lambda%*%t(Gamma) == S  # !! rounding errors !!
Gamma%*%Lambda%*%t(Gamma) - S


# The diag(...) function --------------------------------------------------


# note the different behavior of the function diag(...) 
# when its argument is a matrix
S
diag(S)

# NOTE: the trace operator is equivalent to the following R function
my_trace_fun <- function(M) sum(diag(M))
sum(diag(S))
my_trace_fun(S)

# when its argument is a vector
diag(c(1,2,3))


# Sub-vectors and sub-matrices ----------------------------------------------

S

1:4
a <- c(1,2)
b <- c(3,4)

set.seed(123)
y <- rnorm(5)
y
y[a]

length(a)
length(b)

S
S[a,a]
S[b,b]
S[a,b]
S[b,a]

t(S[b,a])==S[a,b]


# an example with a 5x5 positive definite matrix
set.seed(123)
X <- matrix(runif(25),ncol=5)
Sigma_1 <- t(X)%*%X
Sigma_2 <- X%*%t(X)

eigen(Sigma_1)
eigen(Sigma_2)

a <- c(3,4)
b <- c(1,2,5)

Sigma_1
Sigma_1[a,a]
Sigma_1[b,b]
Sigma_1[a,b]
Sigma_1[b,a]

Sigma_1[a,b] == t(Sigma_1[b,a])
Sigma_1[a,b] - t(Sigma_1[b,a])
