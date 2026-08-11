# delta2 for FkM.noise

n <- nrow(X)
k <- 2


Dd=matrix(0,nrow=n,ncol=k) 

Hd=FKmeans(X, k, 2, RS=1, eps=1e-6, maxit=1e+10)$H
for (i in 1:n) 
{
  for (c in 1:k) 
  {
    Dd[i,c]=sum((X[i,]-Hd[c,])^2)
  }
}
delta2=mean(Dd)  # lambda=1  squared delta
