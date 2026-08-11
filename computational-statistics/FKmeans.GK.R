FKmeans.GK <-
  function (X, k, m,vp, RS, eps, maxit)
  {
    # X: data
    # k: number of clusters
    # m: parameter of fuzziness
    # vp; volume parameter vector
    # RS: number of random starts
    # eps: convergence rate
    # maxit: maximum number of iterations
    # U: membership degree matrix
    # D: squared distance matrix
    # H: centroid/prototype matrix
    # value: optimization function value
    
    X = as.matrix(X)
    n = nrow(X)  # number of units/objects
    p = ncol(X)  # number of variables
    value=vector(length(RS),mode="numeric")
    it=vector(length(RS), mode="numeric")
    func.opt = 1e+10
    
    
    for (rs in 1:RS) 
    {
      # STEP 0 #
      U=matrix(runif(n*k,0,1), nrow=n, ncol=k)  # initialization U^(0)
      U=U/apply(U,1,sum)
      # end STEP 0 #
      
      D=matrix(0,nrow=n,ncol=k)
      H=matrix(0,nrow=k,ncol=p)
      F=array(0,c(p,p,k))
      U.old=U+1
      iter=0
      
      
      
      while ((sum(abs(U.old-U))>eps) && (iter<maxit))  # convergence criteria
      {
        iter=iter+1
        U.old=U
        # STEP 1 #
        for (c in 1:k) 
          H[c,]=(t(U[,c]^m)%*%X)/sum(U[,c]^m)   # compute matrix H
        
        
        # end STEP 1 #
        # STEP 2 #
        dd=rep(1,k)
        for (c in 1:k)
        {
          F[,,c]=matrix(0,nrow=p,ncol=p)
          for (i in 1:n)
          {
            F[,,c]=(U[i,c]^m)*(X[i,]-H[c,])%*%t(X[i,]-H[c,] )+F[,,c] 
          }
          F[,,c]=F[,,c]/sum(U[,c]^m) 
          dd[c]=det(F[,,c])
          F[,,c]=F[,,c]/((dd[c])^(1/p)*vp[c])
        }
        for (i in 1:n) 
        {
          for (c in 1:k) 
          {
            D[i,c]=(t(X[i,]-H[c,])%*%solve(F[,,c],tol=FALSE)%*%(X[i,]-H[c,]))
          }
        }
        for (i in 1:n)
        {
          if (min(D[i,])==0)
          {
            U[i,]=rep(0,k)
            U[i,which.min(D[i,])]=1
          }
          else
          { 
            for (c in 1:k)
            {
              U[i,c]=((1/D[i,c])^(1/(m-1)))/sum(((1/D[i,])^(1/(m-1))))
            }
          }
        }
        # end STEP 2 #
      }
      
      func=sum((U^m)*D)   # objective function
      value[rs]=func
      it[rs]=iter
      
      if (func<func.opt)  # check the behavior of the objective function between random starts
      {
        U.opt=U
        H.opt=H 
        F.opt=F
        func.opt=func
      }
      
    }
    
    out=list()
    out$U=U.opt
    out$H=H.opt
    out$F=F.opt
    out$value=value
    out$iter=it
    
    return(out)
  }


