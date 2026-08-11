HKM <-
  function (X, k, RS, eps, maxit)
  {
    # X: data
    # k: number of clusters
    # RS: number of random starts
    # eps: convergence rate
    # maxit: maximum number of iterations
    # U: allocation matrix
    # D: squared distance matrix
    # H: centroid/prototype matrix
    # value: optimization function value
    
    X=as.matrix(X)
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
      Unew = matrix(0, nrow=n, ncol=k)
      for (i in 1:n)
      {
        Unew[i, which.max(U[i,])]=1
      }
      
      U = Unew
      # end STEP 0 #
      
      D=matrix(0,nrow=n,ncol=k)
      H=matrix(0,nrow=k,ncol=p)
      U.old=U+1
      iter=0
      
      while ((sum(abs(U.old-U))>eps) && (iter<maxit)) # convergence criteria
      {
        iter=iter+1
        U.old=U
        
        # STEP 1 #
        for (c in 1:k) 
          H[c,]=(t(U[,c])%*%X)/sum(U[,c])    # compute matrix H
        # end STEP 1 #
        
        # STEP 2 #
        for (i in 1:n) 
        {
          for (c in 1:k) 
          {
            D[i,c]=sum((X[i,]-H[c,])^2)   # compute distance matrix D
          }
        }
        
        for (i in 1:n)
        {
          U[i,]=rep(0,k)
          U[i,which.min(D[i,])]=1    # compute membership/allocation matrix U
        }
        # end STEP 2 #
      }
      
      func=sum((U)*D) # objective function -> Calculate W for this specific run
      value[rs]=func # Store it in a history log
      it[rs]=iter
      
      # check the behavior of the objective function between RS
      if (func<func.opt)   # if this run's W is less than our optimum, keep the winner
      {
        U.opt=U # save its partition
        H.opt=H # save its centroids
        func.opt=func # update the record to the new low score
      }
      
    }
    
    out=list()
    out$U=U.opt
    out$H=H.opt
    out$value=value
    out$iter=it
    return(out)
  }



