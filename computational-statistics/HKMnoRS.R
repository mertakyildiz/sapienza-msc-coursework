HKMnoRS <-
  function (X, k, eps, maxit)
  {
    # X: data
    # k: number of clusters
    # eps: convergence rate
    # maxit: maximum number of iterations
    # U: allocation matrix
    # D: squared distance matrix
    # H: centroid/prototype matrix
    # value: optimization function value
    
    X = as.matrix(X)
    n = nrow(X)  # number of units/objects
    p = ncol(X)  # number of variables
    value=c()
    it=c()
    

     # STEP 0 # -- randomly select the allocation matrix U
      U=matrix(runif(n*k,0,1), nrow=n, ncol=k)  # initialization U^(0) 
      U=U/apply(U,1,sum) # normalize to sum to 1
      Unew = matrix(0, nrow=n, ncol=k)
      for (i in 1:n)
      {
        Unew[i, which.max(U[i,])]=1 # find the greatest value in every row and make it 1
      }
      
      U = Unew
      
      # end STEP 0 #
      
      D=matrix(0,nrow=n,ncol=k)
      H=matrix(0,nrow=k,ncol=p)
      U.old=U+1 # make it deliberately different then U to let the loop initialize
      iter=0
      
      # first condition is Manhattan distance (L1 norm)
      while ((sum(abs(U.old-U))>eps) && (iter<maxit)) # convergence criteria
      {
        iter=iter+1
        U.old=U
        # STEP 1 #
        for (c in 1:k) 
          H[c,]=(t(U[,c])%*%X)/sum(U[,c])    # compute matrix H in a vectorized way 
                                             # calculates the mean vector for each cluster
        # end STEP 1 #
        
        # STEP 2 #
        for (i in 1:n) # Loop through every person (unit)
        {
          for (c in 1:k) # Loop through every cluster center
          {
            D[i,c]=sum((X[i,]-H[c,])^2) # compute distance matrix D (squared Euclidean dist)
          }
        }
        
        # compute membership/allocation matrix U  (STEP 2)
        for (i in 1:n)
        {
            U[i,]=rep(0,k) # Wipe the row clean
            U[i,which.min(D[i,])]=1    # Find the winner and mark it
        }
        # end STEP 2 #
      }
      
      # objective function: calculates the Within Sum of Squares (W)
      func=sum((U)*D) # element-wise multiplication: It only keeps the distance to the 
      # chosen cluster.
      value=func
      it=iter
      
      
    
    out=list()
    out$U=U
    out$H=H
    out$value=value
    out$iter=it
    return(out)
  }


