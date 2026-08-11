FKmeans.noise <-
  function (X, k, m, delta2, RS, eps, maxit)
    # X: data
    # k: number of clusters
    # m: parameter of fuzziness
    # delta2: squared distance (delta^2)
    # RS: number of random starts
    # eps: convergence rate
    # maxit: maximum number of iterations
    # U: membership degree matrix
    # D: squared distance matrix
    # H: centroid/prototype matrix
    # value: optimization function value
  {
    X = as.matrix(X)
    n = nrow(X)
    p = ncol(X)
    value=vector(length(RS),mode="numeric")
    it=vector(length(RS), mode="numeric")
    func.opt = 1e+10
    
    for (rs in 1:RS) 
    {
      # STEP 0 #
      U=matrix(runif(n*k,0,1), nrow=n, ncol=k)
      U=U/apply(U,1,sum)                           # initialization U^(0)
      # end STEP 0 #
      
      D=matrix(0,nrow=n,ncol=k)
      H=matrix(0,nrow=k,ncol=p)
      Uout=vector(length(n),mode="numeric")
      U.old=U+1
      iter=0
      
      while ((sum(abs(U.old-U))>eps) && (iter<maxit))  # covergence criteria
      {
        iter=iter+1
        U.old=U
        # STEP 1 #
        for (c in 1:k) 
          H[c,] = (t(U[,c]^m)%*%X)/sum(U[,c]^m)    # compute matrix H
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
          if (min(D[i,])==0)
          {
            U[i,]=rep(0,k)
            U[i,which.min(D[i,])]=1
          }
          else
          { 
            for (c in 1:k)
            {
              q1=((1/D[i,c])^(1/(m-1)))/sum(((1/D[i,])^(1/(m-1))))
              q2=((D[i,c])^(1/(m-1)))/(delta2^(1/(m-1)))
              U[i,c]=1/((1/q1)+q2)                                 # compute membership matrix U
            }  
          }
          Uout[i]=1-sum(U[i,])                 # compute membership degree to noise cluster
        }
        # end STEP 2 #
      }
      
      func=sum((U^m)*D)+sum((Uout^m)*(delta2))      # objective function
      value[rs]=func
      it[rs]=iter
      
      if (func<func.opt)    # check the behaviour of the objective function between random starts
      {
        U.opt=U
        H.opt=H
        func.opt=func
      }
      
    }
    
    out=list()
    out$U=U.opt
    out$H=H.opt
    out$value=value
    out$iter=it
    return(out)
  }
